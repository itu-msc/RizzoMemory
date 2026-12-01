#pragma once

/* Included by heap.h after the signal layout and heap state. */
enum { RZ_DEP_TAIL = 1, RZ_DEP_WATCH = 2 };

struct rz_heap_edge
{
    rz_signal_t *owner;
    rz_heap_edge_t *next_subscription;
    rz_heap_edge_t *next_target;
    rz_heap_edge_t **target_link;
    union
    {
        rz_channel_t channel;
        rz_signal_t *source;
    } key;
    unsigned mask; /* Zero for a channel subscription. */
};

static rz_heap_edge_t **rz_heap_wait_buckets;
static size_t rz_heap_wait_capacity, rz_heap_wait_count;
static rz_signal_t **rz_heap_queue;
static size_t rz_heap_queue_size, rz_heap_queue_capacity;
static bool rz_heap_index_available = true;
static bool rz_heap_using_candidates;
#if RZ_HEAP_SCHEDULER == 2
static size_t rz_heap_pending_limit;
#endif

#define RZ_HEAP_ORDER_STEP (UINT64_C(1) << 32)

static void rz_heap_relabel(void)
{
    uint64_t step = UINT64_MAX / ((uint64_t)rz_heap_size + 1);
    if (step > RZ_HEAP_ORDER_STEP)
        step = RZ_HEAP_ORDER_STEP;
    uint64_t order = step;
    for (rz_signal_t *sig = rz_heap_head.next; sig != &rz_heap_tail; sig = sig->next)
    {
        sig->order = order;
        order += step;
    }
    /* Relative order is unchanged, so the candidate queue stays valid. */
    RZ_HEAP_STAT(relabels, +=, 1);
}

static uint64_t rz_heap_insert_order(rz_signal_t *prev, rz_signal_t *next)
{
    if (next->order - prev->order <= 1)
        rz_heap_relabel();

    uint64_t gap = next->order - prev->order;
    if (next == &rz_heap_tail && gap > RZ_HEAP_ORDER_STEP)
        return prev->order + RZ_HEAP_ORDER_STEP;
    return prev->order + gap / 2;
}

static void rz_heap_queue_set(size_t pos, rz_signal_t *sig)
{
    rz_heap_queue[pos] = sig;
    sig->queue_pos = (uint32_t)(pos + 1);
}

static void rz_heap_queue_place(size_t pos, rz_signal_t *sig)
{
    if (pos > 0 && sig->order < rz_heap_queue[(pos - 1) / 2]->order)
    {
        do
        {
            size_t parent = (pos - 1) / 2;
            rz_heap_queue_set(pos, rz_heap_queue[parent]);
            pos = parent;
        } while (pos > 0 && sig->order < rz_heap_queue[(pos - 1) / 2]->order);
    }
    else
    {
        while (pos < rz_heap_queue_size / 2)
        {
            size_t child = 2 * pos + 1;
            if (child + 1 < rz_heap_queue_size && rz_heap_queue[child + 1]->order < rz_heap_queue[child]->order)
                child++;
            if (sig->order <= rz_heap_queue[child]->order)
                break;
            rz_heap_queue_set(pos, rz_heap_queue[child]);
            pos = child;
        }
    }
    rz_heap_queue_set(pos, sig);
}

static void rz_heap_queue_remove(rz_signal_t *sig)
{
    if (sig->queue_pos == 0)
        return;

    size_t pos = sig->queue_pos - 1;
    sig->queue_pos = 0;
    rz_signal_t *last = rz_heap_queue[--rz_heap_queue_size];
    if (pos < rz_heap_queue_size)
        rz_heap_queue_place(pos, last);
}

static void rz_heap_queue_clear(void)
{
    while (rz_heap_queue_size != 0)
        rz_heap_queue[--rz_heap_queue_size]->queue_pos = 0;
}

static void rz_heap_fallback(void)
{
    rz_heap_queue_clear();
    rz_heap_using_candidates = false;
    RZ_HEAP_STAT(fallbacks, +=, 1);
}

static bool rz_heap_grow_queue(void)
{
    size_t capacity = rz_heap_queue_capacity == 0 ? 16 : rz_heap_queue_capacity * 2;
    if (capacity <= rz_heap_queue_capacity || capacity > SIZE_MAX / sizeof(*rz_heap_queue)
        || capacity > UINT32_MAX)
        return false;

    rz_signal_t **queue = rz_malloc(capacity * sizeof(*queue));
    if (queue == NULL)
        return false;
    if (rz_heap_queue_size != 0)
        memcpy(queue, rz_heap_queue, rz_heap_queue_size * sizeof(*queue));
    rz_free(rz_heap_queue);
    RZ_HEAP_STAT(index_bytes, +=, (capacity - rz_heap_queue_capacity) * sizeof(*queue));
    rz_heap_queue = queue;
    rz_heap_queue_capacity = capacity;
    return true;
}

static void rz_heap_enqueue(rz_signal_t *sig)
{
    if (sig->queue_pos != 0)
        return;
#if RZ_HEAP_SCHEDULER == 2
    if (rz_heap_queue_size >= rz_heap_pending_limit)
    {
        rz_heap_fallback();
        return;
    }
#endif
    if (rz_heap_queue_size == rz_heap_queue_capacity && !rz_heap_grow_queue())
    {
        rz_heap_fallback();
        return;
    }

    rz_heap_queue_place(rz_heap_queue_size++, sig);
    RZ_HEAP_STAT(enqueues, +=, 1);
}

static size_t rz_heap_wait_slot(rz_channel_t channel, size_t capacity)
{
    uint64_t key = (uint64_t)channel;
    key = (key ^ (key >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
    key = (key ^ (key >> 27)) * UINT64_C(0x94d049bb133111eb);
    return (size_t)(key ^ (key >> 31)) & (capacity - 1);
}

static void rz_heap_link_target(rz_heap_edge_t *edge, rz_heap_edge_t **list)
{
    edge->next_target = *list;
    edge->target_link = list;
    if (*list != NULL)
        (*list)->target_link = &edge->next_target;
    *list = edge;
}

static bool rz_heap_grow_wait_buckets(void)
{
    size_t capacity = rz_heap_wait_capacity == 0 ? 16 : rz_heap_wait_capacity * 2;
    if (capacity <= rz_heap_wait_capacity || capacity > SIZE_MAX / sizeof(*rz_heap_wait_buckets))
        return false;

    rz_heap_edge_t **buckets = rz_malloc(capacity * sizeof(*buckets));
    if (buckets == NULL)
        return false;
    memset(buckets, 0, capacity * sizeof(*buckets));
    for (size_t i = 0; i < rz_heap_wait_capacity; i++)
    {
        rz_heap_edge_t *edge = rz_heap_wait_buckets[i];
        while (edge != NULL)
        {
            rz_heap_edge_t *next = edge->next_target;
            size_t slot = rz_heap_wait_slot(edge->key.channel, capacity);
            rz_heap_link_target(edge, &buckets[slot]);
            edge = next;
        }
    }
    rz_free(rz_heap_wait_buckets);
    RZ_HEAP_STAT(index_bytes, +=, (capacity - rz_heap_wait_capacity) * sizeof(*buckets));
    rz_heap_wait_buckets = buckets;
    rz_heap_wait_capacity = capacity;
    return true;
}

static bool rz_heap_subscribe(rz_signal_t *sig, rz_channel_t channel, rz_signal_t *source, unsigned mask)
{
    for (rz_heap_edge_t *edge = sig->subscriptions; edge != NULL; edge = edge->next_subscription)
    {
        if (mask == 0 && edge->mask == 0 && edge->key.channel == channel)
            return true;
        if (mask != 0 && edge->mask != 0 && edge->key.source == source)
        {
            edge->mask |= mask;
            return true;
        }
    }

    if (mask == 0 && rz_heap_wait_count >= rz_heap_wait_capacity - rz_heap_wait_capacity / 4
        && !rz_heap_grow_wait_buckets())
        return false;

    rz_heap_edge_t *edge = rz_malloc(sizeof(*edge));
    if (edge == NULL)
        return false;

    edge->owner = sig;
    edge->next_subscription = sig->subscriptions;
    edge->mask = mask;
    sig->subscriptions = edge;
    if (mask == 0)
    {
        edge->key.channel = channel;
        size_t slot = rz_heap_wait_slot(channel, rz_heap_wait_capacity);
        rz_heap_link_target(edge, &rz_heap_wait_buckets[slot]);
        rz_heap_wait_count++;
    }
    else
    {
        edge->key.source = source;
        rz_heap_link_target(edge, &source->dependents);
    }
    RZ_HEAP_STAT(edge_links, +=, 1);
    RZ_HEAP_STAT(live_edges, +=, 1);
    RZ_HEAP_STAT(index_bytes, +=, sizeof(*edge));
    return true;
}

static bool rz_heap_index_later(rz_signal_t *sig, rz_object_t *later)
{
    switch (rz_object_tag(later))
    {
    case RZ_TAG_LATER_APP:
        return rz_heap_index_later(sig, rz_unbox_ptr(rz_object_get_field(later, 1)));
    case RZ_TAG_LATER_SYNC:
        return rz_heap_index_later(sig, rz_unbox_ptr(rz_object_get_field(later, 0)))
               && rz_heap_index_later(sig, rz_unbox_ptr(rz_object_get_field(later, 1)));
    case RZ_TAG_LATER_WAIT:
        return rz_heap_subscribe(sig, rz_unbox_int(rz_object_get_field(later, 0)), NULL, 0);
    case RZ_TAG_LATER_TAIL:
    case RZ_TAG_LATER_WATCH:
    {
        rz_signal_t *source = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        unsigned mask = rz_object_tag(later) == RZ_TAG_LATER_TAIL ? RZ_DEP_TAIL : RZ_DEP_WATCH;
        return rz_heap_subscribe(sig, 0, source, mask);
    }
    case RZ_TAG_LATER_NEVER:
        return true;
    default:
        return false;
    }
}

static void rz_heap_detach(rz_signal_t *sig)
{
    while (sig->subscriptions != NULL)
    {
        rz_heap_edge_t *edge = sig->subscriptions;
        sig->subscriptions = edge->next_subscription;
        *edge->target_link = edge->next_target;
        if (edge->next_target != NULL)
            edge->next_target->target_link = edge->target_link;
        if (edge->mask == 0)
            rz_heap_wait_count--;
        rz_free(edge);
        RZ_HEAP_STAT(edge_unlinks, +=, 1);
        RZ_HEAP_STAT(live_edges, -=, 1);
        RZ_HEAP_STAT(index_bytes, -=, sizeof(*edge));
    }
}

static void rz_heap_clear_index(void)
{
    for (rz_signal_t *sig = rz_heap_head.next; sig != NULL && sig != &rz_heap_tail; sig = sig->next)
        rz_heap_detach(sig);
    rz_free(rz_heap_wait_buckets);
    RZ_HEAP_STAT(index_bytes, -=, rz_heap_wait_capacity * sizeof(*rz_heap_wait_buckets));
    rz_heap_wait_buckets = NULL;
    rz_heap_wait_capacity = 0;
}

static void rz_heap_index_init(void)
{
    rz_heap_queue_clear();
    rz_heap_clear_index();
    rz_free(rz_heap_queue);
    rz_heap_queue = NULL;
    rz_heap_queue_capacity = 0;
    rz_heap_using_candidates = false;
    rz_heap_index_available = true;
}

static void rz_heap_index_disable(void)
{
    if (rz_heap_using_candidates)
        rz_heap_fallback();
    rz_heap_index_available = false;
    rz_heap_clear_index();
}

static void rz_heap_attach(rz_signal_t *sig)
{
    if (rz_heap_index_available && !rz_heap_index_later(sig, rz_unbox_ptr(sig->tail)))
        rz_heap_index_disable();
}

static void rz_heap_seed(rz_channel_t channel)
{
    if (!rz_heap_index_available)
    {
        RZ_HEAP_STAT(fallbacks, +=, 1);
        return;
    }
    rz_heap_using_candidates = true;
#if RZ_HEAP_SCHEDULER == 2
    rz_heap_pending_limit = rz_heap_size / 8;
    if (rz_heap_pending_limit < 64)
        rz_heap_pending_limit = 64;
#endif
    if (rz_heap_wait_capacity == 0)
        return;
    size_t slot = rz_heap_wait_slot(channel, rz_heap_wait_capacity);
    for (rz_heap_edge_t *edge = rz_heap_wait_buckets[slot];
         edge != NULL && rz_heap_using_candidates; edge = edge->next_target)
    {
        if (edge->key.channel == channel)
            rz_heap_enqueue(edge->owner);
    }
}

static void rz_heap_notify(rz_signal_t *source)
{
    /* New allocations and replaced tails are at or before the current cursor. */
    unsigned mask = RZ_DEP_TAIL;
    bool checked_watch = false;
    for (rz_heap_edge_t *edge = source->dependents;
         edge != NULL && rz_heap_using_candidates; edge = edge->next_target)
    {
        if (edge->owner->order <= source->order)
            continue;
        if (edge->mask == RZ_DEP_WATCH && !checked_watch)
        {
            checked_watch = true;
            if (rz_object_tag(rz_unbox_ptr(source->head)) == RZ_TAG_SOME)
                mask |= RZ_DEP_WATCH;
        }
        if ((edge->mask & mask) != 0)
            rz_heap_enqueue(edge->owner);
    }
}

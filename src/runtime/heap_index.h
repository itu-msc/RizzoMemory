#pragma once

/* Included by heap.h after the signal layout and heap state. */
enum { RZ_DEP_TAIL = 1, RZ_DEP_WATCH = 2 };

typedef struct
{
    union
    {
        rz_channel_t channel;
        rz_signal_t *source;
    } key;
    unsigned mask; /* Zero for a channel subscription. */
} rz_heap_trigger_t;

struct rz_heap_edge
{
    rz_signal_t *owner;
    rz_heap_edge_t *next_subscription;
    rz_heap_edge_t *next_target;
    rz_heap_edge_t **target_link;
    rz_heap_trigger_t trigger;
};

#if RZ_HEAP_CHANNEL_HEADS
typedef struct rz_heap_wait_head
{
    rz_channel_t channel;
    rz_heap_edge_t *edges;
    struct rz_heap_wait_head *next;
} rz_heap_wait_head_t;
typedef rz_heap_wait_head_t rz_heap_wait_entry_t;
#else
typedef rz_heap_edge_t rz_heap_wait_entry_t;
#endif

static rz_heap_wait_entry_t **rz_heap_wait_buckets;
/* Count distinct live channels with heads, or wait edges otherwise. */
static size_t rz_heap_wait_capacity, rz_heap_wait_count;
#if RZ_HEAP_SCHEDULER != 4
static rz_signal_t **rz_heap_queue;
static size_t rz_heap_queue_size, rz_heap_queue_capacity;
#endif
static bool rz_heap_index_available = true;
static bool rz_heap_using_candidates;
#if RZ_HEAP_SCAN_BUDGET > 0
static size_t rz_heap_edge_budget;
#endif
#if RZ_HEAP_SCHEDULER == 2
static size_t rz_heap_pending_limit;
#elif RZ_HEAP_SCHEDULER >= 3
static rz_signal_t *rz_heap_transitioning;
#if RZ_HEAP_SCHEDULER == 4
/* Kept separate from the block slot while advancement defers registration. */
#define RZ_HEAP_UNINDEXED UINT8_MAX
#else
/* Geometric queue growth cannot assign this position. */
#define RZ_HEAP_UNINDEXED UINT32_MAX
#endif
#endif

#ifdef RZ_HEAP_STATS
static void rz_heap_account_index_memory(size_t allocated, size_t released, bool live)
{
    uint64_t *bytes = live ? &rz_heap_stats.index_live_bytes : &rz_heap_stats.index_reserved_bytes;
    uint64_t *peak = live ? &rz_heap_stats.index_peak_live_bytes : &rz_heap_stats.index_peak_reserved_bytes;
    /* A buffer and its replacement coexist during growth. */
    *bytes += allocated;
    rz_heap_stats.index_bytes += allocated;
    if (*bytes > *peak)
        *peak = *bytes;
    if (rz_heap_stats.index_bytes > rz_heap_stats.index_peak_bytes)
        rz_heap_stats.index_peak_bytes = rz_heap_stats.index_bytes;
    *bytes -= released;
    rz_heap_stats.index_bytes -= released;
}
#else
#define rz_heap_account_index_memory(allocated, released, live) ((void)0)
#endif

#if RZ_HEAP_SCHEDULER >= 3 && defined(RZ_HEAP_STATS)
static unsigned rz_heap_source_trigger_count(unsigned mask)
{
    return ((mask & RZ_DEP_TAIL) != 0) + ((mask & RZ_DEP_WATCH) != 0);
}

static unsigned rz_heap_edge_trigger_count(unsigned mask)
{
    return mask == 0 ? 1 : rz_heap_source_trigger_count(mask);
}

static uint64_t rz_heap_delta_changes(void)
{
    return rz_heap_stats.delta_refresh_trigger_adds + rz_heap_stats.delta_refresh_trigger_removes;
}
#endif

#if RZ_HEAP_SCHEDULER == 4
#include "heap_blocks.h"

static void rz_heap_enqueue(rz_signal_t *sig)
{
    RZ_HEAP_STAT(enqueue_attempts, +=, 1);
    rz_heap_block_enqueue(sig);
}

#define rz_heap_queue_clear rz_heap_block_clear
#define rz_heap_queue_take rz_heap_block_pop
#define rz_heap_release_queue rz_heap_block_release
#else
#define RZ_HEAP_ORDER_STEP (UINT64_C(1) << 32)

static void rz_heap_relabel(void)
{
    uint64_t step = UINT64_MAX / ((uint64_t)rz_heap_size + 1);
    if (step > RZ_HEAP_ORDER_STEP)
        step = RZ_HEAP_ORDER_STEP;
    uint64_t order = step;
    for (rz_signal_t *sig = rz_heap_head.next; sig != &rz_heap_tail; sig = sig->next)
    {
        RZ_HEAP_STAT(relabel_visits, +=, 1);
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
    RZ_HEAP_STAT(queue_moves, +=, 1);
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

static rz_signal_t *rz_heap_queue_take(void)
{
    if (rz_heap_queue_size == 0)
        return NULL;
    rz_signal_t *sig = rz_heap_queue[0];
    rz_heap_queue_remove(sig);
    return sig;
}

static void rz_heap_release_queue(void)
{
    rz_free(rz_heap_queue);
    rz_heap_account_index_memory(0, rz_heap_queue_capacity * sizeof(*rz_heap_queue), false);
    rz_heap_queue = NULL;
    rz_heap_queue_capacity = 0;
}

static void rz_heap_fallback(void);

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
    rz_heap_account_index_memory(capacity * sizeof(*queue), rz_heap_queue_capacity * sizeof(*queue), false);
    rz_heap_queue = queue;
    rz_heap_queue_capacity = capacity;
    return true;
}

static void rz_heap_enqueue(rz_signal_t *sig)
{
    RZ_HEAP_STAT(enqueue_attempts, +=, 1);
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
#endif

static void rz_heap_fallback(void)
{
    rz_heap_queue_clear();
    rz_heap_using_candidates = false;
    RZ_HEAP_STAT(fallbacks, +=, 1);
}

#if RZ_HEAP_SCAN_BUDGET > 0
/* Charge each visited wait/dependent edge, including collisions and edges
   that would not enqueue an owner. Stop before processing the exhausted
   edge. In notify, the caller has already published the current owner and
   will resume scanning at its successor. No index is dropped or rebuilt. */
static inline bool rz_heap_budget_exhausted(bool seed)
{
    if (rz_heap_edge_budget != 0)
    {
        --rz_heap_edge_budget;
        return false;
    }
#ifdef RZ_HEAP_STATS
    if (seed)
        ++rz_heap_stats.budget_seed_scans;
    else
        ++rz_heap_stats.budget_notify_scans;
#else
    (void)seed;
#endif
    rz_heap_fallback();
    return true;
}
#endif

static size_t rz_heap_wait_slot(rz_channel_t channel, size_t capacity)
{
    uint64_t key = (uint64_t)channel;
    key = (key ^ (key >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
    key = (key ^ (key >> 27)) * UINT64_C(0x94d049bb133111eb);
    return (size_t)(key ^ (key >> 31)) & (capacity - 1);
}

#if RZ_HEAP_CHANNEL_HEADS
/* Return the link to a matching head or to the end of its bucket chain.
   Count head comparisons during seeding, subscription, and removal. */
static rz_heap_wait_head_t **rz_heap_find_wait_head(rz_channel_t channel)
{
    rz_heap_wait_head_t **link = &rz_heap_wait_buckets[rz_heap_wait_slot(channel, rz_heap_wait_capacity)];
    while (*link != NULL)
    {
        RZ_HEAP_STAT(wait_head_visits, +=, 1);
        if ((*link)->channel == channel)
            break;
        link = &(*link)->next;
    }
    return link;
}
#endif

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

    rz_heap_wait_entry_t **buckets = rz_malloc(capacity * sizeof(*buckets));
    if (buckets == NULL)
        return false;
    memset(buckets, 0, capacity * sizeof(*buckets));
    RZ_HEAP_STAT(wait_rehashes, +=, 1);
    RZ_HEAP_STAT(wait_rehash_slots, +=, rz_heap_wait_capacity);
    for (size_t i = 0; i < rz_heap_wait_capacity; i++)
    {
#if RZ_HEAP_CHANNEL_HEADS
        /* Head addresses stay fixed, including the first edge's target link. */
        rz_heap_wait_head_t *head = rz_heap_wait_buckets[i];
        while (head != NULL)
        {
            RZ_HEAP_STAT(wait_rehash_heads, +=, 1);
            rz_heap_wait_head_t *next = head->next;
            size_t slot = rz_heap_wait_slot(head->channel, capacity);
            head->next = buckets[slot];
            buckets[slot] = head;
            head = next;
        }
#else
        rz_heap_edge_t *edge = rz_heap_wait_buckets[i];
        while (edge != NULL)
        {
            RZ_HEAP_STAT(wait_rehash_edges, +=, 1);
            rz_heap_edge_t *next = edge->next_target;
            size_t slot = rz_heap_wait_slot(edge->trigger.key.channel, capacity);
            rz_heap_link_target(edge, &buckets[slot]);
            edge = next;
        }
#endif
    }
    rz_free(rz_heap_wait_buckets);
    rz_heap_account_index_memory(capacity * sizeof(*buckets), rz_heap_wait_capacity * sizeof(*buckets), false);
    rz_heap_wait_buckets = buckets;
    rz_heap_wait_capacity = capacity;
    RZ_HEAP_STAT(wait_bucket_bytes, =, capacity * sizeof(*buckets));
    return true;
}

static bool rz_heap_subscribe_at(rz_signal_t *sig, rz_heap_edge_t **link, rz_heap_trigger_t trigger, bool refresh)
{
    (void)refresh;
#if RZ_HEAP_CHANNEL_HEADS
    rz_heap_wait_head_t *head = NULL;
    if (trigger.mask == 0)
    {
        if (rz_heap_wait_capacity != 0)
            head = *rz_heap_find_wait_head(trigger.key.channel);
        if (head == NULL && rz_heap_wait_count >= rz_heap_wait_capacity - rz_heap_wait_capacity / 4
            && !rz_heap_grow_wait_buckets())
            return false;
    }
#else
    if (trigger.mask == 0 && rz_heap_wait_count >= rz_heap_wait_capacity - rz_heap_wait_capacity / 4
        && !rz_heap_grow_wait_buckets())
        return false;
#endif

    rz_heap_edge_t *edge = rz_malloc(sizeof(*edge));
    if (edge == NULL)
        return false;

#if RZ_HEAP_CHANNEL_HEADS
    if (trigger.mask == 0 && head == NULL)
    {
        head = rz_malloc(sizeof(*head));
        if (head == NULL)
        {
            rz_free(edge);
            return false;
        }
        size_t slot = rz_heap_wait_slot(trigger.key.channel, rz_heap_wait_capacity);
        *head = (rz_heap_wait_head_t){.channel = trigger.key.channel, .next = rz_heap_wait_buckets[slot]};
        rz_heap_wait_buckets[slot] = head;
        rz_heap_wait_count++;
        RZ_HEAP_STAT(wait_head_links, +=, 1);
        RZ_HEAP_STAT(live_wait_heads, +=, 1);
        RZ_HEAP_STAT(wait_head_bytes, +=, sizeof(*head));
        rz_heap_account_index_memory(sizeof(*head), 0, true);
    }
#endif

    edge->owner = sig;
    edge->next_subscription = *link;
    edge->trigger = trigger;
    *link = edge;
    if (trigger.mask == 0)
    {
#if RZ_HEAP_CHANNEL_HEADS
        rz_heap_link_target(edge, &head->edges);
#else
        size_t slot = rz_heap_wait_slot(trigger.key.channel, rz_heap_wait_capacity);
        rz_heap_link_target(edge, &rz_heap_wait_buckets[slot]);
        rz_heap_wait_count++;
#endif
    }
    else
    {
        rz_heap_link_target(edge, &trigger.key.source->dependents);
    }
    RZ_HEAP_STAT(edge_links, +=, 1);
    RZ_HEAP_STAT(live_edges, +=, 1);
    rz_heap_account_index_memory(sizeof(*edge), 0, true);
#if RZ_HEAP_SCHEDULER >= 3
    RZ_HEAP_STAT(delta_trigger_adds, +=, rz_heap_edge_trigger_count(trigger.mask));
    RZ_HEAP_STAT(delta_refresh_trigger_adds, +=, refresh ? rz_heap_edge_trigger_count(trigger.mask) : 0);
    RZ_HEAP_STAT(delta_refresh_edge_links, +=, refresh);
#endif
    return true;
}

#if RZ_HEAP_SCHEDULER < 3
static bool rz_heap_subscribe(rz_signal_t *sig, rz_heap_trigger_t trigger)
{
    for (rz_heap_edge_t *edge = sig->subscriptions; edge != NULL; edge = edge->next_subscription)
    {
        if (trigger.mask == 0 && edge->trigger.mask == 0 && edge->trigger.key.channel == trigger.key.channel)
            return true;
        if (trigger.mask != 0 && edge->trigger.mask != 0 && edge->trigger.key.source == trigger.key.source)
        {
            edge->trigger.mask |= trigger.mask;
            return true;
        }
    }
    return rz_heap_subscribe_at(sig, &sig->subscriptions, trigger, false);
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
        return rz_heap_subscribe(sig, (rz_heap_trigger_t){.key.channel = rz_unbox_int(rz_object_get_field(later, 0))});
    case RZ_TAG_LATER_TAIL:
    case RZ_TAG_LATER_WATCH:
    {
        rz_signal_t *source = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        unsigned mask = rz_object_tag(later) == RZ_TAG_LATER_TAIL ? RZ_DEP_TAIL : RZ_DEP_WATCH;
        return rz_heap_subscribe(sig, (rz_heap_trigger_t){.key.source = source, .mask = mask});
    }
    case RZ_TAG_LATER_NEVER:
        return true;
    default:
        return false;
    }
}
#endif

static void rz_heap_unsubscribe(rz_heap_edge_t **link, bool refresh)
{
    (void)refresh;
    rz_heap_edge_t *edge = *link;
    *link = edge->next_subscription;
    *edge->target_link = edge->next_target;
    if (edge->next_target != NULL)
        edge->next_target->target_link = edge->target_link;
#if RZ_HEAP_CHANNEL_HEADS
    else if (edge->trigger.mask == 0)
    {
        /* Only removal of a final edge can leave its channel head empty. */
        rz_heap_wait_head_t **head_link = rz_heap_find_wait_head(edge->trigger.key.channel);
        rz_heap_wait_head_t *head = *head_link;
        if (head->edges == NULL)
        {
            *head_link = head->next;
            rz_free(head);
            rz_heap_wait_count--;
            RZ_HEAP_STAT(wait_head_unlinks, +=, 1);
            RZ_HEAP_STAT(live_wait_heads, -=, 1);
            RZ_HEAP_STAT(wait_head_bytes, -=, sizeof(*head));
            rz_heap_account_index_memory(0, sizeof(*head), true);
        }
    }
#else
    if (edge->trigger.mask == 0)
        rz_heap_wait_count--;
#endif
#if RZ_HEAP_SCHEDULER >= 3
    RZ_HEAP_STAT(delta_trigger_removes, +=, rz_heap_edge_trigger_count(edge->trigger.mask));
    RZ_HEAP_STAT(delta_refresh_trigger_removes, +=, refresh ? rz_heap_edge_trigger_count(edge->trigger.mask) : 0);
    RZ_HEAP_STAT(delta_refresh_edge_unlinks, +=, refresh);
#endif
    rz_free(edge);
    RZ_HEAP_STAT(edge_unlinks, +=, 1);
    RZ_HEAP_STAT(live_edges, -=, 1);
    rz_heap_account_index_memory(0, sizeof(*edge), true);
}

static void rz_heap_detach(rz_signal_t *sig)
{
    while (sig->subscriptions != NULL)
        rz_heap_unsubscribe(&sig->subscriptions, false);
}

#if RZ_HEAP_SCHEDULER >= 3
static void rz_heap_retire_source(rz_signal_t *source)
{
    /* A consumed Later may release its source while its owner's old edge is still installed. */
    rz_heap_edge_t *edge = source->dependents;
    if (edge == NULL || edge->owner != rz_heap_transitioning)
        return;

    rz_heap_edge_t **link = &edge->owner->subscriptions;
    while (*link != edge)
        link = &(*link)->next_subscription;
    rz_heap_unsubscribe(link, true);
}

typedef struct
{
    rz_heap_trigger_t *triggers;
    size_t count, capacity;
    rz_heap_trigger_t inline_triggers[8];
} rz_heap_clock_t;

static inline int rz_heap_compare_triggers(rz_heap_trigger_t a, rz_heap_trigger_t b)
{
    if (a.mask == 0 && b.mask == 0)
        return (a.key.channel > b.key.channel) - (a.key.channel < b.key.channel);
    if (a.mask == 0 || b.mask == 0)
        return a.mask == 0 ? -1 : 1;

    uintptr_t source_a = (uintptr_t)a.key.source;
    uintptr_t source_b = (uintptr_t)b.key.source;
    return (source_a > source_b) - (source_a < source_b);
}

static int rz_heap_compare_trigger_slots(const void *a, const void *b)
{
    return rz_heap_compare_triggers(*(const rz_heap_trigger_t *)a, *(const rz_heap_trigger_t *)b);
}

static bool rz_heap_grow_clock(rz_heap_clock_t *clock)
{
    size_t capacity = clock->capacity * 2;
    if (capacity <= clock->capacity || capacity > SIZE_MAX / sizeof(*clock->triggers))
        return false;

    rz_heap_trigger_t *triggers = rz_malloc(capacity * sizeof(*triggers));
    if (triggers == NULL)
        return false;
    RZ_HEAP_STAT(delta_scratch_bytes, +=, capacity * sizeof(*triggers));
#ifdef RZ_HEAP_STATS
    if (rz_heap_stats.delta_scratch_bytes > rz_heap_stats.delta_scratch_peak_bytes)
        rz_heap_stats.delta_scratch_peak_bytes = rz_heap_stats.delta_scratch_bytes;
#endif
    memcpy(triggers, clock->triggers, clock->count * sizeof(*triggers));
    if (clock->triggers == clock->inline_triggers)
        RZ_HEAP_STAT(delta_spills, +=, 1);
    else
    {
        rz_free(clock->triggers);
        RZ_HEAP_STAT(delta_scratch_bytes, -=, clock->capacity * sizeof(*triggers));
    }
    clock->triggers = triggers;
    clock->capacity = capacity;
    return true;
}

static inline bool rz_heap_append_trigger(rz_heap_clock_t *clock, rz_heap_trigger_t trigger)
{
    if (clock->count == clock->capacity && !rz_heap_grow_clock(clock))
        return false;
    clock->triggers[clock->count++] = trigger;
    return true;
}

static bool rz_heap_collect_clock(rz_heap_clock_t *clock, rz_object_t *later)
{
    for (;;)
    {
        RZ_HEAP_STAT(delta_nodes, +=, 1);
        switch (rz_object_tag(later))
        {
        case RZ_TAG_LATER_APP:
            later = rz_unbox_ptr(rz_object_get_field(later, 1));
            break;
        case RZ_TAG_LATER_SYNC:
            if (!rz_heap_collect_clock(clock, rz_unbox_ptr(rz_object_get_field(later, 0))))
                return false;
            later = rz_unbox_ptr(rz_object_get_field(later, 1));
            break;
        case RZ_TAG_LATER_WAIT:
            return rz_heap_append_trigger(clock,
                (rz_heap_trigger_t){.key.channel = rz_unbox_int(rz_object_get_field(later, 0))});
        case RZ_TAG_LATER_TAIL:
        case RZ_TAG_LATER_WATCH:
        {
            rz_signal_t *source = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
            unsigned mask = rz_object_tag(later) == RZ_TAG_LATER_TAIL ? RZ_DEP_TAIL : RZ_DEP_WATCH;
            return rz_heap_append_trigger(clock, (rz_heap_trigger_t){.key.source = source, .mask = mask});
        }
        case RZ_TAG_LATER_NEVER:
            return true;
        default:
            return false;
        }
    }
}

static void rz_heap_normalize_clock(rz_heap_clock_t *clock)
{
    if (clock->count < 2)
        return;

    rz_heap_trigger_t *triggers = clock->triggers;
    if (triggers == clock->inline_triggers)
    {
        for (size_t i = 1; i < clock->count; i++)
        {
            rz_heap_trigger_t trigger = triggers[i];
            size_t j = i;
            while (j > 0 && rz_heap_compare_triggers(trigger, triggers[j - 1]) < 0)
            {
                triggers[j] = triggers[j - 1];
                j--;
            }
            triggers[j] = trigger;
        }
    }
    else
        qsort(triggers, clock->count, sizeof(*triggers), rz_heap_compare_trigger_slots);

    size_t unique = 1;
    for (size_t i = 1; i < clock->count; i++)
    {
        if (rz_heap_compare_triggers(triggers[unique - 1], triggers[i]) == 0)
            triggers[unique - 1].mask |= triggers[i].mask;
        else
            triggers[unique++] = triggers[i];
    }
    clock->count = unique;
}

static void rz_heap_update_trigger_mask(rz_heap_edge_t *edge, unsigned mask)
{
    if (edge->trigger.mask == mask)
        return;

    /* Matching source keys share the physical edge across tail and watch. */
#ifdef RZ_HEAP_STATS
    unsigned adds = rz_heap_source_trigger_count(mask & ~edge->trigger.mask);
    unsigned removes = rz_heap_source_trigger_count(edge->trigger.mask & ~mask);
    RZ_HEAP_STAT(delta_mask_updates, +=, 1);
    RZ_HEAP_STAT(delta_trigger_adds, +=, adds);
    RZ_HEAP_STAT(delta_trigger_removes, +=, removes);
    RZ_HEAP_STAT(delta_refresh_trigger_adds, +=, adds);
    RZ_HEAP_STAT(delta_refresh_trigger_removes, +=, removes);
#endif
    edge->trigger.mask = mask;
}

static bool rz_heap_patch_clock(rz_signal_t *sig, const rz_heap_clock_t *clock, bool refresh)
{
    rz_heap_edge_t **link = &sig->subscriptions;
    size_t i = 0;
    while (*link != NULL || i < clock->count)
    {
        rz_heap_edge_t *edge = *link;
        int cmp = edge == NULL ? 1 : i == clock->count ? -1
                                : rz_heap_compare_triggers(edge->trigger, clock->triggers[i]);
        if (cmp < 0)
        {
            rz_heap_unsubscribe(link, refresh);
            continue;
        }
        if (cmp == 0)
            rz_heap_update_trigger_mask(edge, clock->triggers[i].mask);
        else if (!rz_heap_subscribe_at(sig, link, clock->triggers[i], refresh))
            return false;

        link = &(*link)->next_subscription;
        i++;
    }
    return true;
}
#endif

static void rz_heap_clear_index(void)
{
    for (rz_signal_t *sig = rz_heap_head.next; sig != NULL && sig != &rz_heap_tail; sig = sig->next)
    {
        RZ_HEAP_STAT(index_clear_visits, +=, 1);
        rz_heap_detach(sig);
    }
    rz_free(rz_heap_wait_buckets);
    rz_heap_account_index_memory(0, rz_heap_wait_capacity * sizeof(*rz_heap_wait_buckets), false);
    rz_heap_wait_buckets = NULL;
    rz_heap_wait_capacity = 0;
    RZ_HEAP_STAT(wait_bucket_bytes, =, 0);
}

static void rz_heap_index_init(void)
{
    rz_heap_queue_clear();
    rz_heap_clear_index();
    rz_heap_release_queue();
    rz_heap_using_candidates = false;
    rz_heap_index_available = true;
#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_transitioning = NULL;
#endif
}

static void rz_heap_index_disable(void)
{
    if (rz_heap_using_candidates)
        rz_heap_fallback();
    rz_heap_index_available = false;
    rz_heap_clear_index();
#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_release_queue();
#endif
}

#if RZ_HEAP_SCHEDULER >= 3
#if RZ_HEAP_STABLE_TAIL == 1
static inline bool rz_heap_stable_tail(const rz_signal_t *sig)
{
    RZ_HEAP_STAT(stable_tail_checks, +=, 1);
    const rz_heap_edge_t *edge = sig->subscriptions;
    if (edge == NULL || edge->next_subscription != NULL)
        return false;

    /* Inspect only the new, owned tail and the edge that survived advancement. */
    rz_object_t *later = rz_unbox_ptr(sig->tail);
    for (;;)
    {
        RZ_HEAP_STAT(stable_tail_nodes, +=, 1);
        switch (rz_object_tag(later))
        {
        case RZ_TAG_LATER_APP:
            later = rz_unbox_ptr(rz_object_get_field(later, 1));
            break;
        case RZ_TAG_LATER_WAIT:
            return edge->trigger.mask == 0
                   && edge->trigger.key.channel == rz_unbox_int(rz_object_get_field(later, 0));
        case RZ_TAG_LATER_TAIL:
        case RZ_TAG_LATER_WATCH:
        {
            unsigned mask = rz_object_tag(later) == RZ_TAG_LATER_TAIL ? RZ_DEP_TAIL : RZ_DEP_WATCH;
            return edge->trigger.mask == mask
                   && edge->trigger.key.source == (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        }
        default:
            return false;
        }
    }
}
#elif RZ_HEAP_STABLE_TAIL == 2
/* Decode singleton refreshes once. A changed key uses the same allocation
   order as the sorted patch; more complex clocks use the existing collector. */
static inline bool rz_heap_refresh_singleton(rz_signal_t *sig)
{
    RZ_HEAP_STAT(stable_tail_checks, +=, 1);
    rz_heap_edge_t **link = &sig->subscriptions;
    rz_heap_edge_t *edge = *link;
    if (edge == NULL || edge->next_subscription != NULL)
        return false;

    rz_object_t *later = rz_unbox_ptr(sig->tail);
    rz_heap_trigger_t trigger;
    for (;;)
    {
        RZ_HEAP_STAT(stable_tail_nodes, +=, 1);
        switch (rz_object_tag(later))
        {
        case RZ_TAG_LATER_APP:
            later = rz_unbox_ptr(rz_object_get_field(later, 1));
            continue;
        case RZ_TAG_LATER_WAIT:
            trigger = (rz_heap_trigger_t){.key.channel = rz_unbox_int(rz_object_get_field(later, 0))};
            break;
        case RZ_TAG_LATER_TAIL:
        case RZ_TAG_LATER_WATCH:
            trigger = (rz_heap_trigger_t){
                .key.source = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0)),
                .mask = rz_object_tag(later) == RZ_TAG_LATER_TAIL ? RZ_DEP_TAIL : RZ_DEP_WATCH,
            };
            break;
        case RZ_TAG_LATER_NEVER:
            rz_heap_unsubscribe(link, true);
            return true;
        default:
            return false;
        }
        break;
    }

    int cmp = rz_heap_compare_triggers(edge->trigger, trigger);
    if (cmp == 0)
    {
        if (edge->trigger.mask == trigger.mask)
            RZ_HEAP_STAT(stable_tail_skips, +=, 1);
        else
            rz_heap_update_trigger_mask(edge, trigger.mask);
        return true;
    }
    if (cmp < 0)
        rz_heap_unsubscribe(link, true);
    if (!rz_heap_subscribe_at(sig, link, trigger, true))
    {
        rz_heap_index_disable();
        return true;
    }
    if (cmp > 0)
        rz_heap_unsubscribe(&(*link)->next_subscription, true);
    return true;
}
#endif

static void rz_heap_delta_update(rz_signal_t *sig, bool refresh)
{
    if (!rz_heap_index_available)
        return;

    RZ_HEAP_STAT(delta_attempts, +=, 1);
    RZ_HEAP_STAT(delta_refreshes, +=, refresh);
#if RZ_HEAP_STABLE_TAIL == 2
    if (refresh && rz_heap_refresh_singleton(sig))
        return;
#elif RZ_HEAP_STABLE_TAIL == 1
    /* A matching singleton already represents the complete new descriptor set. */
    if (refresh && rz_heap_stable_tail(sig))
    {
        RZ_HEAP_STAT(stable_tail_skips, +=, 1);
        return;
    }
#endif
    rz_heap_clock_t clock;
    clock.triggers = clock.inline_triggers;
    clock.count = 0;
    clock.capacity = sizeof(clock.inline_triggers) / sizeof(*clock.inline_triggers);
    bool ok = rz_heap_collect_clock(&clock, rz_unbox_ptr(sig->tail));
    if (ok)
    {
        rz_heap_normalize_clock(&clock);
        ok = rz_heap_patch_clock(sig, &clock, refresh);
    }
    if (clock.triggers != clock.inline_triggers)
    {
        rz_free(clock.triggers);
        RZ_HEAP_STAT(delta_scratch_bytes, -=, clock.capacity * sizeof(*clock.triggers));
    }
    if (!ok)
        rz_heap_index_disable();
}
#endif

static void rz_heap_attach(rz_signal_t *sig)
{
#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_delta_update(sig, false);
#else
    if (rz_heap_index_available && !rz_heap_index_later(sig, rz_unbox_ptr(sig->tail)))
        rz_heap_index_disable();
#endif
}

#if RZ_HEAP_SCHEDULER >= 3
static void rz_heap_attach_survivors(rz_signal_t *current)
{
    /* Advance inserts immediately before current. Surviving insertions form
       a contiguous range in that prefix after the result is released. */
    for (rz_signal_t *sig = current->prev; sig->queue_pos == RZ_HEAP_UNINDEXED; sig = sig->prev)
    {
        sig->queue_pos = 0;
#if RZ_HEAP_SCHEDULER == 4 && RZ_HEAP_DEFER_BLOCKS
        /* Register from current backwards, so next always bounds the indexed
           order. Earlier survivors still have no block until their turn. */
        if (rz_heap_index_available && !rz_heap_block_insert(sig, sig->prev, sig->next))
            rz_heap_index_disable();
#endif
        rz_heap_attach(sig);
    }
}
#endif

static void rz_heap_seed(rz_channel_t channel)
{
    if (!rz_heap_index_available)
    {
        RZ_HEAP_STAT(fallbacks, +=, 1);
        return;
    }
#if RZ_HEAP_SCAN_BUDGET == -1
    RZ_HEAP_STAT(budget_forced_scans, +=, 1);
    return;
#elif RZ_HEAP_SCAN_BUDGET > 0
    /* Compute ceil(N*p/100) without overflowing size_t. */
    rz_heap_edge_budget = (rz_heap_size / 100) * RZ_HEAP_SCAN_BUDGET
        + ((rz_heap_size % 100) * RZ_HEAP_SCAN_BUDGET + 99) / 100;
#endif
    rz_heap_using_candidates = true;
#if RZ_HEAP_SCHEDULER == 2
    rz_heap_pending_limit = rz_heap_size / 8;
    if (rz_heap_pending_limit < 64)
        rz_heap_pending_limit = 64;
#endif
    if (rz_heap_wait_capacity == 0)
        return;
#if RZ_HEAP_CHANNEL_HEADS
    rz_heap_wait_head_t *head = *rz_heap_find_wait_head(channel);
    if (head == NULL)
        return;
    for (rz_heap_edge_t *edge = head->edges;
         edge != NULL && rz_heap_using_candidates; edge = edge->next_target)
    {
        RZ_HEAP_STAT(wait_edge_visits, +=, 1);
#if RZ_HEAP_SCAN_BUDGET > 0
        if (rz_heap_budget_exhausted(true))
            break;
#endif
        rz_heap_enqueue(edge->owner);
    }
#else
    size_t slot = rz_heap_wait_slot(channel, rz_heap_wait_capacity);
    for (rz_heap_edge_t *edge = rz_heap_wait_buckets[slot];
         edge != NULL && rz_heap_using_candidates; edge = edge->next_target)
    {
        RZ_HEAP_STAT(wait_edge_visits, +=, 1);
#if RZ_HEAP_SCAN_BUDGET > 0
        if (rz_heap_budget_exhausted(true))
            break;
#endif
        if (edge->trigger.key.channel == channel)
            rz_heap_enqueue(edge->owner);
    }
#endif
}

static void rz_heap_notify(rz_signal_t *source)
{
    /* New allocations and replaced tails are at or before the current cursor. */
    unsigned mask = RZ_DEP_TAIL;
    bool checked_watch = false;
    for (rz_heap_edge_t *edge = source->dependents;
         edge != NULL && rz_heap_using_candidates; edge = edge->next_target)
    {
        RZ_HEAP_STAT(dependent_edge_visits, +=, 1);
#if RZ_HEAP_SCAN_BUDGET > 0
        if (rz_heap_budget_exhausted(false))
            break;
#endif
#if RZ_HEAP_SCHEDULER == 4
        if (!rz_heap_block_before(source, edge->owner))
#else
        if (edge->owner->order <= source->order)
#endif
            continue;
        if (edge->trigger.mask == RZ_DEP_WATCH && !checked_watch)
        {
            checked_watch = true;
            if (rz_object_tag(rz_unbox_ptr(source->head)) == RZ_TAG_SOME)
                mask |= RZ_DEP_WATCH;
        }
        if ((edge->trigger.mask & mask) != 0)
            rz_heap_enqueue(edge->owner);
    }
}

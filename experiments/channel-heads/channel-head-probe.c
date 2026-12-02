#include <assert.h>
#include "allocation.h"

static unsigned index_allocations_until_failure;
static unsigned injected_failures;
static size_t live_allocations;

static void *probe_alloc(size_t size, const char *file)
{
    if (strstr(file, "heap_index.h") && index_allocations_until_failure != 0
        && --index_allocations_until_failure == 0) {
        injected_failures++;
        return NULL;
    }
    void *ptr = malloc(size);
    assert(ptr != NULL);
    live_allocations++;
    return ptr;
}

static void probe_free(void *ptr)
{
    if (ptr != NULL) {
        assert(live_allocations != 0);
        live_allocations--;
    }
    free(ptr);
}

#undef rz_malloc
#undef rz_free
#define rz_malloc(size) probe_alloc(size, __FILE__)
#define rz_free(ptr) probe_free(ptr)
#define RZ_HEAP_STATS 1
#include "rizzo.h"

#if !RZ_HEAP_CHANNEL_HEADS || RZ_HEAP_SCHEDULER != 4
#error "This probe requires channel heads and scheduler 4"
#endif

enum { HOT_EDGES = 128, COLD_CHANNELS = 40, MAX_WAITERS = HOT_EDGES + COLD_CHANNELS };
static struct {
    rz_signal_t *signal;
    rz_channel_t channel;
    int64_t head;
} waiters[MAX_WAITERS];

static void add(int id, rz_channel_t channel)
{
    assert(waiters[id].signal == NULL);
    rz_box_t box = rz_builtin_make_channel_signal(channel, rz_make_int(-1));
    waiters[id].signal = (rz_signal_t *)rz_unbox_ptr(box);
    waiters[id].channel = channel;
    waiters[id].head = -1;
}

static void remove_waiter(int id)
{
    assert(waiters[id].signal != NULL);
    rz_refcount_dec((rz_object_t *)waiters[id].signal);
    waiters[id].signal = NULL;
}

static void step(rz_channel_t channel, int64_t value)
{
    rz_heap_update(channel, rz_make_int(value));
    for (int id = 0; id < MAX_WAITERS; id++) {
        rz_signal_t *signal = waiters[id].signal;
        if (signal == NULL)
            continue;
        bool updated = waiters[id].channel == channel;
        if (updated)
            waiters[id].head = value;
        assert(rz_signal_updated(signal) == updated);
        assert(signal->head.kind == RZ_BOX_INT);
        assert(rz_unbox_int(signal->head) == waiters[id].head);
    }
    assert(rz_heap_cursor == &rz_heap_tail && !rz_heap_updating);
}

static void check_counts(size_t edges, size_t heads)
{
    assert(rz_heap_stats.live_edges == edges);
    assert(rz_heap_stats.live_wait_heads == heads);
    assert(rz_heap_wait_count == heads);
    assert(rz_heap_stats.wait_head_links - rz_heap_stats.wait_head_unlinks == heads);
    assert(rz_heap_stats.wait_head_bytes == heads * sizeof(rz_heap_wait_head_t));
    assert(rz_heap_stats.wait_bucket_bytes == rz_heap_wait_capacity * sizeof(*rz_heap_wait_buckets));
    assert(rz_heap_stats.index_live_bytes ==
           edges * sizeof(rz_heap_edge_t) + rz_heap_stats.wait_head_bytes);
    assert(rz_heap_stats.index_reserved_bytes ==
           rz_heap_stats.wait_bucket_bytes + rz_heap_stats.block_bytes);
    assert(rz_heap_stats.index_bytes ==
           rz_heap_stats.index_live_bytes + rz_heap_stats.index_reserved_bytes);
}

static void reset(void)
{
    for (int id = 0; id < MAX_WAITERS; id++)
        if (waiters[id].signal != NULL)
            remove_waiter(id);
    assert(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail);
    check_counts(0, 0);
    assert(rz_heap_stats.edge_links == rz_heap_stats.edge_unlinks);
    rz_heap_init();
    assert(rz_heap_index_available);
    assert(rz_heap_wait_capacity == 0 && rz_heap_wait_buckets == NULL);
    assert(live_allocations == 0);
}

static void check_seed(rz_channel_t channel, int64_t value, size_t edges, size_t min_heads, size_t max_heads)
{
    uint64_t edge_visits = rz_heap_stats.wait_edge_visits;
    uint64_t head_visits = rz_heap_stats.wait_head_visits;
    uint64_t candidates = rz_heap_stats.candidate_visits;
    step(channel, value);
    assert(rz_heap_stats.wait_edge_visits - edge_visits == edges);
    assert(rz_heap_stats.candidate_visits - candidates == edges);
    assert(rz_heap_stats.wait_head_visits - head_visits >= min_heads);
    assert(rz_heap_stats.wait_head_visits - head_visits <= max_heads);
    assert(rz_heap_stats.scan_visits == 0 && rz_heap_stats.fallbacks == 0);
}

static void test_collisions_and_growth(void)
{
    const rz_channel_t hot = -1;
    for (int id = 0; id < HOT_EDGES; id++) {
        add(id, hot);
        check_counts(id + 1, 1);
    }
    assert(rz_heap_stats.wait_rehashes == 1);
    assert(rz_heap_stats.wait_rehash_heads == 0);
    check_seed(hot, 11, HOT_EDGES, 1, 1);

    /* The final capacity is 64. All these distinct keys share one slot even
       after growth, so an absent key must examine heads but no wait edges. */
    rz_channel_t cold[COLD_CHANNELS], channel = 1;
    size_t slot = rz_heap_wait_slot(hot, 64);
    for (int i = 0; i < COLD_CHANNELS; i++) {
        while (rz_heap_wait_slot(channel, 64) != slot)
            channel++;
        cold[i] = channel++;
        add(HOT_EDGES + i, cold[i]);
    }
    while (rz_heap_wait_slot(channel, 64) != slot)
        channel++;
    assert(rz_heap_wait_capacity == 64);
    assert(rz_heap_stats.wait_rehashes == 3);
    assert(rz_heap_stats.wait_rehash_heads == 12 + 24);
    assert(rz_heap_stats.wait_rehash_edges == 0);
    check_counts(MAX_WAITERS, COLD_CHANNELS + 1);
    check_seed(channel, 12, 0, COLD_CHANNELS + 1, COLD_CHANNELS + 1);
    check_seed(hot, 13, HOT_EDGES, 1, COLD_CHANNELS + 1);
    for (int i = 0; i < COLD_CHANNELS; i++)
        check_seed(cold[i], 14 + i, 1, 1, COLD_CHANNELS + 1);

    /* Remove the oldest edge first, then the remaining edges on that head. */
    for (int id = 0; id < HOT_EDGES - 1; id++)
        remove_waiter(id);
    check_counts(COLD_CHANNELS + 1, COLD_CHANNELS + 1);
    check_seed(hot, 55, 1, 1, COLD_CHANNELS + 1);
    uint64_t unlinks = rz_heap_stats.wait_head_unlinks;
    remove_waiter(HOT_EDGES - 1);
    check_counts(COLD_CHANNELS, COLD_CHANNELS);
    assert(rz_heap_stats.wait_head_unlinks == unlinks + 1);
    check_seed(hot, 56, 0, COLD_CHANNELS, COLD_CHANNELS);
    add(0, hot);
    check_counts(COLD_CHANNELS + 1, COLD_CHANNELS + 1);
    check_seed(hot, 57, 1, 1, COLD_CHANNELS + 1);
    check_seed(cold[COLD_CHANNELS / 2], 58, 1, 1, COLD_CHANNELS + 1);
    reset();
}

static void check_disabled(void)
{
    assert(!rz_heap_index_available);
    check_counts(0, 0);
    assert(rz_heap_stats.index_bytes == 0);
    assert(rz_heap_wait_buckets == NULL);
}

static void test_initial_failure(unsigned fail_at)
{
    unsigned failures = injected_failures;
    index_allocations_until_failure = fail_at;
    /* Fail initial bucket, edge or head allocation. */
    add(0, 1);
    assert(injected_failures == failures + 1);
    check_disabled();
    step(1, 10);
    add(1, 2);
    step(2, 20);
    step(1, 30);
    assert(rz_heap_stats.fallbacks == 3);
    reset();
}

static rz_box_t switch_channel(size_t argc, rz_box_t *args)
{
    assert(argc == 3);
    return rz_builtin_make_channel_signal(rz_unbox_int(args[0]), args[2]);
}

static void test_refresh_failure(unsigned fail_at)
{
    const rz_channel_t old = 1, next = 100;
    rz_box_t delayed = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1,
        rz_lift_c_fun(switch_channel, 3, (rz_box_t[]){rz_make_channel(next)}, 1)));
    rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delayed, rz_builtin_make_wait_later(old)));
    waiters[0].signal = (rz_signal_t *)rz_signal_ctor(rz_make_int(-1), tail);
    waiters[0].channel = old;
    waiters[0].head = -1;

    /* Keep the old channel alive and fill the initial table to its limit.
       Refresh must grow buckets and allocate a new edge and head. */
    add(1, old);
    for (int i = 2; i <= 12; i++)
        add(i, i);
    assert(rz_heap_wait_capacity == 16);
    check_counts(13, 12);
    unsigned failures = injected_failures;
    index_allocations_until_failure = fail_at;
    step(old, 10);
    waiters[0].channel = next;
    if (fail_at != 0) {
        assert(injected_failures == failures + 1);
        assert(rz_heap_stats.fallbacks == 1);
        check_disabled();
    } else {
        assert(rz_heap_index_available && rz_heap_wait_capacity == 32);
        assert(rz_heap_stats.wait_rehash_heads == 12);
        check_counts(13, 13);
    }
    /* The second waiter on the old channel must not be lost during fallback,
       and the new subscription must work on the next event. */
    step(next, 20);
    step(old, 30);
    step(2, 40);
    reset();
}

int main(void)
{
    rz_heap_init();
    test_collisions_and_growth();
    for (unsigned fail_at = 1; fail_at <= 3; fail_at++)
        test_initial_failure(fail_at);
    for (unsigned fail_at = 0; fail_at <= 3; fail_at++)
        test_refresh_failure(fail_at);
    puts("Channel head collision, growth, removal, recreation, and allocation fallback checks passed.");
    return 0;
}

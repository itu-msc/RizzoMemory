#include <assert.h>
#include <stdint.h>
#include "allocation.h"

static unsigned fail_index_alloc;
static size_t live_allocations;
static uintptr_t retiring_source;
static unsigned source_frees;

static void *probe_alloc(size_t size, const char *file)
{
    if (fail_index_alloc && strstr(file, "heap_index.h") && --fail_index_alloc == 0) {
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
        if ((uintptr_t)ptr == retiring_source) {
            source_frees++;
            retiring_source = 0;
        }
        assert(live_allocations > 0);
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

#if !RZ_HEAP_STABLE_TAIL || RZ_HEAP_SCHEDULER != 4
#error "This probe requires scheduler 4 with stable tails"
#endif

static rz_signal_t *signal(rz_box_t box)
{
    assert(box.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(box)) == RZ_SIGNAL);
    return (rz_signal_t *)rz_unbox_ptr(box);
}

static rz_box_t make_signal(int64_t head, rz_box_t later, rz_fun *fn, rz_box_t *captures, size_t n)
{
    rz_box_t delay = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, rz_lift_c_fun(fn, n + 2, captures, n)));
    rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delay, later));
    return rz_make_ptr_sig(rz_signal_ctor(rz_make_int(head), tail));
}

static void check_signal(rz_box_t box, int64_t head, bool updated)
{
    assert(signal(box)->head.kind == RZ_BOX_INT);
    assert(rz_unbox_int(signal(box)->head) == head);
    assert(rz_signal_updated(signal(box)) == updated);
}

static void check_wait(rz_box_t box, rz_channel_t channel)
{
    rz_heap_edge_t *edge = signal(box)->subscriptions;
    assert(edge != NULL && edge->next_subscription == NULL && edge->owner == signal(box));
    assert(edge->trigger.mask == 0 && edge->trigger.key.channel == channel);
}

static void check_source(rz_box_t box, rz_box_t source, unsigned mask)
{
    rz_heap_edge_t *edge = signal(box)->subscriptions;
    assert(edge != NULL && edge->next_subscription == NULL && edge->owner == signal(box));
    assert(edge->trigger.mask == mask && edge->trigger.key.source == signal(source));
    assert(signal(source)->dependents == edge && edge->next_target == NULL);
}

static void step(rz_channel_t channel, rz_box_t value)
{
    rz_step(channel, value);
    assert(rz_heap_cursor == &rz_heap_tail && !rz_heap_updating && rz_heap_transitioning == NULL);
}

static void reset(void)
{
    assert(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
    assert(rz_heap_stats.live_edges == 0 && rz_heap_stats.edge_links == rz_heap_stats.edge_unlinks);
    assert(rz_heap_stats.delta_scratch_bytes == 0 && rz_heap_wait_count == 0);
#if RZ_HEAP_CHANNEL_HEADS
    assert(rz_heap_stats.live_wait_heads == 0);
    assert(rz_heap_stats.wait_head_links == rz_heap_stats.wait_head_unlinks);
#endif
    rz_heap_init();
    assert(rz_heap_index_available && rz_heap_wait_buckets == NULL && live_allocations == 0);
}

static rz_box_t switch_wait(size_t argc, rz_box_t *args)
{
    assert(argc == 3);
    return rz_builtin_make_channel_signal(rz_unbox_int(args[0]), args[2]);
}

static rz_box_t on_switch(rz_channel_t old, rz_channel_t next)
{
    return make_signal(-1, rz_builtin_make_wait_later(old), switch_wait,
                       (rz_box_t[]){rz_make_channel(next)}, 1);
}

static void test_waits(void)
{
    rz_box_t stable = rz_builtin_make_channel_signal(1, rz_make_int(-1));
    rz_heap_edge_t *edge = signal(stable)->subscriptions;
    uint64_t nodes = rz_heap_stats.delta_nodes;
    step(1, rz_make_int(10));
    check_signal(stable, 10, true);
    check_wait(stable, 1);
    assert(signal(stable)->subscriptions == edge);
    assert(rz_heap_stats.stable_tail_checks == 1 && rz_heap_stats.stable_tail_skips == 1);
    assert(rz_heap_stats.stable_tail_nodes == 2 && rz_heap_stats.delta_nodes == nodes);
    assert(rz_heap_stats.delta_stable_hits == 1);
    assert(rz_heap_stats.delta_refresh_edge_links == 0 && rz_heap_stats.delta_refresh_edge_unlinks == 0);
    rz_refcount_dec_box(stable);

    rz_box_t changed = on_switch(1, 2);
    step(1, rz_make_int(20));
    check_signal(changed, 20, true);
    check_wait(changed, 2);
    assert(rz_heap_stats.stable_tail_checks == 2 && rz_heap_stats.stable_tail_skips == 1);
    assert(rz_heap_stats.delta_refresh_edge_links == 1 && rz_heap_stats.delta_refresh_edge_unlinks == 1);
    step(1, rz_make_int(30));
    check_signal(changed, 20, false);
    step(2, rz_make_int(40));
    check_signal(changed, 40, true);
    assert(rz_heap_stats.stable_tail_checks == 3 && rz_heap_stats.stable_tail_skips == 2);
    assert(rz_heap_stats.scan_visits == 0 && rz_heap_stats.fallbacks == 0);
    rz_refcount_dec_box(changed);
    reset();
}

static rz_box_t observer(rz_box_t source, unsigned mask, unsigned next_mask, int64_t head);

static rz_box_t observer_step(size_t argc, rz_box_t *args)
{
    assert(argc == 5);
    unsigned mask = rz_unbox_int(args[1]), next_mask = rz_unbox_int(args[2]);
    int64_t value = mask == RZ_DEP_TAIL ? 100 : rz_unbox_int(args[4]);
    rz_refcount_dec_box(args[4]);
    return observer(args[0], next_mask, next_mask, value);
}

/* Consumes source. Its closure retains a second reference so watch ticks can
   construct a new subscription even though watch returns the event payload. */
static rz_box_t observer(rz_box_t source, unsigned mask, unsigned next_mask, int64_t head)
{
    rz_refcount_inc_box(source);
    rz_box_t later = rz_make_ptr(rz_ctor_var(mask == RZ_DEP_TAIL ? RZ_TAG_LATER_TAIL : RZ_TAG_LATER_WATCH, 1, source));
    return make_signal(head, later, observer_step, (rz_box_t[]){source, rz_make_int(mask), rz_make_int(next_mask)}, 3);
}

static void test_masks(unsigned old_mask, unsigned new_mask)
{
    rz_box_t source = rz_builtin_make_channel_signal(1, rz_builtin_make_nothing());
    rz_refcount_inc_box(source);
    rz_box_t dependent = observer(source, old_mask, new_mask, -1);
    rz_heap_edge_t *edge = signal(dependent)->subscriptions;
    step(1, rz_builtin_make_just(rz_make_int(11)));
    check_signal(dependent, old_mask == RZ_DEP_TAIL ? 100 : 11, true);
    check_source(dependent, source, new_mask);
    assert(signal(dependent)->subscriptions == edge);
    assert(rz_heap_stats.stable_tail_checks == 2 && rz_heap_stats.stable_tail_skips == 1);
    assert(rz_heap_stats.delta_mask_updates == 1);
    assert(rz_heap_stats.delta_refresh_edge_links == 0 && rz_heap_stats.delta_refresh_edge_unlinks == 0);

    step(1, rz_builtin_make_nothing());
    check_signal(dependent, 100, new_mask == RZ_DEP_TAIL);
    assert(rz_heap_stats.stable_tail_checks == (new_mask == RZ_DEP_TAIL ? 4 : 3));
    step(1, rz_builtin_make_just(rz_make_int(22)));
    check_signal(dependent, new_mask == RZ_DEP_TAIL ? 100 : 22, true);
    check_source(dependent, source, new_mask);
    assert(rz_heap_stats.stable_tail_checks - rz_heap_stats.stable_tail_skips == 1);
    assert(rz_heap_stats.delta_mask_updates == 1);
    assert(rz_heap_stats.fallbacks == 0 && rz_heap_stats.scan_visits == 0);
    rz_refcount_dec_box(dependent);
    rz_refcount_dec_box(source);
    reset();
}

static rz_box_t sync_waits(rz_channel_t left, rz_channel_t right, int64_t head);

static rz_box_t sync_step(size_t argc, rz_box_t *args)
{
    assert(argc == 4);
    rz_object_t *result = rz_unbox_ptr(args[3]);
    int tag = rz_object_tag(result);
    assert(tag == RZ_TAG_SYNC_LEFT || tag == RZ_TAG_SYNC_RIGHT);
    int64_t value = rz_unbox_int(rz_object_get_field(result, 0));
    rz_refcount_dec(result);
    return sync_waits(rz_unbox_int(args[1]), rz_unbox_int(args[0]), tag == RZ_TAG_SYNC_LEFT ? value : -value);
}

static rz_box_t sync_waits(rz_channel_t left, rz_channel_t right, int64_t head)
{
    rz_box_t later = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_SYNC, 2,
        rz_builtin_make_wait_later(left), rz_builtin_make_wait_later(right)));
    return make_signal(head, later, sync_step, (rz_box_t[]){rz_make_channel(left), rz_make_channel(right)}, 2);
}

static rz_box_t expand_sync(size_t argc, rz_box_t *args)
{
    assert(argc == 4);
    return sync_waits(rz_unbox_int(args[0]), rz_unbox_int(args[1]), rz_unbox_int(args[3]));
}

static void test_sync(void)
{
    rz_box_t box = make_signal(-1, rz_builtin_make_wait_later(1), expand_sync,
                               (rz_box_t[]){rz_make_channel(1), rz_make_channel(2)}, 2);
    assert(rz_heap_stats.live_edges == 1);
    step(1, rz_make_int(4));
    check_signal(box, 4, true);
    assert(rz_heap_stats.live_edges == 2 && rz_heap_stats.delta_refresh_edge_links == 1);
    assert(rz_heap_stats.stable_tail_checks == 1 && rz_heap_stats.stable_tail_skips == 0);
    uint64_t nodes = rz_heap_stats.delta_nodes;
    step(1, rz_make_int(5));
    check_signal(box, 5, true);
    step(1, rz_make_int(6));
    check_signal(box, -6, true);
    step(2, rz_make_int(7));
    check_signal(box, -7, true);
    assert(rz_heap_stats.live_edges == 2);
    assert(rz_heap_stats.stable_tail_checks == 4 && rz_heap_stats.stable_tail_skips == 0);
    assert(rz_heap_stats.delta_nodes > nodes && rz_heap_stats.delta_stable_hits == 3);
    assert(rz_heap_stats.delta_refresh_edge_links == 1 && rz_heap_stats.delta_refresh_edge_unlinks == 0);
    assert(rz_heap_stats.fallbacks == 0 && rz_heap_stats.scan_visits == 0);
    rz_refcount_dec_box(box);
    reset();
}

static rz_box_t retire_sync_step(size_t argc, rz_box_t *args)
{
    assert(argc == 3);
    assert(source_frees == 1 && retiring_source == 0);
    rz_heap_edge_t *edge = rz_heap_transitioning->subscriptions;
    assert(edge != NULL && edge->next_subscription == NULL && edge->trigger.mask == 0);
    assert(edge->trigger.key.channel == rz_unbox_int(args[0]));
    rz_object_t *result = rz_unbox_ptr(args[2]);
    assert(rz_object_tag(result) == RZ_TAG_SYNC_LEFT);
    rz_box_t value = rz_object_get_field(result, 0);
    rz_refcount_inc_box(value);
    rz_refcount_dec(result);
    return rz_builtin_make_channel_signal(rz_unbox_int(args[0]), value);
}

static rz_box_t retire_step(size_t argc, rz_box_t *args)
{
    assert(argc == 3);
    /* The old watch was the source's sole owner. It must be freed inside
       advancement before the continuation can allocate the refreshed result. */
    assert(source_frees == 1 && retiring_source == 0);
    assert(rz_heap_transitioning->subscriptions == NULL);
    return rz_builtin_make_channel_signal(rz_unbox_int(args[0]), args[2]);
}

static void test_retirement(bool keep_wait)
{
    source_frees = 0;
    rz_box_t source = rz_builtin_make_channel_signal(1, rz_builtin_make_nothing());
    retiring_source = (uintptr_t)rz_unbox_ptr(source);
    rz_box_t later = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_WATCH, 1, source));
    if (keep_wait)
        later = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_SYNC, 2, later, rz_builtin_make_wait_later(2)));
    rz_box_t dependent = make_signal(-1, later, keep_wait ? retire_sync_step : retire_step,
                                     (rz_box_t[]){rz_make_channel(2)}, 1);
    assert(signal(source)->_base.refcount == 1);
    if (!keep_wait)
        check_source(dependent, source, RZ_DEP_WATCH);
    assert(rz_heap_stats.live_edges == (keep_wait ? 3 : 2));
    step(1, rz_builtin_make_just(rz_make_int(14)));
    check_signal(dependent, 14, true);
    check_wait(dependent, 2);
    assert(rz_heap_size == 1 && rz_heap_stats.live_edges == 1 && rz_heap_index_available);
    assert(rz_heap_stats.stable_tail_checks == 2 && rz_heap_stats.stable_tail_skips == (keep_wait ? 2 : 1));
    step(1, rz_builtin_make_just(rz_make_int(15)));
    check_signal(dependent, 14, false);
    step(2, rz_make_int(16));
    check_signal(dependent, 16, true);
    assert(source_frees == 1 && rz_heap_stats.fallbacks == 0 && rz_heap_stats.scan_visits == 0);
    rz_refcount_dec_box(dependent);
    reset();
}

static void test_fallback(rz_channel_t old, rz_channel_t next, unsigned fail_at)
{
    rz_box_t changed = on_switch(old, next);
    rz_box_t peer = rz_builtin_make_channel_signal(old, rz_make_int(-1));
    fail_index_alloc = fail_at;
    step(old, rz_make_int(21));
    assert(fail_index_alloc == 0 && !rz_heap_index_available);
    assert(rz_heap_stats.stable_tail_checks == 1 && rz_heap_stats.stable_tail_skips == 0);
    assert(rz_heap_stats.fallbacks == 1 && rz_heap_stats.live_edges == 0);
    assert(signal(changed)->subscriptions == NULL && signal(peer)->subscriptions == NULL);
    check_signal(changed, 21, true);
    check_signal(peer, 21, true);
    step(next, rz_make_int(22));
    check_signal(changed, 22, true);
    check_signal(peer, 21, false);
    step(old, rz_make_int(23));
    check_signal(changed, 22, false);
    check_signal(peer, 23, true);
    assert(rz_heap_stats.fallbacks == 3 && rz_heap_stats.scan_visits > 0);
    rz_refcount_dec_box(peer);
    rz_refcount_dec_box(changed);
    reset();
}

int main(void)
{
    rz_init_rizzo();
    test_waits();
    test_masks(RZ_DEP_TAIL, RZ_DEP_WATCH);
    test_masks(RZ_DEP_WATCH, RZ_DEP_TAIL);
    test_sync();
    test_retirement(false);
    test_retirement(true);
    test_fallback(1, 2, 1);
    test_fallback(2, 1, 1);
#if RZ_HEAP_CHANNEL_HEADS
    // Descending key inserts before unlinking. The edge allocation succeeds
    // but the absent channel head allocation fails.
    test_fallback(2, 1, 2);
#endif
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    puts("Stable tail wait, mask, sync, source retirement, and allocation fallback checks passed.");
    return 0;
}

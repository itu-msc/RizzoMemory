#include <assert.h>
#include "allocation.h"

static unsigned index_allocations_until_failure;
static unsigned injected_failures;

static void *probe_alloc(size_t size, const char *file)
{
    /* Fail index allocations without affecting a Rizzo value allocation. */
    if (strstr(file, "heap_index.h") && index_allocations_until_failure != 0
        && --index_allocations_until_failure == 0) {
        injected_failures++;
        return NULL;
    }
    return malloc(size);
}

#undef rz_malloc
#define rz_malloc(size) probe_alloc(size, __FILE__)
#define RZ_HEAP_STATS 1
#include "rizzo.h"

static rz_box_t next_tail;
static rz_channel_t reuse_channel;
static rz_signal_t *reused_source;
static uintptr_t retired_address;

static rz_signal_t *signal(rz_box_t box)
{
    assert(box.kind == RZ_BOX_PTR && rz_object_get_type(box.as.obj) == RZ_SIGNAL);
    return (rz_signal_t *)box.as.obj;
}

static rz_box_t make_signal(rz_box_t head, rz_box_t tail)
{
    return rz_make_ptr_sig(rz_signal_ctor(head, tail));
}

static rz_box_t make_tail(rz_box_t source)
{
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, source));
}

static rz_box_t select_laters(rz_box_t left, rz_box_t right)
{
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_SYNC, 2, left, right));
}

static rz_box_t apply_later(rz_fun *fn, rz_box_t arg)
{
    rz_box_t delayed = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, rz_lift_c_fun(fn, 2, NULL, 0)));
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delayed, arg));
}

static rz_box_t replace_tail(size_t argc, rz_box_t *args)
{
    assert(argc == 2);
    rz_refcount_dec_box(args[1]);
    rz_box_t tail = next_tail;
    next_tail = RZ_NEVER;
    return make_signal(rz_make_int(42), tail);
}

static rz_box_t replace_source(size_t argc, rz_box_t *args)
{
    assert(argc == 2);
    rz_object_t *old_source = rz_unbox_ptr(args[1]);
    retired_address = (uintptr_t)old_source;
    rz_object_t *detached = rz_reset_object(old_source);
    assert(detached == old_source);
    rz_box_t temporary = rz_builtin_make_channel_signal(reuse_channel, RZ_UNIT);
    rz_box_t replacement_tail = signal(temporary)->tail;
    rz_refcount_inc_box(replacement_tail);
    rz_refcount_dec_box(temporary);
    rz_object_t *new_source = rz_reuse_signal(detached, rz_make_int(99), replacement_tail);
    reused_source = (rz_signal_t *)new_source;
    assert((uintptr_t)new_source == retired_address);
    return make_signal(rz_make_int(42), apply_later(replace_tail, make_tail(rz_make_ptr_sig(new_source))));
}

static void check_empty(void)
{
    assert(rz_heap_size == 0);
    assert(rz_heap_stats.live_edges == 0);
    rz_heap_init();
}

static void test_retire_reuse(void)
{
    rz_channel_t old = 1;
    reuse_channel = 2;
    next_tail = RZ_NEVER;
    rz_box_t source = rz_builtin_make_channel_signal(old, rz_make_int(0));
    rz_box_t owner = make_signal(RZ_UNIT, apply_later(replace_source, make_tail(source)));
    rz_heap_update(old, rz_make_int(7));
    assert(rz_signal_updated(signal(owner)));
    assert(rz_unbox_int(reused_source->head) == 99);
    assert(!rz_signal_updated(reused_source));
#if RZ_HEAP_SCHEDULER == 3
    assert(rz_heap_index_available);
    assert(rz_heap_stats.delta_refresh_trigger_adds == 1);
    assert(rz_heap_stats.delta_refresh_trigger_removes == 1);
#endif
    rz_heap_update(reuse_channel, rz_make_int(21));
    assert(rz_signal_updated(signal(owner)));
    rz_refcount_dec_box(owner);
    check_empty();
}

static void test_queue_failure(void)
{
#if RZ_HEAP_SCHEDULER != 0
    rz_box_t source = rz_builtin_make_channel_signal(1, RZ_UNIT);
    unsigned before = injected_failures;
    index_allocations_until_failure = 1;
    rz_heap_epoch = UINT32_MAX;
    rz_heap_update(1, rz_make_int(91));
    assert(injected_failures == before + 1);
    assert(rz_heap_stats.fallbacks == 1);
    assert(rz_heap_index_available);
    assert(rz_heap_epoch == 1 && rz_signal_updated(signal(source)));
    assert(rz_unbox_int(signal(source)->head) == 91);
    rz_heap_update(1, rz_make_int(92));
    assert(rz_signal_updated(signal(source)));
    assert(rz_unbox_int(signal(source)->head) == 92);
    rz_refcount_dec_box(source);
    check_empty();
#endif
}

static void test_descriptor_failure(bool spill, unsigned fail_at)
{
#if RZ_HEAP_SCHEDULER == 3
    const rz_channel_t first = INT64_C(-4611686018427387904);
    const rz_channel_t other = INT64_C(4611686018427387904);
    rz_box_t warmer = rz_builtin_make_channel_signal(5, RZ_UNIT);
    rz_heap_update(5, rz_make_int(1));
    rz_box_t owner = make_signal(RZ_UNIT, apply_later(replace_tail, rz_builtin_make_wait_later(first)));
    rz_box_t successor = rz_builtin_make_channel_signal(first, RZ_UNIT);
    rz_box_t clock = rz_builtin_make_wait_later(other);
    unsigned branches = spill ? 16 : 1;
    for (unsigned i = 0; i < branches; i++)
        clock = select_laters(clock, rz_builtin_make_wait_later(other + i + 1));
    next_tail = apply_later(replace_tail, clock);
    unsigned before = injected_failures;
    index_allocations_until_failure = fail_at;
    rz_heap_update(first, rz_make_int(8));
    assert(injected_failures == before + 1);
    assert(!rz_heap_index_available && rz_heap_stats.live_edges == 0);
    assert(rz_heap_stats.delta_scratch_bytes == 0);
    assert(rz_heap_stats.delta_refresh_edge_links == (spill ? 0 : 1));
    assert(rz_signal_updated(signal(owner)) && rz_signal_updated(signal(successor)));
    assert(rz_unbox_int(signal(owner)->head) == 42 && rz_unbox_int(signal(successor)->head) == 8);
    rz_heap_update(other, rz_make_int(1));
    assert(rz_signal_updated(signal(owner)) && !rz_signal_updated(signal(successor)));
    rz_refcount_dec_box(successor);
    rz_refcount_dec_box(owner);
    rz_refcount_dec_box(warmer);
    check_empty();
#else
    (void)spill;
    (void)fail_at;
#endif
}

static void test_descriptor_spill(void)
{
#if RZ_HEAP_SCHEDULER == 3
    rz_box_t owner = make_signal(RZ_UNIT, apply_later(replace_tail, rz_builtin_make_wait_later(1)));
    rz_box_t clock = rz_builtin_make_wait_later(2);
    for (rz_channel_t channel = 3; channel <= 18; channel++)
        clock = select_laters(clock, rz_builtin_make_wait_later(channel));
    next_tail = apply_later(replace_tail, clock);
    rz_heap_update(1, RZ_UNIT);

    assert(rz_heap_index_available && rz_heap_stats.live_edges == 17);
    assert(rz_heap_stats.delta_refresh_edge_links == 17 && rz_heap_stats.delta_refresh_edge_unlinks == 1);
    assert(rz_heap_stats.delta_spills == 1);
    assert(rz_heap_stats.delta_scratch_peak_bytes == (16 + 32) * sizeof(rz_heap_trigger_t));
    assert(rz_heap_stats.delta_scratch_bytes == 0);
    rz_refcount_dec_box(owner);
    check_empty();
#endif
}

int main(void)
{
    rz_heap_init();
    test_retire_reuse();
    test_queue_failure();
    test_descriptor_failure(false, 2);
    test_descriptor_failure(true, 1);
    test_descriptor_spill();
    puts("Retirement/reuse, epoch/queue fallback, and descriptor spill checks passed.");
    return 0;
}

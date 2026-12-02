#include <assert.h>
#include <stdbool.h>
#include "allocation.h"

static bool fail_index_alloc;
static bool wait_for_budget_notify;
static bool index_failure_ready(void);
static void *test_alloc(size_t bytes, const char *file)
{
    if (fail_index_alloc && strstr(file, "heap_index.h") && index_failure_ready()) {
        fail_index_alloc = false;
        return NULL;
    }
    return malloc(bytes);
}
#undef rz_malloc
#define rz_malloc(bytes) test_alloc(bytes, __FILE__)


#define main destination_generated_main
#include "destination-test-generated.c"
#undef main
#include "../../src/test/scheduler-config.h"

static uint64_t notify_before_failure;
static bool index_failure_ready(void)
{
    return !wait_for_budget_notify || rz_heap_stats.budget_notify_scans > notify_before_failure;
}

static rz_signal_t *signal(rz_box_t box)
{
    assert(box.kind == RZ_BOX_PTR && rz_unbox_ptr(box) != NULL);
    assert(rz_object_get_type(rz_unbox_ptr(box)) == RZ_SIGNAL);
    return (rz_signal_t *)rz_unbox_ptr(box);
}

static void check_int(rz_signal_t *sig, int64_t expected, bool updated)
{
    assert(sig->head.kind == RZ_BOX_INT && rz_unbox_int(sig->head) == expected);
    assert(rz_signal_updated(sig) == updated);
}

static void check_heap(size_t count)
{
    assert(rz_heap_size == count);
    size_t walked = 0;
    for (rz_signal_t *s = rz_heap_head.next; s != &rz_heap_tail; s = s->next) {
        assert(s->next->prev == s && s->prev->next == s);
        assert(++walked <= count);
#if RZ_HEAP_SCHEDULER == 4
        assert(s->block != NULL && s->block_slot > 0);
        assert(s->block->signals[s->block_slot - 1] == s && s->queue_pos == 0);
#endif
    }
    assert(walked == count);
#if RZ_HEAP_SCHEDULER != 0
    assert(rz_heap_index_available);
#endif
    if (count == 0) {
        assert(rz_heap_tail.prev == &rz_heap_head);
        assert(rz_heap_stats.live_edges == 0);
    }
#if RZ_HEAP_DESTINATION
    assert(rz_pending_destination == NULL && rz_pending_destination_fn == NULL);
#endif
}

/* Counts distinguish the optimized path from a correct but unused destination. */
static void step(rz_channel_t channel, rz_box_t value, uint64_t attempts, uint64_t hits)
{
    uint64_t previous_attempts = rz_heap_stats.destination_attempts;
    uint64_t previous_hits = rz_heap_stats.destination_hits;
    rz_step(channel, value);
#if !RZ_HEAP_DESTINATION
    attempts = hits = 0;
#endif
    assert(rz_heap_stats.destination_attempts - previous_attempts == attempts);
    if (rz_heap_stats.destination_hits - previous_hits != hits)
        fprintf(stderr, "destination hits: got %" PRIu64 ", expected %" PRIu64 "\n",
                rz_heap_stats.destination_hits - previous_hits, hits);
    assert(rz_heap_stats.destination_hits - previous_hits == hits);
}

static void test_nested(rz_fun *create)
{
    rz_channel_t trigger = rz_channel_alloc(), inner = rz_channel_alloc();
    rz_box_t root = rz_call(create, 2, (rz_box_t[]){rz_make_channel(trigger), rz_make_channel(inner)});
    rz_signal_t *outer = signal(root);
    check_int(signal(outer->head), 0, false);
    check_heap(2);

    /* The previous inner signal dies, but the newly constructed one must survive. */
    step(trigger, rz_make_int(21), 1, 1);
    assert(rz_signal_updated(outer));
    rz_signal_t *nested = signal(outer->head);
    assert(nested != outer && nested->_base.refcount == 1);
    check_int(nested, 21, false);
    check_heap(2);

    step(inner, rz_make_int(22), 1, 1);
    assert(!rz_signal_updated(outer) && signal(outer->head) == nested);
    check_int(nested, 22, true);
    check_heap(2);

    rz_refcount_dec_box(root);
    check_heap(0);
}

static void test_reset(bool shared)
{
    rz_channel_t trigger = rz_channel_alloc(), output = rz_channel_alloc();
    rz_box_t root = rz_call(shared ? rizz_destination_shared : rizz_destination_unique, 2,
                            (rz_box_t[]){rz_make_channel(trigger), rz_make_channel(output)});
    rz_signal_t *sig = signal(root);
    check_int(sig, 0, false);
    if (shared) {
        /* Keep an external owner so the generated reset returns NULL. */
        rz_box_t fields = rz_call(rizz_destination_fields, 1, (rz_box_t[]){rz_make_int(3)});
        rz_refcount_inc_box(fields);
        step(trigger, fields, 1, 1);
        assert(rz_unbox_ptr(fields)->header.refcount == 1);
        assert(rz_unbox_int(rz_object_get_field(rz_unbox_ptr(fields), 0)) == 3);
        rz_refcount_dec_box(fields);
    } else {
        /* The inner LaterApp allocates uniquely owned fields. Non-null reset must
           use the ordinary constructor path, not fill the destination. */
        // Disabled compiler reuse constructs a fresh terminal signal instead.
#if defined(TEST_REUSE_DISABLED) && TEST_REUSE_DISABLED
        step(trigger, rz_make_int(3), 1, 1);
#else
        step(trigger, rz_make_int(3), 1, 0);
#endif
    }
    check_int(sig, 25, true);
    check_heap(1);
    step(output, rz_make_int(102), 1, 1);
    check_int(sig, 102, true);
    rz_refcount_dec_box(root);
    check_heap(0);
}

static void check_strings(rz_box_t list, const char *first, const char *second, int refcount)
{
    const char *expected[] = {first, second};
    for (int i = 0; i < 2; i++) {
        assert(list.kind == RZ_BOX_PTR && rz_unbox_ptr(list) != NULL);
        rz_object_t *node = rz_unbox_ptr(list);
        assert(rz_object_get_type(node) == RZ_OBJECT && rz_object_tag(node) == RZ_TAG_LIST_CONS);
        assert(node->header.refcount == (i == 0 ? refcount : 1));
        rz_box_t text = rz_object_get_field(node, 0);
        assert(text.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(text)) == RZ_STRING);
        assert(rz_unbox_ptr(text)->header.refcount == 1);
        assert(strcmp(rz_string_data(text), expected[i]) == 0);
        list = rz_object_get_field(node, 1);
    }
    assert(list.kind == RZ_BOX_PTR && rz_object_tag(rz_unbox_ptr(list)) == RZ_TAG_LIST_NIL);
}

static void test_boxed(void)
{
    rz_channel_t trigger = rz_channel_alloc();
    rz_box_t root = rz_call(rizz_destination_boxed, 1, (rz_box_t[]){rz_make_channel(trigger)});
    rz_signal_t *sig = signal(root);
    rz_box_t previous = sig->head;
    rz_refcount_inc_box(previous);
    check_strings(previous, "0", "1", 2);
    step(trigger, rz_make_int(19), 1, 1);
    assert(rz_signal_updated(sig));
    check_strings(previous, "0", "1", 1);
    check_strings(sig->head, "19", "20", 1);

    /* Compare signals structurally, rather than pointer identity. */
    rz_box_t expected = rz_call(rizz_destination_boxed_value, 1, (rz_box_t[]){rz_make_int(19)});
    assert(signal(expected) != sig);
    assert(rz_object_tag(rz_unbox_ptr(rz_eq(root, expected))) == RZ_TAG_BOOL_TRUE);
    rz_refcount_dec_box(expected);
    check_heap(1);
    step(trigger, rz_make_int(20), 0, 0);
    assert(!rz_signal_updated(sig));
    check_strings(sig->head, "19", "20", 1);

    rz_refcount_dec_box(root);
    check_strings(previous, "0", "1", 1);
    rz_refcount_dec_box(previous);
    check_heap(0);
}

static void test_switch(void)
{
    rz_channel_t trigger = rz_channel_alloc(), old_channel = rz_channel_alloc(), new_channel = rz_channel_alloc();
    rz_box_t root = rz_call(rizz_destination_switch, 3, (rz_box_t[]){
        rz_make_channel(trigger), rz_make_channel(old_channel), rz_make_channel(new_channel)
    });
    rz_signal_t *replacement = signal(rz_object_get_field(rz_unbox_ptr(root), 0));
    rz_signal_t *switched = signal(rz_object_get_field(rz_unbox_ptr(root), 1));
    check_int(replacement, 2, false);
    check_int(switched, 1, false);
    step(trigger, rz_make_int(0), 1, 0);
    check_int(replacement, 2, false);
    check_int(switched, 2, true);
    assert(replacement != switched && replacement->_base.refcount == 1);
    check_heap(2);

    step(old_channel, rz_make_int(9), 0, 0);
    check_int(replacement, 2, false);
    check_int(switched, 2, false);
    step(new_channel, rz_make_int(7), 2, 2);
    check_int(replacement, 7, true);
    check_int(switched, 7, true);
    rz_refcount_dec_box(root);
    check_heap(0);
}

static void test_recursive(rz_fun *create, int64_t depth, int64_t expected, uint64_t hits)
{
    rz_channel_t trigger = rz_channel_alloc();
    rz_box_t root = rz_call(create, 1, (rz_box_t[]){rz_make_channel(trigger)});
    rz_signal_t *sig = signal(root);
    check_int(sig, 0, false);
    step(trigger, rz_make_int(depth), 1, hits);
    check_int(sig, expected, true);
    check_heap(1);
    step(trigger, rz_make_int(depth), 0, 0);
    check_int(sig, expected, false);
    rz_refcount_dec_box(root);
    check_heap(0);
}

static void test_retire(void)
{
    rz_channel_t trigger = rz_channel_alloc();
    rz_box_t root = rz_call(rizz_destination_retire, 1, (rz_box_t[]){rz_make_channel(trigger)});
    rz_signal_t *sig = signal(root);
    check_int(sig, 0, false);
    check_heap(2);

    /* The owned wrapper for destination_finish releases the last reference
       to the source after filling the destination, before publication. */
    step(trigger, rz_make_int(73), 2, 2);
    check_int(sig, 73, true);
    check_heap(1);
    assert(rz_heap_stats.live_edges == 0);
    step(trigger, rz_make_int(74), 0, 0);
    check_int(sig, 73, false);
    rz_refcount_dec_box(root);
    check_heap(0);
}

static void test_effect_switch(void)
{
    rz_channel_t trigger = rz_channel_alloc(), old_channel = rz_channel_alloc(), new_channel = rz_channel_alloc();
    rz_random_state = UINT64_C(123456789);
    rz_box_t root = rz_call(rizz_destination_effect_switch, 3, (rz_box_t[]){
        rz_make_channel(trigger), rz_make_channel(old_channel), rz_make_channel(new_channel)
    });
    rz_signal_t *replacement = signal(rz_object_get_field(rz_unbox_ptr(root), 0));
    rz_signal_t *switched = signal(rz_object_get_field(rz_unbox_ptr(root), 1));
    check_int(replacement, 589008, false);
    check_int(switched, 1, false);
    check_heap(4);

    step(trigger, rz_make_int(0), 1, 0);
    check_int(replacement, 589008, false);
    check_int(switched, 589008, true);
    check_heap(3);

    step(old_channel, rz_make_int(9), 0, 0);
    check_int(replacement, 589008, false);
    check_int(switched, 589008, false);

    /* The copies advance independently, in heap order. A fixed seed makes
       swapped, missing and duplicated effects visible in heads and stdout. */
    step(new_channel, rz_make_int(7), 3, 3);
    check_int(replacement, 977905, true);
    check_int(switched, 316867, true);
    step(new_channel, rz_make_int(8), 3, 3);
    check_int(replacement, 306759, true);
    check_int(switched, 125761, true);
    assert(rz_random_state == UINT64_C(15661909923144125760));
    check_heap(3);

    rz_refcount_dec_box(root);
    check_heap(0);
}

static void test_staged_rewire_failure(void)
{
#if RZ_HEAP_SCHEDULER >= 3
    rz_channel_t next = rz_channel_alloc(), old = rz_channel_alloc();
    rz_box_t changed = rz_call(rizz_destination_rewire, 2,
        (rz_box_t[]){rz_make_channel(old), rz_make_channel(next)});
    rz_box_t peer = rz_call(rizz_destination_rewire, 2,
        (rz_box_t[]){rz_make_channel(old), rz_make_channel(old)});
    fail_index_alloc = true;
    /* Descending-key replacement allocates before unlinking. The new staged
       payload remains owned by the current signal even if indexing fails. */
    step(old, rz_make_int(21), 2, 2);
    assert(!fail_index_alloc && !rz_heap_index_available && rz_heap_stats.live_edges == 0);
    check_int(signal(changed), 21, true);
    check_int(signal(peer), 21, true);
    step(next, rz_make_int(22), 1, 1);
    check_int(signal(changed), 22, true);
    check_int(signal(peer), 21, false);
    rz_refcount_dec_box(changed);
    rz_refcount_dec_box(peer);
    assert(rz_heap_size == 0 && rz_heap_stats.live_edges == 0);
    rz_heap_init();
#endif
}

static void test_failure_after_adaptive_notify(void)
{
#if RZ_HEAP_SCAN_BUDGET > 0 && RZ_HEAP_SCAN_BUDGET <= 80
    enum { FOLLOWERS = 160 };
    rz_channel_t next = rz_channel_alloc(), old = rz_channel_alloc();
    rz_box_t source = rz_builtin_make_channel_signal(old, rz_make_int(0));
    rz_box_t followers[FOLLOWERS];
    for (int i = 0; i < FOLLOWERS; ++i) {
        rz_refcount_inc_box(source);
        followers[i] = rz_make_ptr_sig(rz_signal_ctor(rz_make_int(-1),
            rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, source))));
    }
    rz_box_t changed = rz_call(rizz_destination_rewire, 2,
        (rz_box_t[]){rz_make_channel(old), rz_make_channel(next)});
    /* A restart at the heap head would incorrectly tick this prefix owner. */
    rz_heap_cursor = signal(source);
    rz_refcount_inc_box(source);
    rz_box_t prefix = rz_make_ptr_sig(rz_signal_ctor(rz_make_int(-2),
        rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, source))));
    rz_heap_cursor = &rz_heap_tail;
    check_heap(FOLLOWERS + 3);

    notify_before_failure = rz_heap_stats.budget_notify_scans;
    uint64_t before_fallbacks = rz_heap_stats.fallbacks;
    wait_for_budget_notify = fail_index_alloc = true;
    rz_step(old, rz_make_int(21));
    wait_for_budget_notify = false;
    assert(!fail_index_alloc && !rz_heap_index_available);
    assert(rz_heap_stats.budget_notify_scans == notify_before_failure + 1);
    assert(rz_heap_stats.fallbacks == before_fallbacks + 1);
    assert(rz_heap_stats.live_edges == 0 && rz_heap_size == FOLLOWERS + 3);
    check_int(signal(prefix), -2, false);
    check_int(signal(source), 21, true);
    check_int(signal(changed), 21, true);
    for (int i = 0; i < FOLLOWERS; ++i)
        check_int(signal(followers[i]), 21, true);

    rz_step(next, rz_make_int(22));
    check_int(signal(prefix), -2, false);
    check_int(signal(source), 21, false);
    check_int(signal(changed), 22, true);
    for (int i = 0; i < FOLLOWERS; ++i) {
        check_int(signal(followers[i]), 21, false);
        rz_refcount_dec_box(followers[i]);
    }
    rz_refcount_dec_box(prefix);
    rz_refcount_dec_box(source);
    rz_refcount_dec_box(changed);
    assert(rz_heap_size == 0 && rz_heap_stats.live_edges == 0);
    rz_heap_init();
#endif
}

int main(int argc, char **argv)
{
    if (print_scheduler_configuration(argc, argv)) return EXIT_SUCCESS;
    int status = destination_generated_main();
    if (status != 0)
        return status;
    test_nested(rizz_destination_nested);
    test_nested(rizz_destination_nested_arg);
    test_reset(false);
    test_reset(true);
    test_boxed();
    test_switch();
    test_recursive(rizz_destination_recursive, 16, 17, 0);
    test_recursive(rizz_destination_recursive_nonterminal, 16, 33, 0);
    test_recursive(rizz_destination_recursive_dynamic, 16, 19, 1);
    test_retire();
    test_effect_switch();
    test_staged_rewire_failure();
    test_failure_after_adaptive_notify();
    rz_heap_init();
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    return 0;
}

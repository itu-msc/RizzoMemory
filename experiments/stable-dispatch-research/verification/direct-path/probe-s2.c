#include <assert.h>
#include <stdint.h>
#include <stdbool.h>
#include <stdlib.h>
#include "allocation.h"

/* Track lifetimes without retaining the candidate graph. The free hook clears
   pointers before their lifetime ends, so address recycling cannot fake a hit. */
static void *watched[4];
static unsigned replacement_hits;
static void observe_free(void *p) {
    for (unsigned i = 0; i < 4; ++i)
        if (watched[i] == p) watched[i] = NULL;
    free(p);
}
#undef rz_free
#define rz_free observe_free
#define RZ_HEAP_TAIL_REPLACEMENT_HIT() (++replacement_hits)
#define main generated_main
#include "model.c"
#undef main

#if TEST_SCALAR && RZ_HEAP_DESTINATION && RZ_HEAP_TAIL_REPLACEMENT
#define EXPECT_REPLACEMENT 1
#ifndef RZ_TAIL_REPLACEMENT_METADATA
#error missing compiler certificate
#endif
#else
#define EXPECT_REPLACEMENT 0
#ifdef RZ_TAIL_REPLACEMENT_METADATA
#error unintended compiler certificate
#endif
#endif

#define I(n) rz_make_int(n)
#define CALL(fn, ...) rz_call(rizz_##fn, sizeof((rz_box_t[]){__VA_ARGS__})/sizeof(rz_box_t), (rz_box_t[]){__VA_ARGS__})

static rz_box_t retain(rz_box_t b) { rz_refcount_inc_box(b); return b; }
static rz_object_t *obj(rz_box_t b) {
    assert(b.kind == RZ_BOX_PTR && b.as.obj);
    return b.as.obj;
}
static rz_box_t field(rz_box_t b, unsigned i) {
    assert(i < obj(b)->header.num_fields);
    return rz_object_get_field(obj(b), i);
}
static rz_signal_t *sig(rz_box_t b) {
    assert(obj(b)->header.obj_type == RZ_SIGNAL);
    return (rz_signal_t *)obj(b);
}
static int64_t integer(rz_box_t b) { assert(b.kind == RZ_BOX_INT); return b.as.i64; }
static void rc(rz_box_t b, int n) { assert(obj(b)->header.refcount == n); }
static void check(rz_box_t b, int64_t value, bool updated) {
    assert(integer(sig(b)->head) == value && rz_signal_updated(sig(b)) == updated);
}
static bool eq(rz_box_t a, rz_box_t b) {
    rz_box_t result = rz_eq(a, b);
    bool yes = obj(result) == rz_bool_ctor(true);
    assert(yes || obj(result) == rz_bool_ctor(false));
    rz_refcount_dec_box(result);
    return yes;
}
static void heap(size_t n, size_t edges) {
    (void)edges;
    assert(rz_heap_size == n && rz_heap_cursor == &rz_heap_tail && !rz_heap_updating);
    rz_signal_t *prev = &rz_heap_head;
    size_t count = 0;
    for (rz_signal_t *p = prev->next; p != &rz_heap_tail; p = p->next) {
        assert(p && p->prev == prev && count < n);
#if RZ_HEAP_SCHEDULER == 4
        assert(p->block && p->block_slot && !p->queue_pos);
        assert(p->block->signals[p->block_slot-1] == p);
#endif
        prev = p;
        ++count;
    }
    assert(count == n && rz_heap_tail.prev == prev);
#if RZ_HEAP_SCHEDULER != 0
#if RZ_HEAP_SCHEDULER >= 3
    assert(!rz_heap_transitioning);
#endif
    assert(rz_heap_index_available);
    assert(rz_heap_stats.live_edges == edges && !rz_heap_stats.fallbacks);
#else
    assert(rz_heap_stats.live_edges == 0);
#endif
#if RZ_HEAP_DESTINATION
    assert(!rz_pending_destination && !rz_pending_destination_fn);
#endif
}
static void step(rz_channel_t c, int64_t v, unsigned expected_hits) {
    uint64_t direct_before = rz_heap_stats.retained_direct_publications;
    unsigned before = replacement_hits;
    rz_step(c, I(v));
    assert(replacement_hits - before == EXPECT_REPLACEMENT * expected_hits);
    assert(rz_heap_stats.retained_direct_publications - direct_before <= expected_hits);
}
static void source_edge(rz_box_t owner, rz_box_t source, bool with_wait, rz_channel_t c) {
#if RZ_HEAP_SCHEDULER != 0
    unsigned sources = 0, waits = 0;
    for (rz_heap_edge_t *e = sig(owner)->subscriptions; e; e = e->next_subscription) {
        assert(e->owner == sig(owner) && *e->target_link == e);
        if (e->trigger.mask) {
            assert(e->trigger.mask == RZ_DEP_TAIL && e->trigger.key.source == sig(source));
            bool found = false;
            for (rz_heap_edge_t *d = sig(source)->dependents; d; d = d->next_target)
                if (d == e) found = true;
            assert(found);
            ++sources;
        } else {
            assert(e->trigger.key.channel == c);
            ++waits;
        }
    }
    assert(sources == 1 && waits == (unsigned)with_wait);
#else
    (void)owner; (void)source; (void)with_wait; (void)c;
#endif
}
static void constructor(rz_box_t b, unsigned tag, unsigned fields) {
    assert(obj(b)->header.obj_type == RZ_OBJECT);
    assert(obj(b)->header.tag == tag && obj(b)->header.num_fields == fields);
}
static void graph(rz_box_t owner, rz_box_t source, int64_t cap, rz_box_t out[4]) {
    out[0] = sig(owner)->tail;
    constructor(out[0], RZ_TAG_LATER_APP, 2);
    out[1] = field(out[0], 0);
    constructor(out[1], RZ_TAG_DELAY, 1);
    out[2] = field(out[1], 0);
    assert(obj(out[2])->header.obj_type == RZ_PARTIAL_APP);
    assert(obj(out[2])->header.num_fields == 1 && rz_function_get_arity(rz_unbox_fun(out[2])) == 2);
    rz_box_t captured = ARGS_OF(rz_unbox_fun(out[2]))->args[0];
#if TEST_SCALAR
    assert(rz_unbox_fun(out[2])->fun == rizz_map_SCALAR_CONTINUATION_THUNK0);
    assert(integer(captured) == cap);
#else
    assert(obj(captured)->header.obj_type == RZ_PARTIAL_APP);
    assert(integer(ARGS_OF(rz_unbox_fun(captured))->args[0]) == cap);
#endif
    out[3] = field(out[0], 1);
    constructor(out[3], RZ_TAG_LATER_TAIL, 1);
    assert(sig(field(out[3], 0)) == sig(source));
}
static void watch(rz_box_t owner, rz_box_t source, int64_t cap) {
    rz_box_t g[4];
    graph(owner, source, cap, g);
    for (unsigned i = 0; i < 4; ++i) {
        rc(g[i], 1);
        watched[i] = obj(g[i]);
    }
}
static void verify_watched(rz_box_t owner, rz_box_t source, int64_t cap, bool eligible) {
    rz_box_t g[4];
    graph(owner, source, cap, g);
    for (unsigned i = 0; i < 4; ++i) {
        rc(g[i], 1);
        if (eligible && EXPECT_REPLACEMENT) {
            assert(watched[i] && watched[i] == obj(g[i]));
        } else {
            assert(!watched[i]);
        }
        watched[i] = NULL;
    }
}
static void report_graph(const char *phase, rz_box_t owner, rz_box_t source) {
    printf("%s source_rc=%d eq=%d%d%d heap=%zu ", phase, sig(source)->_base.refcount,
           eq(sig(owner)->head, sig(owner)->head), eq(owner, owner),
           eq(sig(owner)->tail, sig(owner)->tail), rz_heap_size);
    rz_print_box(owner);
    putchar('\n');
}

/* Each sharing guard is isolated: exactly one shell has RC2 at entry.
   Compare the held old shell to the new shell only while both are live. */
static void test_sharing(unsigned which) {
    rz_channel_t c = rz_channel_alloc(), idle = rz_channel_alloc();
    rz_box_t source = CALL(tr_input, I(c), I(-5));
    rz_box_t owner = CALL(tr_scalar, I(7), retain(source));
    rz_box_t held;
    {
        rz_box_t g[4];
        graph(owner, source, 7, g);
        for (unsigned j = 0; j < 4; ++j) rc(g[j], 1);
        held = retain(g[which]);
        for (unsigned j = 0; j < 4; ++j) rc(g[j], j == which ? 2 : 1);
    }
    rc(source, 2);
    report_graph("held-before", owner, source);
    step(c, 12, 0);
    check(source, 12, true); check(owner, 19, true);
    {
        rz_box_t g[4];
        graph(owner, source, 7, g);
        assert(obj(g[which]) != obj(held));
        for (unsigned j = 0; j < 4; ++j) rc(g[j], 1);
    }
    rc(held, 1);
    rc(source, (which == 0 || which == 3) ? 3 : 2);
    heap(2, 2); source_edge(owner, source, false, 0);
    report_graph("held-after", owner, source);
    printf("old shell %u ", which); rz_print_box(held); putchar('\n');
    rz_refcount_dec_box(held);
    rc(source, 2);
    watch(owner, source, 7);
    step(c, -9, 1);
    verify_watched(owner, source, 7, true);
    check(source, -9, true); check(owner, -2, true);
    report_graph("released", owner, source);
    watch(owner, source, 7);
    step(idle, 42, 0);
    /* No event eligible in any mode. */
    {
        rz_box_t g[4]; graph(owner, source, 7, g);
        for (unsigned j = 0; j < 4; ++j) {
            assert(watched[j] && watched[j] == obj(g[j]));
            watched[j] = NULL;
        }
    }
    check(source, -9, false); check(owner, -2, false);
    watch(owner, source, 7);
    step(c, -9, 1); // equal channel value still ticks
    verify_watched(owner, source, 7, true);
    check(owner, -2, true);
    rz_refcount_dec_box(owner);
    rc(source, 1);
    rz_refcount_dec_box(source);
    heap(0, 0);
}
static void test_bounds(void) {
    const int64_t caps[] = {0, INT64_MIN, INT64_MAX, 1, -1};
    const int64_t inputs[][3] = {
        {INT64_MIN, INT64_MAX, -1}, {0, 1, INT64_MAX},
        {0, -1, INT64_MIN}, {INT64_MIN, INT64_MAX-1, 0},
        {INT64_MAX, INT64_MIN+1, 0}
    };
    for (unsigned i = 0; i < 5; ++i) {
        rz_channel_t c = rz_channel_alloc();
        rz_box_t source = CALL(tr_input, I(c), I(inputs[i][0]));
        rz_box_t a = CALL(tr_scalar, I(caps[i]), retain(source));
        rz_box_t b = CALL(tr_scalar, I(caps[i]), retain(source));
        rc(source, 3); heap(3, 3);
        for (unsigned j = 0; j < 3; ++j) {
            if (j) {
                watch(a, source, caps[i]);
                step(c, inputs[i][j], 2);
                verify_watched(a, source, caps[i], true);
            }
            check(source, inputs[i][j], j != 0);
            assert(rz_signal_updated(sig(a)) == (j != 0) && rz_signal_updated(sig(b)) == (j != 0));
            assert(obj(a) != obj(b) && eq(sig(a)->head, sig(b)->head) && !eq(a, b));
            rc(source, 3); heap(3, 3);
            printf("boundary %u %u %" PRId64 " %" PRId64 " %" PRId64 "\n", i, j,
                   inputs[i][j], integer(sig(a)->head), integer(sig(b)->head));
        }
        rz_refcount_dec_box(a); rc(source, 2);
        rz_refcount_dec_box(source); // B now owns the only source reference.
        rc(source, 1); heap(2, 2);
        rz_refcount_dec_box(b);
        heap(0, 0);
    }
}
static void test_switch(void) {
    rz_channel_t ac = rz_channel_alloc(), bc = rz_channel_alloc(), sw = rz_channel_alloc();
    rz_box_t a = CALL(tr_input, I(ac), I(1)), b = CALL(tr_input, I(bc), I(10));
    rz_box_t selected = CALL(tr_selected, I(sw), retain(a), retain(b), I(0));
    rz_box_t d = CALL(tr_scalar, I(7), retain(selected));
    rz_box_t downstream = CALL(tr_scalar, I(100), retain(d));
    rz_signal_t *cell = sig(selected); // host keeps this signal alive throughout.
    rz_signal_t *dependent = sig(d);
    const rz_channel_t channels[] = {ac, bc, sw, ac, bc, sw, ac};
    const int64_t values[] = {2, 20, 1, 3, 30, 0, 4};
    const int64_t heads[] = {2, 2, 20, 20, 30, 3, 4};
    const bool updates[] = {true, false, true, false, true, true, true};
    bool active_b = false;
    check(selected, 1, false); check(d, 8, false); check(downstream, 108, false);
    for (unsigned i = 0; i < 7; ++i) {
        if (updates[i]) watch(d, selected, 7);
        step(channels[i], values[i], updates[i] ? 2 : 0);
        if (updates[i]) verify_watched(d, selected, 7, true);
        if (channels[i] == sw) active_b = values[i] != 0;
        assert(sig(selected) == cell && sig(d) == dependent);
        check(selected, heads[i], updates[i]);
        check(d, heads[i]+7, updates[i]);
        check(downstream, heads[i]+107, updates[i]);
        check(a, i == 0 || i == 1 || i == 2 ? 2 : i == 6 ? 4 : 3, channels[i] == ac);
        check(b, i == 0 ? 10 : i < 4 ? 20 : 30, channels[i] == bc);
        rc(a, active_b ? 2 : 3); rc(b, active_b ? 3 : 2);
        rc(selected, 2); rc(d, 2); rc(downstream, 1);
        source_edge(selected, active_b ? b : a, true, sw);
        source_edge(d, selected, false, 0); source_edge(downstream, d, false, 0);
        heap(5, 6);
        printf("switch %u active=%d updated=%d %" PRId64 " %" PRId64 " %" PRId64 "\n",
               i, active_b, updates[i], integer(sig(selected)->head), integer(sig(d)->head), integer(sig(downstream)->head));
    }
    rz_refcount_dec_box(a); rz_refcount_dec_box(b);
    rz_refcount_dec_box(selected); rz_refcount_dec_box(d);
    heap(5, 6);
    rz_refcount_dec_box(downstream); heap(0, 0);
    step(ac, 100, 0); step(bc, 100, 0); step(sw, 1, 0); heap(0, 0);
}
static void test_fallback(void) {
    rz_channel_t c = rz_channel_alloc();
    rz_box_t source = CALL(tr_input, I(c), I(2));
    rz_box_t callback = CALL(tr_callback, I(9));
    rz_box_t generic = CALL(tr_generic, retain(callback), retain(source));
    rz_box_t nested = CALL(tr_nested, I(c));
    rz_box_t ho = CALL(tr_ho, I(c));
    rz_random_state = 1;
    rz_box_t effect = CALL(tr_effect_map, retain(source));
    rc(source, 3); rc(callback, 2); heap(5, 5);
    check(ho, 0, false); check(nested, 0, false);
    printf("fallback initial %" PRId64 " %" PRId64 "\n", integer(sig(generic)->head), integer(sig(effect)->head));
    for (unsigned j = 0; j < 2; ++j) {
        step(c, 5+j, 0);
        check(generic, 14+j, true);
        check(nested, 6, j == 0); check(ho, 5, j == 0);
        rc(source, 3); rc(callback, 2); heap(5, 3);
        printf("fallback tick %u %" PRId64 " %" PRId64 " %" PRId64 " %" PRId64 "\n", j,
               integer(sig(generic)->head), integer(sig(nested)->head), integer(sig(ho)->head), integer(sig(effect)->head));
        assert(rz_signal_updated(sig(effect)));
    }
    rz_refcount_dec_box(generic); rz_refcount_dec_box(effect); rz_refcount_dec_box(nested); rz_refcount_dec_box(ho);
    rc(callback, 1); rc(source, 1); rz_refcount_dec_box(source);
    printf("escaped %" PRId64 "\n", integer(CALL(tr_apply, callback, I(123))));
    heap(0, 0);

    rz_channel_t shared_c = rz_channel_alloc();
    rz_box_t pair = CALL(tr_shared_effect, I(shared_c));
    rz_box_t a = field(pair, 0), b = field(pair, 1);
    assert(obj(sig(a)->tail) == obj(sig(b)->tail)); rc(sig(a)->tail, 2);
    assert(!eq(a, a) && !eq(a, b));
    rz_random_state = 1;
    step(shared_c, 42, 0);
    check(a, 269761, true); check(b, 853505, true);
    printf("shared draws %" PRId64 " %" PRId64 " state=%" PRIu64 "\n",
           integer(sig(a)->head), integer(sig(b)->head), rz_random_state);
    heap(2, 0);
    step(shared_c, 43, 0); check(a, 269761, false); check(b, 853505, false);
    rz_refcount_dec_box(pair); heap(0, 0);
}
int main(void) {
    rz_init_rizzo();
    for (unsigned i = 0; i < 4; ++i) test_sharing(i);
    test_bounds();
    test_switch();
    test_fallback();
    assert(replacement_hits == (EXPECT_REPLACEMENT ? 38 : 0));
    printf("direct=%" PRIu64 " refresh=%" PRIu64 " survivor=%" PRIu64 "\n",
           rz_heap_stats.retained_direct_publications, rz_heap_stats.retained_refresh_skips,
           rz_heap_stats.retained_survivor_skips);
    puts("retired heap=0 edges=0");
    printf("replacement hits=%u\n", replacement_hits);
    rz_heap_init();
    free(rz_global_output_signals); free(rz_global_port_output_signals);
    return 0;
}

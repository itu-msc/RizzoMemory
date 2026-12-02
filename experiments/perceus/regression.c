/* Native ownership oracles for functions emitted from regression.rizz. */
#define _POSIX_C_SOURCE 200809L
#include "rizzo.h"

static unsigned attempts, unique_drops, unique_resets, shared_fallbacks, signal_fallbacks;

static bool tracked_drop(rz_box_t owner, uint64_t mask, bool keep) {
    rz_object_t *obj = rz_unbox_ptr(owner);
    bool shared = obj->header.refcount > 1;
    bool signal = obj->header.obj_type == RZ_SIGNAL;
    ++attempts;
    bool transferred = rz_perceus_try_drop(owner, mask, keep);
    if (transferred) {
        if (keep) ++unique_resets;
        else ++unique_drops;
    } else {
        if (shared && !signal) ++shared_fallbacks;
        if (signal) ++signal_fallbacks;
    }
    return transferred;
}

/* Record helper outcomes, with the actual compiler-emitted C unmodified. */
#define rz_perceus_try_drop(owner, mask, keep) tracked_drop(owner, mask, keep)
#define main generated_main
#include "regression-generated.c"
#undef main
#undef rz_perceus_try_drop

#define CHECK(test) do { if (!(test)) { \
    fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #test); exit(1); \
} } while (0)

static rz_box_t string(const char *s) {
    rz_box_t box = rz_make_string_len(s, strlen(s));
    CHECK(box.kind == RZ_BOX_PTR);
    return box;
}

static void check_string(rz_box_t box, const char *s) {
    CHECK(rz_box_is_string(box));
    CHECK(!strcmp(rz_string_data(box), s));
}

static void check_refs(rz_box_t box, int refs) {
    CHECK(box.kind == RZ_BOX_PTR && box.as.obj != NULL);
    CHECK(box.as.obj->header.refcount == refs);
}

static rz_box_t ctor(int tag, int n, rz_box_t *fields) {
    return rz_make_ptr(rz_ctor(tag, n, fields));
}

static void shape(rz_box_t box, int tag, int n) {
    CHECK(box.kind == RZ_BOX_PTR && box.as.obj != NULL);
    CHECK(box.as.obj->header.obj_type == RZ_OBJECT);
    CHECK(box.as.obj->header.tag == tag);
    CHECK(box.as.obj->header.num_fields == n);
}

static rz_box_t field(rz_box_t box, int index) {
    CHECK(box.kind == RZ_BOX_PTR && box.as.obj != NULL);
    return rz_object_get_field(box.as.obj, index);
}

static void check_int(rz_box_t box, int64_t value) {
    CHECK(box.kind == RZ_BOX_INT && rz_unbox_int(box) == value);
}

static rz_box_t call1(rz_fun *fn, rz_box_t x) {
    return rz_call(fn, 1, (rz_box_t[]){x});
}

static rz_box_t call2(rz_fun *fn, rz_box_t x, rz_box_t y) {
    return rz_call(fn, 2, (rz_box_t[]){x, y});
}

static void check_heap(size_t size, uint64_t edges) {
    CHECK(rz_heap_size == size);
    CHECK(rz_heap_stats.live_edges == edges);
    size_t nodes = 0;
    rz_signal_t *previous = &rz_heap_head;
    for (rz_signal_t *node = previous->next; node != &rz_heap_tail; node = node->next) {
        CHECK(++nodes <= size);
        CHECK(node->prev == previous);
        previous = node;
    }
    CHECK(nodes == size && rz_heap_tail.prev == previous);
}

static rz_signal_t *signal_ptr(rz_box_t box) {
    CHECK(box.kind == RZ_BOX_PTR && box.as.obj->header.obj_type == RZ_SIGNAL);
#ifdef __RZ_DEBUG_INFO
    CHECK(box.as.obj->header.num_fields == 6);
#else
    CHECK(box.as.obj->header.num_fields == 5);
#endif
    return (rz_signal_t *)box.as.obj;
}

static void test_swap(bool shared, bool aliased) {
    rz_box_t a = string("north"), b = aliased ? a : string("south");
    if (aliased) rz_refcount_inc_box(a); /* one ownership per distinct slot */
    rz_box_t p = ctor(0, 2, (rz_box_t[]){a, b});
    if (shared) rz_refcount_inc_box(p);
    rz_box_t result = call1(rizz_reg_swap, p);
    shape(result, 0, 2);
    CHECK(field(result, 0).as.obj == b.as.obj);
    CHECK(field(result, 1).as.obj == a.as.obj);
    check_string(field(result, 0), aliased ? "north" : "south");
    check_string(field(result, 1), "north");
    check_refs(a, (aliased ? 2 : 1) * (shared ? 2 : 1));
    if (!aliased) check_refs(b, shared ? 2 : 1);
    if (shared) {
        CHECK(result.as.obj != p.as.obj);
        CHECK(field(p, 0).as.obj == a.as.obj && field(p, 1).as.obj == b.as.obj);
        check_refs(p, 1);
        rz_refcount_dec_box(p);
        check_refs(a, aliased ? 2 : 1);
    }
    rz_refcount_dec_box(result);
}

static void test_mixed(bool shared) {
    rz_box_t s = string("mixed");
    rz_box_t p = ctor(0, 2, (rz_box_t[]){rz_make_int(23), s});
    if (shared) rz_refcount_inc_box(p);
    rz_box_t out = call1(rizz_reg_mixed, p);
    shape(out, 0, 2); check_string(field(out, 0), "mixed");
    check_int(field(out, 1), 23);
    check_refs(s, shared ? 2 : 1);
    if (shared) {
        check_int(field(p, 0), 23); check_string(field(p, 1), "mixed");
        rz_refcount_dec_box(p);
    }
    rz_refcount_dec_box(out);
}

static rz_box_t list(void) {
    rz_box_t x = ctor(0, 0, NULL);
    const char *labels[] = {"one", "two", "three"};
    for (int i = 2; i >= 0; --i) x = ctor(1, 2, (rz_box_t[]){string(labels[i]), x});
    return x;
}

static void check_list(rz_box_t x, bool reverse) {
    const char *labels[] = {"one", "two", "three"};
    for (int i = 0; i < 3; ++i) {
        shape(x, 1, 2);
        check_string(field(x, 0), labels[reverse ? 2 - i : i]);
        x = field(x, 1);
    }
    shape(x, 0, 0);
}

static void test_list(bool shared) {
    rz_box_t p = list();
    if (shared) rz_refcount_inc_box(p);
    rz_box_t result = call1(rizz_reg_reverse, p);
    check_list(result, true);
    if (shared) {
        check_list(p, false);
        rz_refcount_dec_box(p);
        check_list(result, true);
    }
    rz_refcount_dec_box(result);
}

static void test_repeated(bool shared) {
    for (int repeat_projection = 0; repeat_projection <= 1; ++repeat_projection) {
        rz_box_t a = string("repeat");
        rz_box_t fields[] = {a, string("discard"), RZ_UNIT};
        int n = repeat_projection ? 2 : 3;
        if (n == 3) fields[2] = string("discard too");
        rz_box_t p = ctor(0, n, fields);
        if (shared) rz_refcount_inc_box(p);
        rz_box_t result = repeat_projection ? call1(rizz_reg_repeat_projection, p)
            : call2(rizz_reg_repeat_output, rz_make_ptr(rz_bool_ctor(true)), p);
        shape(result, 0, n);
        for (int i = 0; i < n; ++i) {
            CHECK(field(result, i).as.obj == a.as.obj);
            check_string(field(result, i), "repeat");
        }
        check_refs(a, n + shared);
        if (shared) {
            check_string(field(p, 1), "discard");
            if (n == 3) check_string(field(p, 2), "discard too");
            rz_refcount_dec_box(p);
            check_refs(a, n);
        }
        rz_refcount_dec_box(result);
    }
}

/* The indirect effectful callback is invoked in the compiled function, after
   its drop. Checking only after that function returns would miss delayed unlink. */
static size_t observed_size;
static uint64_t observed_edges;
static unsigned callbacks;
static rz_channel_t observed_channel;

static rz_box_t observe(size_t argc, rz_box_t *args) {
    CHECK(argc == 1);
    ++callbacks;
    check_string(args[0], "keep");
    check_refs(args[0], observed_size ? 2 : 1);
    check_heap(observed_size, observed_edges);
    /* A dropped signal must not be in the channel index or scan list. */
    uint64_t visits = rz_heap_stats.candidate_visits;
    rz_box_t event = string("event");
    rz_heap_update(observed_channel, event);
    rz_refcount_dec_box(event);
    if (!observed_size) CHECK(rz_heap_stats.candidate_visits == visits);
    check_heap(observed_size, observed_edges);
    return args[0]; /* callback owns the argument */
}

static rz_box_t callback(void) {
    return rz_lift_c_fun(observe, 1, NULL, 0);
}

static rz_box_t string_signal(rz_channel_t channel, const char *head) {
    rz_box_t s = string(head);
    /* init_signal borrows its initial value. */
    rz_box_t result = call2(rizz_init_signal, rz_make_channel(channel), s);
    rz_refcount_dec_box(s);
    return result;
}

static void test_partial(bool shared, bool signal_owner) {
    check_heap(0, 0);
    observed_channel = rz_channel_alloc();
    rz_box_t sig = string_signal(observed_channel, "keep");
    rz_box_t p = signal_owner ? sig : ctor(0, 2, (rz_box_t[]){string("keep"), sig});
    uint64_t edges = rz_heap_stats.live_edges;
#if RZ_HEAP_SCHEDULER == 4
    CHECK(edges > 0);
#endif
    check_heap(1, edges);
    if (shared) rz_refcount_inc_box(p);
    observed_size = shared;
    observed_edges = shared ? edges : 0;
    unsigned old_callbacks = callbacks;
    rz_box_t result = call2(signal_owner ? rizz_reg_from_signal : rizz_reg_partial,
        p, callback());
    CHECK(callbacks == old_callbacks + 1);
    check_string(result, "keep");
    if (shared) {
        check_string(signal_ptr(sig)->head, "event");
        CHECK(rz_signal_updated(signal_ptr(sig)));
        rz_refcount_dec_box(p);
        check_refs(result, 1);
    }
    rz_refcount_dec_box(result);
    check_heap(0, 0);
}

static void test_partial_reset(bool shared) {
    check_heap(0, 0);
    observed_channel = rz_channel_alloc();
    rz_channel_t new_channel = rz_channel_alloc();
    rz_box_t old_sig = string_signal(observed_channel, "keep");
    rz_box_t p = ctor(0, 2, (rz_box_t[]){string("keep"), old_sig});
    uint64_t edges = rz_heap_stats.live_edges;
    if (shared) rz_refcount_inc_box(p);
    observed_size = shared;
    observed_edges = shared ? edges : 0;
    unsigned old_callbacks = callbacks;
    rz_box_t out = rz_call(rizz_reg_partial_reset, 3,
        (rz_box_t[]){p, callback(), rz_make_channel(new_channel)});
    CHECK(callbacks == old_callbacks + 1);
    shape(out, 0, 2); check_string(field(out, 0), "keep");
    check_int(signal_ptr(field(out, 1))->head, 10);
    if (shared) {
        CHECK(rz_heap_size == 2);
        check_string(signal_ptr(old_sig)->head, "event");
        rz_refcount_dec_box(p);
    }
    CHECK(rz_heap_size == 1);
    rz_heap_update(new_channel, rz_make_int(47));
    check_int(signal_ptr(field(out, 1))->head, 47);
    rz_refcount_dec_box(out);
    check_heap(0, 0);
}

static void test_cross_layout(bool shared) {
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t input = ctor(0, 5, (rz_box_t[]){string("a"), string("b"), string("c"), string("d"), string("e")});
    if (shared) rz_refcount_inc_box(input);
    rz_box_t result = call2(rizz_reg_to_signal, input, rz_make_channel(ch));
    check_string(signal_ptr(result)->head, "abcde");
    if (shared) {
        check_string(field(input, 0), "a");
        check_string(field(input, 4), "e");
        rz_refcount_dec_box(input);
    }
    rz_box_t event = string("tick");
    rz_heap_update(ch, event);
    rz_refcount_dec_box(event);
    check_string(signal_ptr(result)->head, "tick");
    if (shared) rz_refcount_inc_box(result);
    rz_box_t record = call1(rizz_reg_from_signal_layout, result);
    shape(record, 0, 5);
    for (int i = 0; i < 5; ++i) check_string(field(record, i), "tick");
    check_refs(field(record, 0), 5 + shared);
    if (shared) {
        CHECK(rz_heap_size == 1);
        check_string(signal_ptr(result)->head, "tick");
        rz_refcount_dec_box(result);
    }
    check_heap(0, 0);
    rz_refcount_dec_box(record);
}

static void test_reactive(void) {
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t s = call1(rizz_reg_mapped, rz_make_channel(ch));
    check_int(signal_ptr(s)->head, 11);
    for (int i = 0; i < 6; ++i) {
        rz_heap_update(ch, rz_make_int(i));
        CHECK(rz_signal_updated(signal_ptr(s)));
        check_int(signal_ptr(s)->head, i + 1);
    }
    rz_refcount_dec_box(s);
    check_heap(0, 0);
}

static void test_values(void) {
    rz_box_t first = ctor(0, 2, (rz_box_t[]){string("same"), string("pair")});
    rz_box_t second = ctor(0, 2, (rz_box_t[]){string("same"), string("pair")});
    rz_box_t changed = ctor(0, 2, (rz_box_t[]){string("different"), string("pair")});
    CHECK(call2(rizz_reg_equal, first, second).as.obj == &RZ_BOOL_TRUE);
    CHECK(call1(rizz_reg_borrowed, first).as.obj == &RZ_BOOL_FALSE);
    CHECK(call2(rizz_reg_equal, first, changed).as.obj == &RZ_BOOL_FALSE);
    rz_refcount_dec_box(first); rz_refcount_dec_box(second); rz_refcount_dec_box(changed);

    rz_box_t out = call1(rizz_reg_int, rz_make_int(-17));
    shape(out, 1, 1); check_int(field(out, 0), -17); rz_refcount_dec_box(out);
    out = call1(rizz_reg_unit, RZ_UNIT);
    shape(out, 1, 1); check_int(field(out, 0), 0); rz_refcount_dec_box(out);
    rz_channel_t ch = rz_channel_alloc();
    out = call1(rizz_reg_channel, rz_make_channel(ch));
    shape(out, 0, 2); shape(field(out, 0), 1, 1); check_int(field(field(out, 0), 0), ch);
    check_int(field(field(out, 1), 0), ch); rz_refcount_dec_box(out);

    rz_box_t x = string("heap");
    for (int poly = 0; poly < 2; ++poly) {
        out = call1(poly ? rizz_reg_poly : rizz_reg_string, x);
        shape(out, 1, 1); CHECK(field(out, 0).as.obj == x.as.obj);
        check_refs(x, 2); rz_refcount_dec_box(out); check_refs(x, 1);
    }
    out = call1(rizz_reg_poly, rz_make_str_lit("literal"));
    check_string(field(out, 0), "literal"); rz_refcount_dec_box(out);
    out = call1(rizz_reg_poly, rz_make_int(8));
    check_int(field(out, 0), 8); rz_refcount_dec_box(out);
    rz_box_t boolean = rz_make_ptr(rz_bool_ctor(false));
    int original = boolean.as.obj->header.refcount;
    out = call1(rizz_reg_bool, boolean);
    CHECK(field(out, 0).as.obj == boolean.as.obj);
    rz_refcount_dec_box(out); check_refs(boolean, original);

    rz_box_t pap = call1(rizz_reg_pap, x);
    rz_refcount_inc_box(pap);
    out = rz_apply1(rz_unbox_ptr(pap), string("-first"));
    check_string(out, "heap-first"); rz_refcount_dec_box(out);
    out = rz_apply1(rz_unbox_ptr(pap), string("-second"));
    check_string(out, "heap-second"); rz_refcount_dec_box(out);
    for (int i = 0; i < 2; ++i) {
        out = call1(rizz_reg_from_global, RZ_UNIT);
        check_string(field(out, 0), "global-heap"); check_refs(rizz_reg_global, 2);
        rz_refcount_dec_box(out); check_refs(rizz_reg_global, 1);
    }
}

/* Runtime rejects unsupported objects without consuming anything. The C
   helper is also exercised directly at mask boundaries not expressible in
   compact, reliable source-level patterns. */
static void test_helper(void) {
    CHECK(!rz_perceus_try_drop(RZ_UNIT, 1, false));
    CHECK(!rz_perceus_try_drop(rz_make_ptr(NULL), 1, false));
    rz_box_t x = string("heap");
    CHECK(!rz_perceus_try_drop(x, 1, false)); check_refs(x, 1);
    rz_refcount_dec_box(x);
    x = call1(rizz_reg_pap, string("capture"));
    CHECK(!rz_perceus_try_drop(x, 1, true)); check_refs(x, 1);
    rz_refcount_dec_box(x);
    x = ctor(0, 1, (rz_box_t[]){string("keep")});
    CHECK(!rz_perceus_try_drop(x, 0, false));
    CHECK(!rz_perceus_try_drop(x, 2, false));
    rz_refcount_inc_box(x);
    CHECK(!rz_perceus_try_drop(x, 1, true)); check_refs(x, 2);
    rz_refcount_dec_box(x); check_refs(field(x, 0), 1);
    rz_refcount_dec_box(x);
    rz_box_t fields[65];
    for (int i = 0; i < 65; ++i) fields[i] = RZ_UNIT;
    fields[63] = string("last");
    x = ctor(0, 65, fields);
    CHECK(!rz_perceus_try_drop(x, UINT64_C(1) << 63, false));
    check_string(field(x, 63), "last");
    /* Own a separate reference for the next constructor. */
    rz_refcount_inc_box(fields[63]); rz_refcount_dec_box(x);
    x = ctor(0, 64, fields);
    CHECK(rz_perceus_try_drop(x, UINT64_C(1) << 63, false));
    check_refs(fields[63], 1); rz_refcount_dec_box(fields[63]);
}

int main(void) {
    CHECK(generated_main() == 0);
    for (int shared = 0; shared <= 1; ++shared) {
        test_swap(shared, false); test_swap(shared, true);
        test_list(shared); test_mixed(shared); test_repeated(shared);
        test_partial(shared, false); test_partial(shared, true);
        test_partial_reset(shared);
        test_cross_layout(shared);
    }
    test_reactive();
#if RZ_HEAP_DESTINATION
    CHECK(rz_heap_stats.destination_hits > 0);
#else
    CHECK(rz_heap_stats.destination_hits == 0);
#endif
    test_values(); test_helper();
    CHECK(callbacks == 6);
#if REG_DROP
    CHECK(unique_drops > 0);
#if REG_REUSE
    CHECK(unique_resets > 0);
#else
    CHECK(unique_resets == 0);
#endif
    CHECK(shared_fallbacks > 0);
    CHECK(signal_fallbacks > 0);
#else
    CHECK(attempts == 0);
#endif
    check_heap(0, 0);
    rz_refcount_dec_box(rizz_reg_global);
    rizz_reg_global = RZ_UNIT;
    free(rz_global_output_signals); rz_global_output_signals = NULL;
    free(rz_global_port_output_signals); rz_global_port_output_signals = NULL;
    printf("PASS: helper attempts=%u drops=%u resets=%u shared=%u signal=%u destination=%" PRIu64 "\n",
           attempts, unique_drops, unique_resets, shared_fallbacks, signal_fallbacks, rz_heap_stats.destination_hits);
    return 0;
}

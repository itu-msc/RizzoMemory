/* Non-timed ownership, value, effect-order and allocation-count probes. */
#define _POSIX_C_SOURCE 200809L
#include <assert.h>
#define main generated_main
#include "model.c"
#undef main

#define N 64
static unsigned effects, curried_effects;
static rz_box_t observed_f;
static int expected_f_count;
#if RZ_HEAP_DESTINATION
static rz_destination_t marker;
#endif

static void effect(unsigned index) {
    assert(index == effects++);
    assert(observed_f.as.obj->header.refcount == expected_f_count);
#if RZ_HEAP_DESTINATION
    assert(rz_pending_destination == &marker);
    assert(rz_pending_destination_fn == rizz_list_map);
    assert(!marker.filled);
#endif
}
static int rc(rz_box_t x) { return x.as.obj->header.refcount; }
static rz_box_t str(unsigned v) {
    char buf[32];
    int n = snprintf(buf, sizeof(buf), "%u", v);
    return rz_make_string_len(buf, (size_t)n);
}
static unsigned value(rz_box_t x) {
    assert(rz_box_is_string(x));
    return (unsigned)strtoul(rz_string_data(x), NULL, 10);
}
static rz_box_t cons(rz_box_t h, rz_box_t t) {
    return rz_make_ptr(rz_ctor(1, 2, (rz_box_t[]){h,t}));
}
static rz_box_t list(bool ints) {
    rz_box_t out = rz_make_ptr(rz_ctor(0, 0, NULL));
    for (unsigned i=N; i>0; --i)
        out = cons(ints ? rz_make_int(i-1) : str(i-1), out);
    return out;
}
static rz_box_t head(rz_box_t p) {
    assert(p.as.obj->header.tag == 1 && p.as.obj->header.num_fields == 2);
    return rz_object_get_field(p.as.obj, 0);
}
static rz_box_t tail(rz_box_t p) { return rz_object_get_field(p.as.obj, 1); }
static void check_list(rz_box_t p, bool ints, unsigned offset) {
    for (unsigned i=0; i<N; ++i, p=tail(p)) {
        rz_box_t h = head(p);
        assert(ints ? h.kind == RZ_BOX_INT && h.as.i64 == i + offset : value(h) == i);
    }
    assert(p.as.obj->header.tag == 0 && p.as.obj->header.num_fields == 0);
}
static rz_box_t map_id(size_t n, rz_box_t *a) {
    assert(n == 1);
    effect(value(a[0]));
    return a[0]; /* transfer the owned managed argument */
}
static rz_box_t map_captured(size_t n, rz_box_t *a) {
    assert(n == 2 && value(a[0]) == 999);
    effect(value(a[1]));
    rz_refcount_dec_box(a[0]);
    return a[1];
}
static rz_box_t return_first(size_t n, rz_box_t *a) {
    assert(n == 2);
    rz_refcount_dec_box(a[1]);
    return a[0];
}
static rz_box_t fold_replace(size_t n, rz_box_t *a) {
    assert(n == 2 && value(a[0]) == (effects == 0 ? 999 : effects - 1));
    effect(value(a[1]));
    rz_refcount_dec_box(a[0]);
    return a[1]; /* transfer head to the managed accumulator */
}
static rz_box_t fold_captured(size_t n, rz_box_t *a) {
    assert(n == 3 && value(a[0]) == 777);
    rz_refcount_dec_box(a[0]);
    return fold_replace(2, a+1);
}
static rz_box_t fold_curried(size_t n, rz_box_t *a) {
    assert(n == 1 && value(a[0]) == (effects == 0 ? 999 : effects - 1));
    /* The first application executes user code. It must not be skipped. */
    assert(rc(observed_f) == expected_f_count);
    assert(curried_effects++ == effects);
    return rz_lift_c_fun(fold_replace, 2, a, 1);
}
static rz_box_t fold_unsaturated(size_t n, rz_box_t *a) {
    assert(n == 3);
    rz_box_t result = a[2];
    rz_refcount_dec_box(a[0]);
    rz_refcount_dec_box(a[1]);
    return result;
}
static rz_box_t initial_fn(size_t n, rz_box_t *a) {
    assert(n == 1);
    return a[0];
}
struct counters {
    uint64_t allocs, bytes, frees, paps, pap_bytes, pap_inc, pap_dec;
};
static struct counters snapshot(void) {
    return (struct counters){cb_allocs,cb_bytes,cb_frees,cb_paps,cb_pap_bytes,cb_pap_inc,cb_pap_dec};
}
static void report(const char *name, bool shared, struct counters before) {
    struct counters after = snapshot();
    printf("{\"case\":\"%s\",\"shared\":%s,\"allocs\":%" PRIu64
           ",\"bytes\":%" PRIu64 ",\"frees\":%" PRIu64 ",\"paps\":%" PRIu64
           ",\"pap_bytes\":%" PRIu64 ",\"pap_inc\":%" PRIu64 ",\"pap_dec\":%" PRIu64
           ",\"effects\":%u}\n", name, shared ? "true" : "false",
           after.allocs-before.allocs, after.bytes-before.bytes, after.frees-before.frees,
           after.paps-before.paps, after.pap_bytes-before.pap_bytes,
           after.pap_inc-before.pap_inc, after.pap_dec-before.pap_dec, effects);
}
static void probe(const char *name, bool shared, bool is_fold, unsigned variant) {
    struct counters start = snapshot();
    rz_box_t xs = list(false), f, capture = RZ_UNIT, acc = RZ_UNIT;
    rz_box_t first = head(xs);
    rz_refcount_inc_box(first);
    if (is_fold) {
        if (variant == 0) f = rz_lift_c_fun(fold_replace, 2, NULL, 0);
        else if (variant == 1) {
            capture = str(777); rz_refcount_inc_box(capture);
            f = rz_lift_c_fun(fold_captured, 3, &capture, 1);
        } else if (variant == 2) f = rz_lift_c_fun(fold_curried, 1, NULL, 0);
        else f = rz_lift_c_fun(fold_unsaturated, 3, NULL, 0);
        acc = variant == 3 ? rz_lift_c_fun(initial_fn, 1, NULL, 0) : str(999);
    } else {
        if (variant == 0) f = rz_lift_c_fun(map_id, 1, NULL, 0);
        else if (variant == 1) {
            capture = str(999); rz_refcount_inc_box(capture);
            f = rz_lift_c_fun(map_captured, 2, &capture, 1);
        } else f = rz_lift_c_fun(return_first, 2, NULL, 0);
    }
    if (shared) {
        rz_refcount_inc_box(xs);
        rz_refcount_inc_box(f);
        if (is_fold) rz_refcount_inc_box(acc);
    }
    observed_f = f; expected_f_count = shared ? 2 : 1;
    effects = curried_effects = 0;
#if RZ_HEAP_DESTINATION
    marker = (rz_destination_t){0};
    rz_pending_destination = &marker;
    rz_pending_destination_fn = rizz_list_map;
#endif
    struct counters before = snapshot();
    rz_box_t out = is_fold ?
        rz_call(rizz_list_fold,3,(rz_box_t[]){f,acc,xs}) :
        rz_call(rizz_list_map,2,(rz_box_t[]){f,xs});
    report(name,shared,before);
#if RZ_HEAP_DESTINATION
    assert(rz_pending_destination == &marker && rz_pending_destination_fn == rizz_list_map);
    assert(!marker.filled);
    rz_pending_destination = NULL;
    rz_pending_destination_fn = NULL;
#endif
    if (is_fold) {
        if (variant == 3) {
            /* Fold accumulator is a callable. Saturating the final PAP
               releases the nested captured accumulators and heads. */
            assert(effects == 0 && out.as.obj->header.num_fields == 2);
            out = rz_apply1(rz_unbox_ptr(out), str(888));
            assert(value(out) == 888);
        } else {
            assert(effects == N && value(out) == N-1);
            assert(curried_effects == (variant == 2 ? N : 0));
        }
    } else if (variant == 2) {
        assert(effects == 0);
        rz_box_t p = out;
        for (unsigned i=0; i<N; ++i, p=tail(p)) {
            rz_box_t h = head(p);
            assert(h.as.obj->header.obj_type == RZ_PARTIAL_APP && h.as.obj->header.num_fields == 1);
            rz_refcount_inc_box(h);
            rz_box_t result = rz_apply1(rz_unbox_ptr(h),str(555));
            assert(value(result) == i);
            rz_refcount_dec_box(result);
        }
        assert(p.as.obj->header.tag == 0);
    } else {
        assert(effects == N);
        check_list(out,false,0);
        assert(head(out).as.obj == first.as.obj);
    }
    if (shared) {
        assert(rc(xs) == 1 && rc(f) == 1);
        check_list(xs,false,0);
        assert(head(xs).as.obj == first.as.obj);
        rz_refcount_dec_box(xs); rz_refcount_dec_box(f);
        if (is_fold) {
            assert(rc(acc) == 1);
            if (variant != 3) assert(value(acc) == 999);
            rz_refcount_dec_box(acc);
        }
    }
    if (variant == 1) {
        assert(rc(capture) == 1);
        rz_refcount_dec_box(capture);
    }
    rz_refcount_dec_box(out);
    assert(rc(first) == 1 && value(first) == 0);
    rz_refcount_dec_box(first);
    assert(cb_allocs-start.allocs == cb_frees-start.frees);
}
static void generated_map(bool shared) {
    struct counters start = snapshot();
    rz_box_t xs = list(true);
    if (shared) rz_refcount_inc_box(xs);
    effects = 0;
    struct counters before = snapshot();
    rz_box_t out = rz_call(rizz_pc_map_int,1,&xs);
    report("generated-map-int",shared,before);
    check_list(out,true,1);
    if (shared) { check_list(xs,true,0); rz_refcount_dec_box(xs); }
    rz_refcount_dec_box(out);
    assert(cb_allocs-start.allocs == cb_frees-start.frees);
}
static void generated_fold(bool shared) {
    struct counters start = snapshot();
    rz_box_t xs = list(true);
    if (shared) rz_refcount_inc_box(xs);
    rz_box_t f = rz_lift_c_fun(CB_GENERATED_FOLD, 2, NULL, 0);
    effects = 0;
    struct counters before = snapshot();
    rz_box_t out = rz_call(rizz_list_fold,3,(rz_box_t[]){f,rz_make_int(0),xs});
    report("generated-fold-int",shared,before);
    assert(out.kind == RZ_BOX_INT && out.as.i64 == N*(N-1)/2);
    if (shared) { check_list(xs,true,0); rz_refcount_dec_box(xs); }
    assert(cb_allocs-start.allocs == cb_frees-start.frees);
}
int main(void) {
    for (unsigned shared=0; shared<2; ++shared) {
        generated_map(shared);
        generated_fold(shared);
        probe("map-exact",shared,false,0);
        probe("map-captured",shared,false,1);
        probe("map-unsaturated",shared,false,2);
        probe("fold-exact",shared,true,0);
        probe("fold-captured",shared,true,1);
        probe("fold-curried",shared,true,2);
        probe("fold-unsaturated",shared,true,3);
    }
}

/* Oracles for actual compiler-emitted reuse calls. regression.py instruments
   the ordinary field assignments in a temporary copy of the runtime. */
#define _POSIX_C_SOURCE 200809L
#include "rizzo.h"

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


typedef struct {
    unsigned ordinary_calls, preserving_calls, hits, nulls, skipped, writes;
} Counts;
static Counts counts;
static bool shared_input;

static rz_object_t *tracked_reuse(rz_object_t *obj, int16_t tag, int16_t n, rz_box_t *args) {
    uint64_t before = regression_field_writes;
    rz_object_t *out = rz_reuse_object(obj, tag, n, args);
    CHECK(regression_field_writes - before == (unsigned)n);
    ++counts.ordinary_calls;
    counts.writes += n;
    return out;
}

static bool same_box(rz_box_t a, rz_box_t b) {
    if (a.kind != b.kind) return false;
    switch (a.kind) {
    case RZ_BOX_INT: return a.as.i64 == b.as.i64;
    case RZ_BOX_PTR: return a.as.obj == b.as.obj;
    case RZ_BOX_STRING_LITERAL: return a.as.str == b.as.str;
    }
    return false;
}

static rz_object_t *tracked_preserving(rz_object_t *obj, int16_t tag, int16_t n,
                                     uint64_t mask, rz_box_t *args) {
    uint64_t before = regression_field_writes;
    bool applicable = obj && obj->header.obj_type == RZ_OBJECT
        && obj->header.refcount == 1 && obj->header.num_fields == n && n <= 64
        && n > 0 && obj->header.tag == tag && mask != 0;
    if (applicable && n < 64 && mask >> n) applicable = false;
    unsigned skip = 0;
    if (applicable) {
        for (unsigned i = 0; i < (unsigned)n; ++i) {
            if (mask & (UINT64_C(1) << i)) {
                CHECK(same_box(rz_object_get_field(obj, i), args[i]));
                ++skip;
            }
        }
    }
    rz_object_t *out = rz_reuse_object_preserving(obj, tag, n, mask, args);
    CHECK(regression_field_writes - before == (unsigned)n - skip);
    if (applicable) CHECK(out == obj);
    ++counts.preserving_calls;
    counts.hits += skip != 0;
    counts.nulls += obj == NULL;
    counts.skipped += skip;
    counts.writes += n - skip;
    return out;
}

#define rz_reuse_object tracked_reuse
#define rz_reuse_object_preserving tracked_preserving
#define main generated_main
#include "regression-generated.c"
#undef main
#undef rz_reuse_object_preserving
#undef rz_reuse_object

static void begin_counts(void) {
    counts = (Counts){0};
}
static void check_counts(const char *name, unsigned calls, unsigned sites,
                         unsigned hits, unsigned nulls, unsigned fields, unsigned skipped) {
    if (!REG_REUSE) calls = sites = hits = nulls = fields = skipped = 0;
    if (!REG_STORES) sites = hits = nulls = skipped = 0;
    printf("%s/%s calls=%u preserving=%u hits=%u nulls=%u writes=%u skipped=%u\n",
        name, shared_input ? "shared" : "unique", counts.ordinary_calls + counts.preserving_calls, counts.preserving_calls,
        counts.hits, counts.nulls, counts.writes, counts.skipped);
    CHECK(counts.ordinary_calls + counts.preserving_calls == calls);
    CHECK(counts.preserving_calls == sites);
    CHECK(counts.hits == hits);
    CHECK(counts.nulls == nulls);
    CHECK(counts.writes == fields - skipped);
    CHECK(counts.skipped == skipped);
}

static void test_wide(bool shared) {
    rz_box_t i = rz_make_int(71), lit = rz_make_str_lit("literal"),
        b = rz_make_ptr(rz_bool_ctor(true)), s = string("managed"), old = string("replace");
    int bool_refs = b.as.obj->header.refcount;
    rz_box_t p = ctor(0,5,(rz_box_t[]){i,lit,b,s,old});
    if (shared) rz_refcount_inc_box(p);
    begin_counts();
    rz_box_t out = call1(rizz_reg_wide,p);
    check_counts("wide",1,1,!shared,shared,5,shared ? 0 : 4);
    shape(out,0,5);
    for (int j = 0; j < 4; ++j) CHECK(same_box(field(out,j), ((rz_box_t[]){i,lit,b,s})[j]));
    check_string(field(out,4),"replace!");
    check_refs(s,1+shared);
    if (shared) {
        check_string(field(p,4),"replace");
        rz_refcount_dec_box(p);
    }
    CHECK(b.as.obj->header.refcount == bool_refs);
    rz_refcount_dec_box(out);
    CHECK(b.as.obj->header.refcount == bool_refs-1);
}

static void test_pairs(bool shared) {
    for (int mode = 0; mode < 6; ++mode) {
        rz_box_t a = string("same"), b = string(mode == 5 ? "different" : "other");
        rz_refcount_inc_box(a); /* Keep the old allocation alive for identity checks. */
        rz_box_t p = ctor(0,2,(rz_box_t[]){a,b});
        if (shared) rz_refcount_inc_box(p);
        begin_counts();
        rz_box_t out;
        if (mode == 0) out = call1(rizz_reg_swap,p);
        else if (mode == 1) out = call1(rizz_reg_equal_new,p);
        else if (mode < 4) out = call2(rizz_reg_branch,p,rz_make_ptr(rz_bool_ctor(mode == 2)));
        else out = call1(rizz_reg_token_branch,p);
        bool retained = mode == 1; /* Branch between projections and reset rejects. */
        check_counts((const char*[]){"swap","equal-new","branch-true","branch-false","token-branch-true","token-branch-false"}[mode],
            mode < 2 || REG_EAGER,retained,retained&&!shared,retained&&shared,
            mode < 2 || REG_EAGER ? 2 : 0,retained&&!shared);
        shape(out,0,2);
        if (mode == 0 || mode == 3 || mode == 5) {
            CHECK(same_box(field(out,0),b)); CHECK(same_box(field(out,1),a));
        } else if (mode == 1) {
            check_string(field(out,0),"same");
            CHECK(!same_box(field(out,0),a)); CHECK(same_box(field(out,1),b));
        } else {
            CHECK(same_box(field(out,0),a)); check_string(field(out,1),"other!");
        }
        if (shared) {
            CHECK(same_box(field(p,0),a)); CHECK(same_box(field(p,1),b));
            rz_refcount_dec_box(p);
        }
        rz_refcount_dec_box(out);
        check_refs(a,1);
        rz_refcount_dec_box(a);
    }
}

static rz_box_t list(const char **labels, size_t n) {
    rz_box_t x = ctor(0,0,NULL);
    for (size_t i = n; i > 0; --i) x = ctor(1,2,(rz_box_t[]){string(labels[i-1]),x});
    return x;
}

static void check_list(rz_box_t x, const char **labels, size_t n) {
    for (size_t i = 0; i < n; ++i) {
        shape(x,1,2); check_string(field(x,0),labels[i]); x = field(x,1);
    }
    shape(x,0,0);
}

static void test_lists(bool shared) {
    const char *abc[] = {"a","b","c"}, *de[] = {"d","e"},
        *abcde[] = {"a","b","c","d","e"}, *cba[] = {"c","b","a"};
    for (int reverse = 0; reverse < 2; ++reverse) {
        rz_box_t p = list(abc,3), q = reverse ? RZ_UNIT : list(de,2);
        if (shared) rz_refcount_inc_box(p);
        begin_counts();
        rz_box_t out = reverse ? call1(rizz_reg_reverse,p) : call2(rizz_reg_append,p,q);
        check_counts(reverse ? "reverse" : "append",3,3,shared ? 0 : 3,shared ? 3 : 0,6,shared ? 0 : 3);
        check_list(out,reverse ? cba : abcde,reverse ? 3 : 5);
        if (shared) {
            check_list(p,abc,3); rz_refcount_dec_box(p);
        }
        if (!reverse) {
            check_list(q,de,2); rz_refcount_dec_box(q);
        }
        rz_refcount_dec_box(out);
    }
}

static rz_box_t leaf(int i, const char *s) {
    return ctor(0,3,(rz_box_t[]){rz_make_int(i),string(s),string("meta")});
}

static void test_tree(bool shared) {
    rz_box_t l = leaf(1,"left"), r = leaf(3,"right"), label = string("label"), meta = string("branch-meta");
    rz_box_t t = ctor(1,5,(rz_box_t[]){l,rz_make_int(2),label,meta,r}), v = string("updated");
    if (shared) rz_refcount_inc_box(t);
    begin_counts();
    rz_box_t out = call2(rizz_reg_tree,t,v);
    check_counts("tree",2,2,shared ? 0 : 2,shared ? 2 : 0,8,shared ? 0 : 6);
    shape(out,1,5); shape(field(out,0),0,3);
    check_int(field(field(out,0),0),1);
    CHECK(same_box(field(field(out,0),1),v));
    check_string(field(field(out,0),2),"meta");
    check_int(field(out,1),2);
    CHECK(same_box(field(out,2),label)); CHECK(same_box(field(out,3),meta));
    CHECK(same_box(field(out,4),r)); check_string(field(r,1),"right");
    if (shared) {
        CHECK(same_box(field(t,0),l)); check_string(field(l,1),"left");
        rz_refcount_dec_box(t);
    }
    rz_refcount_dec_box(out); check_refs(v,1); rz_refcount_dec_box(v);
}

static size_t expected_size;
static uint64_t expected_edges;
static unsigned callbacks;
static rz_channel_t old_channel;

static rz_box_t observe(size_t argc, rz_box_t *args) {
    CHECK(argc == 1);
    check_string(args[0],"keep");
    check_heap(expected_size,expected_edges);
    uint64_t before = rz_heap_stats.candidate_visits;
    rz_heap_update(old_channel,rz_make_int(47));
    if (!expected_size) CHECK(rz_heap_stats.candidate_visits == before);
    check_heap(expected_size,expected_edges);
    ++callbacks;
    rz_refcount_dec_box(args[0]);
    return rz_make_int(10);
}

static void test_signal_child(bool shared) {
    check_heap(0,0);
    old_channel = rz_channel_alloc();
    rz_channel_t next = rz_channel_alloc();
    rz_box_t old = call2(rizz_init_signal,rz_make_channel(old_channel),rz_make_int(5));
    rz_box_t s = string("retained"), marker = string("keep"), p = ctor(0,3,(rz_box_t[]){s,marker,old});
    if (shared) rz_refcount_inc_box(p);
    expected_size = shared;
    expected_edges = shared ? rz_heap_stats.live_edges : 0;
    unsigned previous = callbacks;
    begin_counts();
    rz_box_t out = rz_call(rizz_reg_signal_child,3,
        (rz_box_t[]){p,rz_lift_c_fun(observe,1,NULL,0),rz_make_channel(next)});
    check_counts("signal-child",1,1,!shared,shared,3,!shared);
    CHECK(callbacks == previous+1);
    shape(out,0,3); CHECK(same_box(field(out,0),s));
    CHECK(same_box(field(out,1),marker));
    check_int(signal_ptr(field(out,2))->head,10);
    if (shared) {
        CHECK(rz_heap_size == 2); check_int(signal_ptr(old)->head,47);
        rz_refcount_dec_box(p);
    }
    CHECK(rz_heap_size == 1);
    rz_heap_update(next,rz_make_int(93));
    check_int(signal_ptr(field(out,2))->head,93);
    rz_refcount_dec_box(out);
    check_heap(0,0);
}

static void test_cross_layout(bool shared) {
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t input = ctor(0, 5, (rz_box_t[]){string("a"), string("b"), string("c"), string("d"), string("e")});
    if (shared) rz_refcount_inc_box(input);
    begin_counts();
    rz_box_t result = call2(rizz_reg_to_signal, input, rz_make_channel(ch));
    check_counts("to-signal",0,0,0,0,0,0);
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
    begin_counts();
    rz_box_t record = call1(rizz_reg_from_signal, result);
    check_counts("from-signal",1,0,0,0,5,0);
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

static void test_signal_parent(bool shared) {
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t head = string("head");
    rz_box_t p = call2(rizz_init_signal,rz_make_channel(ch),head);
    rz_refcount_dec_box(head);
    CHECK(same_box(signal_ptr(p)->head,head));
    if (shared) rz_refcount_inc_box(p);
    begin_counts();
    rz_box_t out = call1(rizz_reg_from_signal_once,p);
    check_counts("from-signal-once",1,1,0,shared,5,0);
    shape(out,0,5);
    CHECK(same_box(field(out,0),head));
    const char *labels[] = {"head","b","c","d","e"};
    for (int i = 0; i < 5; ++i) check_string(field(out,i),labels[i]);
    check_refs(head,1+shared);
    if (shared) {
        CHECK(rz_heap_size == 1);
        CHECK(same_box(signal_ptr(p)->head,head));
        rz_refcount_dec_box(p);
    }
    check_heap(0,0);
    check_refs(head,1);
    rz_refcount_dec_box(out);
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
    CHECK(call2(rizz_reg_equal, first, changed).as.obj == &RZ_BOOL_FALSE);
    rz_refcount_dec_box(first); rz_refcount_dec_box(second); rz_refcount_dec_box(changed);

    rz_box_t x = string("heap");
    rz_box_t out;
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


static void test_helper(void) {
    // A null reset token allocates and writes all fields.
    rz_box_t s = string("null");
    begin_counts();
    rz_box_t out = rz_make_ptr(tracked_preserving(NULL,0,1,1,(rz_box_t[]){s}));
    CHECK(counts.preserving_calls == 1 && counts.nulls == 1 && counts.writes == 1);
    CHECK(same_box(field(out,0),s));
    rz_refcount_dec_box(out);

    // A valid ordinary reset token may be reused with a different tag or
    // narrower arity, but those layouts cannot retain slots. An out-of-range
    // mask also falls back to the full store path.
    for (int mode = 0; mode < 3; ++mode) {
        rz_box_t p = ctor(0,2,(rz_box_t[]){RZ_UNIT,RZ_UNIT});
        rz_object_t *token = rz_reset_object(p.as.obj);
        int tag = mode == 0 ? 1 : 0;
        int n = mode == 1 ? 1 : 2;
        uint64_t mask = mode == 2 ? 4 : 1;
        rz_box_t args[] = {string("new"), RZ_UNIT};
        begin_counts();
        out = rz_make_ptr(tracked_preserving(token,tag,n,mask,args));
        CHECK(counts.hits == 0 && counts.writes == (unsigned)n);
        shape(out,tag,n); CHECK(same_box(field(out,0),args[0]));
        rz_refcount_dec_box(out);
    }

    // Bit 63 is valid for a 64-slot object; no shift by 64 is allowed.
    rz_box_t fields[64];
    for (int i = 0; i < 64; ++i) fields[i] = RZ_UNIT;
    fields[63] = string("last");
    rz_box_t wide = ctor(0,64,fields);
    CHECK(rz_perceus_try_drop(wide,UINT64_C(1)<<63,true));
    begin_counts();
    out = rz_make_ptr(tracked_preserving(wide.as.obj,0,64,UINT64_C(1)<<63,fields));
    CHECK(counts.hits == 1 && counts.writes == 63);
    check_string(field(out,63),"last");
    rz_refcount_dec_box(out);

    // Even with equal field counts a reset signal must never skip stores.
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t sig = call2(rizz_init_signal,rz_make_channel(ch),rz_make_int(3));
    rz_object_t *token = rz_reset_object(sig.as.obj);
    CHECK(token && token->header.obj_type == RZ_SIGNAL);
    check_heap(0,0);
    rz_box_t args[] = {string("first"), string("second"),RZ_UNIT,RZ_UNIT,RZ_UNIT};
    begin_counts();
    out = rz_make_ptr(tracked_preserving(token,0,5,1,args));
    CHECK(counts.hits == 0 && counts.writes == 5);
    shape(out,0,5); CHECK(same_box(field(out,0),args[0]));
    rz_refcount_dec_box(out);
    check_heap(0,0);
}

int main(void) {
    CHECK(generated_main() == 0);
    for (int shared = 0; shared <= 1; ++shared) {
        shared_input = shared;
        test_wide(shared); test_pairs(shared); test_lists(shared); test_tree(shared);
        test_signal_child(shared); test_cross_layout(shared); test_signal_parent(shared);
    }
    test_reactive();
#if RZ_HEAP_DESTINATION
    CHECK(rz_heap_stats.destination_hits > 0);
#else
    CHECK(rz_heap_stats.destination_hits == 0);
#endif
    test_values(); test_helper();
    CHECK(callbacks == 2);
    check_heap(0,0);
    rz_refcount_dec_box(rizz_reg_global);
    rizz_reg_global = RZ_UNIT;
    free(rz_global_output_signals); rz_global_output_signals = NULL;
    free(rz_global_port_output_signals); rz_global_port_output_signals = NULL;
    puts("PASS: preserving reuse oracles");
    return 0;
}

#include <assert.h>
#define main generated_main
#include "regression-generated.c"
#undef main

#define HO (RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO)

static rz_signal_t *signal(rz_box_t box)
{
    assert(box.kind == RZ_BOX_PTR && rz_unbox_ptr(box));
    assert(rz_object_get_type(rz_unbox_ptr(box)) == RZ_SIGNAL);
    return (rz_signal_t *)rz_unbox_ptr(box);
}

static void check_int(rz_box_t box, int64_t value, bool updated)
{
    rz_signal_t *s = signal(box);
    assert(s->head.kind == RZ_BOX_INT && rz_unbox_int(s->head) == value);
    assert(rz_signal_updated(s) == updated);
}

static void heap(size_t count)
{
    assert(rz_heap_size == count);
    size_t n = 0;
    for (rz_signal_t *s = rz_heap_head.next; s != &rz_heap_tail; s = s->next) {
        assert(s->prev->next == s && s->next->prev == s);
        assert(++n <= count);
    }
    assert(n == count);
    if (!count) {
        assert(rz_heap_tail.prev == &rz_heap_head);
        assert(!rz_heap_stats.live_edges);
    }
#if RZ_HEAP_DESTINATION
    assert(!rz_pending_destination && !rz_pending_destination_fn);
#endif
}

static void event(const char *name, rz_channel_t c, int64_t value,
                  uint64_t attempts, uint64_t hits)
{
    uint64_t a = rz_heap_stats.destination_attempts;
    uint64_t h = rz_heap_stats.destination_hits;
    rz_step(c, rz_make_int(value));
    a = rz_heap_stats.destination_attempts - a;
    h = rz_heap_stats.destination_hits - h;
    assert(a == attempts * RZ_HEAP_DESTINATION);
    assert(h == hits * RZ_HEAP_DESTINATION);
    printf("%s attempts=%" PRIu64 " hits=%" PRIu64 "\n", name, a, h);
}

static rz_box_t root(rz_fun *fn, rz_channel_t c)
{
    return rz_call(fn, 1, (rz_box_t[]){rz_make_channel(c)});
}

static void equal(rz_box_t a, rz_box_t b)
{
    rz_box_t result = rz_eq(a, b);
    assert(rz_object_tag(rz_unbox_ptr(result)) == RZ_TAG_BOOL_TRUE);
    rz_refcount_dec_box(result);
}

static void test_root(const char *name, rz_fun *fn, int value, int expected, bool hit)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t owner = root(fn, c);
    rz_signal_t *original = signal(owner);
    check_int(owner, 0, false);
    heap(1);
    event(name, c, value, 1, hit);
    assert(signal(owner) == original);
    check_int(owner, expected, true);
    rz_box_t independent = rz_call(rizz_ho_fresh, 1, (rz_box_t[]){rz_make_int(expected)});
    assert(signal(independent) != original);
    equal(independent, owner);
    rz_refcount_dec_box(independent);
    heap(1);
    event("inert", c, 0, 0, 0);
    check_int(owner, expected, false);
    rz_refcount_dec_box(owner);
    heap(0);
}

static void test_shared(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t source = rz_call(rizz_ho_fresh, 1, (rz_box_t[]){rz_make_int(42)});
    rz_refcount_inc_box(source);
    rz_box_t owner = rz_call(rizz_ho_shared_root, 2, (rz_box_t[]){rz_make_channel(c), source});
    check_int(owner, 0, false);
    event("shared", c, 100, 1, 0);
    check_int(owner, 42, true);
    check_int(source, 42, false);
    assert(signal(owner) != signal(source) && signal(source)->_base.refcount == 1);
    equal(owner, source);
    heap(2);
    rz_refcount_dec_box(owner);
    rz_refcount_dec_box(source);
    heap(0);
}

static void test_partial(void)
{
    // An unsaturated inner application is legal in ordinary code, not a Signal tail.
    rz_box_t part = rz_call(rizz_ho_partial_control, 1, (rz_box_t[]){rz_make_int(13)});
    assert(rz_object_get_type(rz_unbox_ptr(part)) == RZ_PARTIAL_APP);
    assert(rz_function_get_arity(rz_unbox_fun(part)) == 2);
    assert(rz_unbox_ptr(part)->header.num_fields == 1);
    rz_refcount_inc_box(part);
    rz_box_t a = rz_call(rizz_ho_finish_partial, 2, (rz_box_t[]){part, rz_make_int(29)});
    rz_box_t b = rz_call(rizz_ho_finish_partial, 2, (rz_box_t[]){part, rz_make_int(30)});
    check_int(a, 42, false);
    check_int(b, 43, false);
    rz_refcount_dec_box(a);
    rz_refcount_dec_box(b);
    heap(0);
    puts("partial ordinary shared PAP: 42,43");
}

static void check_list(rz_box_t list, const char *first, const char *second, int refs)
{
    const char *values[] = {first, second};
    for (int i = 0; i < 2; i++) {
        rz_object_t *node = rz_unbox_ptr(list);
        assert(rz_object_tag(node) == RZ_TAG_LIST_CONS);
        assert(node->header.refcount == (i == 0 ? refs : 1));
        rz_box_t str = rz_object_get_field(node, 0);
        assert(rz_object_get_type(rz_unbox_ptr(str)) == RZ_STRING);
        assert(rz_unbox_ptr(str)->header.refcount == 1);
        assert(strcmp(rz_string_data(str), values[i]) == 0);
        list = rz_object_get_field(node, 1);
    }
    assert(rz_object_tag(rz_unbox_ptr(list)) == RZ_TAG_LIST_NIL);
}

static void test_boxed(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t owner = root(rizz_ho_boxed_root, c);
    rz_signal_t *s = signal(owner);
    rz_box_t old_head = s->head, old_tail = s->tail;
    rz_refcount_inc_box(old_head);
    rz_refcount_inc_box(old_tail);
    assert(rz_unbox_ptr(old_tail)->header.refcount == 2);
    check_list(old_head, "0", "1", 2);
    event("boxed first", c, 19, 1, HO);
    assert(signal(owner) == s && rz_signal_updated(s));
    assert(rz_unbox_ptr(s->tail) != rz_unbox_ptr(old_tail));
    assert(rz_unbox_ptr(s->tail)->header.refcount == 1);
    assert(rz_unbox_ptr(old_tail)->header.refcount == 1);
    check_list(old_head, "0", "1", 1);
    check_list(s->head, "19", "20", 1);
    rz_box_t expected = rz_call(rizz_ho_strings, 1, (rz_box_t[]){rz_make_int(19)});
    equal(s->head, expected);
    rz_refcount_dec_box(expected);
    heap(1);
    event("boxed next", c, 31, 1, HO);
    assert(signal(owner) == s && rz_signal_updated(s));
    check_list(s->head, "31", "32", 1);
    check_list(old_head, "0", "1", 1);
    rz_refcount_dec_box(owner);
    rz_refcount_dec_box(old_head);
    rz_refcount_dec_box(old_tail);
    heap(0);
}

static void test_retire(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t owner = root(rizz_ho_retire_root, c);
    heap(2);
    event("retire", c, 73, 2, 1 + HO);
    check_int(owner, 73, true);
    heap(1);
    assert(!rz_heap_stats.live_edges);
    event("retire inert", c, 74, 0, 0);
    check_int(owner, 73, false);
    rz_refcount_dec_box(owner);
    heap(0);
}

static void test_effect(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_random_state = UINT64_C(123456789);
    rz_box_t owner = root(rizz_ho_effect_root, c);
    assert(rz_random_state == UINT64_C(123456789));
    event("effect", c, 123, 1, HO);
    // First draw is in the delayed function expression, second in the argument.
    check_int(owner, INT64_C(589007977904), true);
    assert(rz_random_state == UINT64_C(14571250924493977904));
    rz_refcount_dec_box(owner);
    heap(0);
}

static void ordinary(int64_t n)
{
    rz_box_t a = rz_call(rizz_ho_ordinary_direct, 1, (rz_box_t[]){rz_make_int(n)});
    rz_box_t b = rz_call(rizz_ho_ordinary_callback, 1, (rz_box_t[]){rz_make_int(n)});
    assert(rz_unbox_int(a) == 17 && rz_unbox_int(b) == 19);
    heap(0);
    printf("ordinary depth=%" PRId64 " direct=17 dynamic=19\n", n);
}

int main(int argc, char **argv)
{
    setvbuf(stdout, NULL, _IONBF, 0);
    rz_init_rizzo();
    if (argc == 2 && strcmp(argv[1], "--deep") == 0) {
        ordinary(4096);
    } else {
        test_root("fresh", rizz_ho_fresh_root, 31, 31, HO);
        test_root("direct", rizz_ho_direct_root, 37, 37, true);
        test_root("wrapper", rizz_ho_wrapper_root, 41, 41, HO);
        test_root("double", rizz_ho_double_root, 43, 43, false);
        test_root("nonterminal inner", rizz_ho_nonterminal_root, 47, 48, HO);
        test_shared();
        test_partial();
        test_boxed();
        test_retire();
        test_effect();
        ordinary(32);
    }
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    rz_heap_init();
    return 0;
}

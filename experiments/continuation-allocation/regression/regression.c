#include <assert.h>
#include <inttypes.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <stdint.h>

static uint64_t allocation_count, fusion_hits;
static void *count_malloc(size_t size) {
    ++allocation_count;
    return malloc(size);
}
#define malloc count_malloc
#define RZ_HEAP_DELAY_FUSION_HIT() (++fusion_hits)
#define main generated_main
#include "regression-generated.c"
#undef main
#undef malloc

#define FUSION RZ_HEAP_DELAY_FUSION
#define HO (RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO)
#define CALL(fn, ...) rz_call(rizz_##fn, sizeof((rz_box_t[]){__VA_ARGS__}) / sizeof(rz_box_t), (rz_box_t[]){__VA_ARGS__})
#define I rz_make_int
#define C rz_make_channel

static rz_object_t *object(rz_box_t value) {
    assert(value.kind == RZ_BOX_PTR && rz_unbox_ptr(value));
    return rz_unbox_ptr(value);
}
static rz_signal_t *signal(rz_box_t value) {
    rz_object_t *obj = object(value);
    assert(rz_object_get_type(obj) == RZ_SIGNAL);
    return (rz_signal_t *)obj;
}
static rz_box_t field(rz_box_t value, int index) {
    return rz_object_get_field(object(value), index);
}
static void refs(rz_box_t value, int expected) {
    assert(object(value)->header.refcount == expected);
}
static rz_box_t retain(rz_box_t value) {
    rz_refcount_inc_box(value);
    return value;
}
static void heap(size_t expected) {
    assert(rz_heap_size == expected);
    size_t n = 0;
    for (rz_signal_t *s = rz_heap_head.next; s != &rz_heap_tail; s = s->next) {
        assert(s->prev->next == s && s->next->prev == s);
        assert(++n <= expected);
    }
    assert(n == expected);
    if (!expected) assert(!rz_heap_stats.live_edges);
#if RZ_HEAP_DESTINATION
    assert(!rz_pending_destination && !rz_pending_destination_fn);
#endif
}
static void integer(rz_box_t owner, int64_t expected, bool updated) {
    rz_signal_t *s = signal(owner);
    assert(s->head.kind == RZ_BOX_INT && rz_unbox_int(s->head) == expected);
    assert(rz_signal_updated(s) == updated);
}
static void never(rz_box_t owner) {
    assert(signal(owner)->tail.as.obj == &RZ_NEVER_OBJ);
}
static void event(const char *name, rz_channel_t c, rz_box_t v,
                  unsigned expected, unsigned attempts, unsigned destination_hits) {
    uint64_t h = fusion_hits, a = allocation_count;
    uint64_t da = rz_heap_stats.destination_attempts, dh = rz_heap_stats.destination_hits;
    rz_step(c, v); // consumes v
    assert(fusion_hits - h == expected * FUSION);
    assert(rz_heap_stats.destination_attempts - da == attempts * RZ_HEAP_DESTINATION);
    assert(rz_heap_stats.destination_hits - dh == destination_hits * RZ_HEAP_DESTINATION);
    printf("event %s fusion=%" PRIu64 " malloc=%" PRIu64 " attempts=%" PRIu64 " destination=%" PRIu64 "\n",
           name, fusion_hits-h, allocation_count-a,
           rz_heap_stats.destination_attempts-da, rz_heap_stats.destination_hits-dh);
}

static void int_case(const char *name, rz_channel_t c, rz_box_t root,
                     int64_t expected, unsigned fused, unsigned destination) {
    rz_signal_t *original = signal(root);
    integer(root, 0, false);
    heap(1);
    event(name, c, I(3), fused, 1, destination);
    assert(signal(root) == original);
    integer(root, expected, true);
    never(root);
    heap(1);
    printf("value %s=%" PRId64 "\n", name, expected);
    event("inert", c, I(8), 0, 0, 0);
    integer(root, expected, false);
    rz_refcount_dec_box(root);
    heap(0);
}

static void sharing(void) {
    for (int level = 0; level < 3; ++level) {
        rz_channel_t c = rz_channel_alloc();
        rz_box_t owner = CALL(fuse_fresh, C(c), I(4));
        rz_box_t later = signal(owner)->tail;
        rz_box_t delay = field(later, 0);
        rz_box_t thunk = field(delay, 0);
        assert(rz_object_tag(object(later)) == RZ_TAG_LATER_APP);
        assert(rz_object_tag(object(delay)) == RZ_TAG_DELAY);
        assert(rz_object_get_type(object(thunk)) == RZ_PARTIAL_APP);
        assert(rz_function_get_arity(rz_unbox_fun(thunk)) == 2);
        rz_box_t held = retain(level == 0 ? later : level == 1 ? delay : thunk);
        refs(held, 2);
        const char *name = level == 0 ? "shared-later" : level == 1 ? "shared-delay" : "shared-thunk";
        event(name, c, I(9), 1, 1, 1);
        integer(owner, 409, true);
        never(owner);
        refs(held, 1);
        // The retained old object still denotes the original thunk and capture.
        rz_box_t live_thunk = level == 0 ? field(field(held, 0), 0) : level == 1 ? field(held, 0) : held;
        refs(live_thunk, 1);
        assert(rz_unbox_int(ARGS_OF(rz_unbox_fun(live_thunk))->args[0]) == 4);
        if (level == 0 || level == 1) {
            // Reuse the retained old Later or Delay in a second compiled root.
            rz_box_t other = level == 0 ? CALL(fuse_from_later, held) : CALL(fuse_from_delay, C(c), held);
            heap(2);
            event("shared-reuse", c, I(8), 1, 1, 1);
            integer(other, 408, true);
            integer(owner, 409, false);
            refs(held, 1);
            rz_refcount_dec_box(other);
        }
        rz_refcount_dec_box(owner);
        rz_refcount_dec_box(held);
        heap(0);
        printf("value %s=409\n", name);
    }
}

static void managed(void) {
    rz_channel_t c = rz_channel_alloc();
    rz_box_t s = rz_make_string_len("abc", 3);
    rz_box_t root = CALL(fuse_string_root, C(c), retain(s));
    refs(s, 2);
    event("string-alias", c, retain(s), 1, 1, 1);
    assert(strcmp(rz_string_data(signal(root)->head), "abcabcabc") == 0);
    assert(strcmp(rz_string_data(s), "abc") == 0);
    refs(s, 1);
    never(root);
    rz_refcount_dec_box(root);
    rz_refcount_dec_box(s);
    heap(0);
    puts("value string-alias=abcabcabc");

    c = rz_channel_alloc();
    s = rz_make_string_len("list", 4);
    rz_box_t list = CALL(fuse_list_value, s);
    refs(s, 3);
    root = CALL(fuse_list_root, C(c), retain(list));
    // Also retain the old Delay and thunk so the capture is live through
    // independent owners while the identical pointer arrives via Wait.
    rz_box_t delay = retain(field(signal(root)->tail, 0));
    rz_box_t thunk = retain(field(delay, 0));
    event("list-alias", c, retain(list), 1, 1, 1);
    rz_box_t tuple = signal(root)->head;
    assert(object(field(tuple, 0)) == object(list));
    rz_box_t rest = field(tuple, 1);
    assert(object(field(rest, 0)) == object(list));
    assert(object(field(rest, 1)) == object(list));
    assert(object(field(list, 0)) == object(s));
    assert(object(field(field(list, 1), 0)) == object(s));
    assert(rz_object_tag(object(field(field(list, 1), 1))) == RZ_TAG_LIST_NIL);
    assert(!strcmp(rz_string_data(s), "list"));
    refs(list, 5); // host, retained thunk, three output fields
    refs(s, 3);    // host, two list fields
    refs(delay, 1);
    refs(thunk, 2);
    rz_refcount_dec_box(delay);
    refs(thunk, 1);
    rz_refcount_dec_box(thunk);
    refs(list, 4);
    rz_refcount_dec_box(root);
    refs(list, 1);
    rz_refcount_dec_box(list);
    refs(s, 1);
    rz_refcount_dec_box(s);
    heap(0);
    puts("value list-alias=[list,list] repeated three times");
}

static void shared_result(void) {
    rz_channel_t c = rz_channel_alloc();
    rz_box_t source = CALL(fuse_ho_leaf, I(42));
    rz_box_t owner = CALL(fuse_shared_root, C(c), retain(source));
    refs(source, 2);
    heap(2);
    event("shared-result", c, I(1), 1, 1, 0);
    integer(owner, 42, true);
    integer(source, 42, false);
    assert(signal(owner) != signal(source));
    refs(source, 1);
    heap(2);
    rz_refcount_dec_box(owner);
    rz_refcount_dec_box(source);
    heap(0);
    puts("value shared-result=42");
}

int main(void) {
    setvbuf(stdout, NULL, _IONBF, 0);
    rz_init_rizzo();
    printf("layout box=%zu object=%zu pap=%zu capture=%zu signal=%zu\n",
        sizeof(rz_box_t), sizeof(rz_object_t), sizeof(rz_function_t),
        offsetof(rz_function_args_t, args), sizeof(rz_signal_t));
    rz_channel_t c = rz_channel_alloc();
    int_case("fresh", c, CALL(fuse_fresh, C(c), I(4)), 403, 1, 1);
    sharing();
    managed();
    shared_result();
    c = rz_channel_alloc();
    rz_random_state = UINT64_C(123456789);
    int_case("argument-before-target", c, CALL(fuse_order, C(c), I(2)), INT64_C(2589007977904), 1, 1);
    assert(rz_random_state == UINT64_C(14571250924493977904));
    c = rz_channel_alloc();
    rz_random_state = UINT64_C(123456789);
    int_case("effectful-thunk", c, CALL(fuse_effect, C(c), I(2)), INT64_C(589009977904316866), 0, 1);
    assert(rz_random_state == UINT64_C(3156334742818316866));
    c = rz_channel_alloc();
    int_case("ostar", c, CALL(fuse_ostar, C(c), I(4)), 403, 0, 1);
    c = rz_channel_alloc();
    int_case("unknown", c, CALL(fuse_unknown, C(c), CALL(fuse_int_value, I(4))), 403, 0, 1);
    c = rz_channel_alloc();
    int_case("undersaturated", c, CALL(fuse_under, C(c), I(4)), 437, 0, 0);
    c = rz_channel_alloc();
    int_case("nested", c, CALL(fuse_nested, C(c), I(4)), 403, 0, 0);
    c = rz_channel_alloc();
    int_case("nested-unknown", c, CALL(fuse_nested_unknown, C(c), I(4), CALL(fuse_identity_value, RZ_UNIT)), 403, 0, 0);
    c = rz_channel_alloc();
    int_case("ho-adapter", c, CALL(fuse_ho_root, C(c), CALL(fuse_ho_value, RZ_UNIT)), 3, !HO, HO);
    heap(0);
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    rz_heap_init();
    printf("retired heap=%zu edges=%" PRIu64 "\n", rz_heap_size, rz_heap_stats.live_edges);
    puts("PASS");
    return 0;
}

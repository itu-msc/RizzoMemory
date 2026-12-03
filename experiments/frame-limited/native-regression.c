#include <assert.h>
#include <malloc.h>

/* Call actual generated Rizzo functions with a native observer. Do not replace
   the allocator, reset/reuse helpers, or scheduler. */
#define main frame_generated_main
#include "frame-generated.c"
#undef main
#include "../../src/test/scheduler-config.h"

#ifndef FRAME_REUSE
#error FRAME_REUSE must be 0 for disabled, 1 for eager or drop-guided
#endif

#define CALL(f, ...) rz_call(rizz_##f, sizeof((rz_box_t[]){__VA_ARGS__}) / sizeof(rz_box_t), (rz_box_t[]){__VA_ARGS__})
#define INT(n) rz_make_int(n)

static rz_object_t *object(rz_box_t b, rz_object_type_t type, size_t fields)
{
    assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b) != NULL);
    rz_object_t *o = rz_unbox_ptr(b);
    assert(rz_object_get_type(o) == type && o->header.num_fields == fields);
    assert(o->header.refcount > 0);
    return o;
}

#ifdef __RZ_DEBUG_INFO
#define SIGNAL_FIELDS 6
#else
#define SIGNAL_FIELDS 5
#endif

static rz_signal_t *signal(rz_box_t b)
{
    rz_signal_t *s = (rz_signal_t *)object(b, RZ_SIGNAL, SIGNAL_FIELDS);
    assert(malloc_usable_size(s) >= sizeof(*s));
    return s;
}

static void heap(size_t count)
{
    assert(rz_heap_size == count);
    size_t walked = 0;
    for (rz_signal_t *s = rz_heap_head.next; s != &rz_heap_tail; s = s->next) {
        assert(s->prev->next == s && s->next->prev == s);
        assert(++walked <= count);
    }
    assert(walked == count);
#if RZ_HEAP_SCHEDULER != 0
    assert(rz_heap_index_available);
#endif
    if (count == 0) {
        assert(rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
        assert(rz_heap_stats.live_edges == 0);
    }
}

static void int_value(rz_box_t b, int64_t n)
{
    assert(b.kind == RZ_BOX_INT && rz_unbox_int(b) == n);
}

static void head(rz_signal_t *s, int64_t n, bool updated)
{
    int_value(s->head, n);
    assert(rz_signal_updated(s) == updated);
}

static void address(rz_box_t b, uintptr_t old, bool expected)
{
    /* ASan's quarantine keeps fresh allocations distinct from recently freed
       ones. Compare saved integer addresses, never dereference a freed object. */
    assert(((uintptr_t)rz_unbox_ptr(b) == old) == expected);
}

static rz_box_t probe_identity(size_t n, rz_box_t *args)
{
    assert(n == 1);
    return args[0];
}

static rz_box_t make_pap(rz_fun *f)
{
    return rz_lift_c_fun(f, 1, NULL, 0);
}

static uintptr_t retired;
static rz_signal_t *transition;
static unsigned probes;

static rz_box_t probe_retirement(size_t n, rz_box_t *args)
{
    assert(n == 1);
    ++probes;
    /* This callback is after the source's last use but before the five-field
       constructor. The old source must already be gone, even in a scheduler
       transition whose old clock previously owned that source. */
    heap(transition ? 1 : 0);
    for (rz_signal_t *s = rz_heap_head.next; s != &rz_heap_tail; s = s->next)
        assert((uintptr_t)s != retired);
    assert(rz_heap_stats.live_edges == 0);
#if RZ_HEAP_SCHEDULER >= 3
    assert(rz_heap_transitioning == transition);
    if (transition)
        assert(transition->subscriptions == NULL);
#endif
    return args[0];
}

static void fields_value(rz_box_t fields, int64_t first)
{
    rz_object_t *o = object(fields, RZ_OBJECT, 5);
    assert(malloc_usable_size(o) >= sizeof(rz_object_t) + 5 * sizeof(rz_box_t));
    for (int i = 0; i < 5; ++i)
        int_value(rz_object_get_field(o, i), first + i);
}

static void layouts(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t fields = CALL(frame_make_fields, INT(1));
    uintptr_t old = (uintptr_t)rz_unbox_ptr(fields);
    assert(malloc_usable_size(rz_unbox_ptr(fields)) == sizeof(rz_object_t) + 5 * sizeof(rz_box_t));
    rz_box_t val = CALL(frame_to_signal, fields, rz_make_channel(c));
    rz_signal_t *s = signal(val);
    address(val, old, FRAME_REUSE && SIGNAL_FIELDS == 5);
    assert(malloc_usable_size(s) == sizeof(rz_signal_t));
    head(s, 15, false);
    heap(1);
    rz_step(c, INT(31));
    head(s, 31, true);

    retired = (uintptr_t)s;
    fields = CALL(frame_to_fields, val, make_pap(probe_retirement));
    address(fields, retired, FRAME_REUSE);
    fields_value(fields, 31);
    /* Debug signal storage is larger than an ordinary five-field object. */
    assert(malloc_usable_size(rz_unbox_ptr(fields)) ==
           (FRAME_REUSE ? sizeof(rz_signal_t) : sizeof(rz_object_t) + 5 * sizeof(rz_box_t)));
    heap(0);
    rz_step(c, INT(99));
    fields_value(fields, 31);
    rz_refcount_dec_box(fields);
    assert(probes == 1);

    /* Both layout transitions must fall back when another owner survives. */
    fields = CALL(frame_make_fields, INT(2));
    rz_refcount_inc_box(fields);
    val = CALL(frame_to_signal, fields, rz_make_channel(c));
    assert(rz_unbox_ptr(fields)->header.refcount == 1);
    fields_value(fields, 2);
    address(val, (uintptr_t)rz_unbox_ptr(fields), false);
    rz_refcount_dec_box(fields);
    rz_refcount_inc_box(val);
    fields = CALL(frame_to_fields, val, make_pap(probe_identity));
    address(fields, (uintptr_t)rz_unbox_ptr(val), false);
    fields_value(fields, 20);
    head(signal(val), 20, false);
    rz_step(c, INT(32));
    head(signal(val), 32, true);
    fields_value(fields, 20);
    rz_refcount_dec_box(val);
    rz_refcount_dec_box(fields);
    heap(0);
    puts("FRAME TRACE layouts 15 31 retired shared 20 32");
}

static rz_box_t plus_ten(size_t n, rz_box_t *args)
{
    assert(n == 1);
    return INT(rz_unbox_int(args[0]) + 10);
}

static rz_box_t stop_at_two(size_t n, rz_box_t *args)
{
    assert(n == 1);
    return rz_make_ptr(rz_bool_ctor(rz_unbox_int(args[0]) == 2));
}

static void signals(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t s = CALL(frame_source, rz_make_channel(c), INT(2));
    uintptr_t old = (uintptr_t)rz_unbox_ptr(s);
    rz_box_t v = CALL(frame_stop, make_pap(stop_at_two), s);
    address(v, old, FRAME_REUSE);
    head(signal(v), 2, false);
    heap(1);
    rz_step(c, INT(3));
    head(signal(v), 2, false);
    rz_refcount_dec_box(v);
    heap(0);

    s = CALL(frame_source, rz_make_channel(c), INT(1));
    old = (uintptr_t)rz_unbox_ptr(s);
    v = CALL(frame_stop, make_pap(stop_at_two), s);
    address(v, old, false);
    heap(2);
    rz_box_t mapped = CALL(frame_map, make_pap(plus_ten), v);
    head(signal(mapped), 11, false);
    heap(3);
    rz_step(c, INT(2));
    head(signal(mapped), 12, true);
    /* The stop transition consumes the last owner of its source. */
    heap(2);
    rz_step(c, INT(4));
    head(signal(mapped), 12, false);
    rz_refcount_dec_box(mapped);
    heap(0);

    s = CALL(frame_source, rz_make_channel(c), INT(5));
    rz_refcount_inc_box(s); /* external owner in addition to the map's clock */
    v = CALL(frame_map, make_pap(plus_ten), s);
    assert(signal(s)->_base.refcount == 2);
    rz_step(c, INT(6));
    head(signal(s), 6, true);
    head(signal(v), 16, true);
    rz_refcount_dec_box(v);
    assert(signal(s)->_base.refcount == 1);
    rz_step(c, INT(7));
    head(signal(s), 7, true);
    rz_refcount_dec_box(s);
    heap(0);
    puts("FRAME TRACE signals 2 11 12 16 7");
}

static rz_box_t string(const char *str)
{
    return rz_make_string_len(str, strlen(str));
}

static rz_box_t list(const char **values, size_t n)
{
    rz_box_t tail = rz_make_ptr(rz_ctor(RZ_TAG_LIST_NIL, 0, NULL));
    while (n != 0)
        tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LIST_CONS, 2, string(values[--n]), tail));
    return tail;
}

static void list_value(rz_box_t b, const char **values, size_t n, uintptr_t *addresses)
{
    for (size_t i = 0; i < n; ++i) {
        rz_object_t *o = object(b, RZ_OBJECT, 2);
        assert(rz_object_tag(o) == RZ_TAG_LIST_CONS);
        assert(strcmp(rz_string_data(rz_object_get_field(o, 0)), values[i]) == 0);
        if (addresses)
            addresses[i] = (uintptr_t)o;
        b = rz_object_get_field(o, 1);
    }
    assert(rz_object_tag(object(b, RZ_OBJECT, 0)) == RZ_TAG_LIST_NIL);
}

static void lists(void)
{
    const char *ab[] = {"a", "b"}, *cd[] = {"c", "d"};
    const char *abcd[] = {"a", "b", "c", "d"}, *dcba[] = {"d", "c", "b", "a"};
    uintptr_t old[4], now[4], reverse[4];
    rz_box_t left = list(ab, 2), right = list(cd, 2);
    list_value(left, ab, 2, old);
    list_value(right, cd, 2, old + 2);
    rz_box_t appended = CALL(list_append, left, right);
    list_value(appended, abcd, 4, now);
    assert((now[0] == old[0]) == FRAME_REUSE && (now[1] == old[1]) == FRAME_REUSE);
    assert(now[2] == old[2] && now[3] == old[3]);
    rz_refcount_dec_box(right); /* list_append borrows its second argument */
    rz_box_t reversed = CALL(list_reverse, appended);
    list_value(reversed, dcba, 4, reverse);
    for (size_t i = 0; i < 4; ++i)
        assert((reverse[i] == now[3-i]) == FRAME_REUSE);
    rz_refcount_dec_box(reversed);

    rz_channel_t c = rz_channel_alloc();
    left = list(ab, 2);
    rz_box_t source = CALL(frame_source_lists, rz_make_channel(c), left);
    rz_refcount_dec_box(left); /* source borrows list */
    rz_box_t mapped = CALL(frame_list_signal, source);
    list_value(signal(mapped)->head, (const char *[]){"a", "b", "end"}, 3, NULL);
    rz_step(c, list(cd, 2));
    assert(rz_signal_updated(signal(mapped)));
    list_value(signal(mapped)->head, (const char *[]){"c", "d", "end"}, 3, NULL);
    rz_step(rz_channel_alloc(), INT(0));
    assert(!rz_signal_updated(signal(mapped)));
    rz_refcount_dec_box(mapped);
    heap(0);
    puts("FRAME TRACE lists abcd dcba abend cdend");
}

static void pair_value(rz_box_t p, const char *a, const char *b)
{
    rz_object_t *o = object(p, RZ_OBJECT, 2);
    assert(strcmp(rz_string_data(rz_object_get_field(o, 0)), a) == 0);
    assert(strcmp(rz_string_data(rz_object_get_field(o, 1)), b) == 0);
}

static rz_box_t owned_pair(size_t n, rz_box_t *args)
{
    assert(n == 2);
    return rz_make_ptr(rz_ctor_var(0, 2, args[0], args[1]));
}

static void pap_and_globals(void)
{
    rz_box_t a = string("north"), b = string("south");
    rz_box_t swapped = CALL(frame_swap, a, b);
    pair_value(swapped, "south", "north");
    rz_refcount_dec_box(swapped);
    assert(rz_unbox_ptr(a)->header.refcount == 1 && rz_unbox_ptr(b)->header.refcount == 1);

    swapped = CALL(frame_branch, a, b, rz_make_ptr(rz_bool_ctor(true)));
    pair_value(swapped, "north", "south");
    rz_refcount_dec_box(swapped);
    swapped = CALL(frame_branch, a, b, rz_make_ptr(rz_bool_ctor(false)));
    pair_value(swapped, "south", "north");
    rz_refcount_dec_box(swapped);
    rz_box_t some = CALL(frame_wrong_size, INT(20), INT(22));
    assert(rz_object_tag(object(some, RZ_OBJECT, 1)) == RZ_TAG_SOME);
    int_value(rz_object_get_field(rz_unbox_ptr(some), 0), 42);
    rz_refcount_dec_box(some);
    rz_refcount_inc_box(a);
    rz_refcount_inc_box(b);
    swapped = CALL(frame_unknown, rz_lift_c_fun(owned_pair, 2, NULL, 0), a, b);
    pair_value(swapped, "south", "north");
    rz_refcount_dec_box(swapped);

    rz_box_t p = CALL(frame_make_pair, a, b);
    rz_refcount_inc_box(p);
    assert(rz_object_tag(rz_unbox_ptr(CALL(frame_borrowed_pap, p))) == RZ_TAG_BOOL_TRUE);
    pair_value(p, "north", "south");
    assert(rz_unbox_ptr(p)->header.refcount == 1);

    rz_refcount_inc_box(a);
    rz_box_t closure = CALL(frame_owned_pap, a);
    rz_refcount_inc_box(closure);
    rz_refcount_inc_box(p);
    assert(rz_object_tag(rz_unbox_ptr(rz_apply1(rz_unbox_ptr(closure), p))) == RZ_TAG_BOOL_TRUE);
    assert(rz_unbox_ptr(p)->header.refcount == 1);
    assert(rz_object_tag(rz_unbox_ptr(rz_apply1(rz_unbox_ptr(closure), p))) == RZ_TAG_BOOL_TRUE);
    assert(rz_unbox_ptr(a)->header.refcount == 1 && rz_unbox_ptr(b)->header.refcount == 1);
    rz_refcount_dec_box(a);
    rz_refcount_dec_box(b);

    rz_object_t *global = rz_unbox_ptr(rizz_frame_global);
    for (int i = 0; i < 3; ++i) {
        swapped = CALL(frame_global_swap, RZ_UNIT);
        pair_value(swapped, "south", "north");
        pair_value(rizz_frame_global, "north", "south");
        assert(rz_unbox_ptr(rizz_frame_global) == global && global->header.refcount == 1);
        assert(rz_unbox_ptr(swapped) != global);
        rz_refcount_dec_box(swapped);
    }
    puts("FRAME TRACE pairs south north pap true global north south");
}

static void retire_during_step(void)
{
    rz_channel_t input = rz_channel_alloc(), output = rz_channel_alloc();
    rz_box_t root = CALL(frame_retire_root, make_pap(probe_retirement), rz_make_channel(input), rz_make_channel(output));
    transition = signal(root);
    rz_signal_t *source = rz_heap_head.next;
    assert(source != transition && source->next == transition);
    assert(source->_base.refcount == 1);
#if RZ_HEAP_SCHEDULER != 0
    assert(source->dependents != NULL && source->dependents->owner == transition);
    assert(rz_heap_stats.live_edges == 2);
#endif
    retired = (uintptr_t)source;
    heap(2);
    rz_step(input, INT(8));
    head(transition, 50, true);
    heap(1);
    assert(probes == 2);
    transition = NULL;
    rz_step(input, INT(9));
    head(signal(root), 50, false);
    rz_step(output, INT(17));
    head(signal(root), 17, true);
    rz_step(output, INT(18));
    head(signal(root), 18, true);
    rz_refcount_dec_box(root);
    heap(0);
    puts("FRAME TRACE retirement 50 17 18");
}

int main(int argc, char **argv)
{
    if (print_scheduler_configuration(argc, argv)) return EXIT_SUCCESS;
    assert(frame_generated_main() == 0);
    assert(sizeof(rz_signal_t) == sizeof(rz_object_t) + SIGNAL_FIELDS * sizeof(rz_box_t));
    layouts();
    signals();
    lists();
    pap_and_globals();
    retire_during_step();
    rz_refcount_dec_box(rizz_frame_global);
    rizz_frame_global = RZ_UNIT;
    rz_heap_init();
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    return 0;
}

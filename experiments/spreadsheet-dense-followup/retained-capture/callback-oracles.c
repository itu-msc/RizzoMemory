/* Run the existing generated list suite, then focused retained PAP cases. */
#include "compiler-regression.c"

static rz_box_t current_closure;
static unsigned expected_closure_refs, expected_capture_refs, calls;

static void check_call(rz_box_t capture) {
    assert(refs(current_closure) == expected_closure_refs);
    assert(refs(capture) == expected_capture_refs);
    check_destination();
    ++calls;
}
static rz_box_t return_capture(size_t n, rz_box_t *args) {
    assert(n == 2);
    check_call(args[0]);
    rz_refcount_dec_box(args[1]);
    return args[0];
}
static rz_box_t return_list(size_t n, rz_box_t *args) {
    assert(n == 2);
    check_call(args[0]);
    shape(args[0], 1, 2);
    same(field(args[0], 0), args[1]);
    rz_refcount_dec_box(args[0]);
    return args[1];
}
static rz_box_t finish_three(size_t n, rz_box_t *args) {
    assert(n == 3 && calls == 0);
    check_string(args[0], "capture");
    check_string(args[1], "first");
    check_string(args[2], "second");
    assert(refs(current_closure) == expected_closure_refs);
    check_destination();
    ++calls;
    rz_refcount_dec_box(args[0]);
    rz_refcount_dec_box(args[1]);
    return args[2];
}

static void capture_alias(bool shared) {
    rz_box_t cap = str("alias");
    current_closure = rz_lift_c_fun(return_capture, 2, &cap, 1);
    if (shared) rz_refcount_inc_box(current_closure);
    expected_closure_refs = 1 + shared;
    calls = 0;
    begin_destination();
    for (unsigned i = 0; i < 4; ++i) {
        /* Independent owned argument aliases the captured managed string. */
        rz_refcount_inc_box(cap);
        expected_capture_refs = 3;
        rz_box_t out = rz_apply1_retained(current_closure, cap);
        same(out, cap);
        assert(refs(cap) == 2);
        rz_refcount_dec_box(out);
        assert(refs(cap) == 1);
    }
    end_destination();
    assert(calls == 4);
    if (shared) rz_refcount_dec_box(current_closure);
    rz_refcount_dec_box(current_closure);
}

static void list_alias(bool shared) {
    rz_box_t head = str("list child");
    rz_box_t cap = cons(head, nil());
    current_closure = rz_lift_c_fun(return_list, 2, &cap, 1);
    if (shared) rz_refcount_inc_box(current_closure);
    expected_closure_refs = 1 + shared;
    expected_capture_refs = 2;
    calls = 0;
    begin_destination();
    rz_refcount_inc_box(head);
    rz_box_t out = rz_apply1_retained(current_closure, head);
    end_destination();
    same(out, head);
    assert(calls == 1 && refs(cap) == 1 && refs(head) == 2);
    if (shared) rz_refcount_dec_box(current_closure);
    rz_refcount_dec_box(current_closure);
    assert(refs(out) == 1);
    check_string(out, "list child");
    rz_refcount_dec_box(out);
}

static void partial_fallback(bool shared) {
    rz_box_t cap = str("capture");
    current_closure = rz_lift_c_fun(finish_three, 3, &cap, 1);
    if (shared) rz_refcount_inc_box(current_closure);
    expected_closure_refs = 1 + shared;
    calls = 0;
    begin_destination();
    rz_box_t partial = rz_apply1_retained(current_closure, str("first"));
    assert(calls == 0 && refs(cap) == 2);
    assert(refs(current_closure) == expected_closure_refs);
    assert(partial.as.obj->header.tag == 3 && partial.as.obj->header.num_fields == 2);
    /* Also exercise the exact saturated two-capture fallback. */
    rz_box_t out = rz_apply1_retained(partial, str("second"));
    end_destination();
    assert(calls == 1);
    check_string(out, "second");
    assert(refs(cap) == 2 && refs(partial) == 1);
    rz_refcount_dec_box(out);
    rz_refcount_dec_box(partial);
    assert(refs(cap) == 1);
    if (shared) rz_refcount_dec_box(current_closure);
    rz_refcount_dec_box(current_closure);
}

int main(void) {
    assert(list_regression_main() == 0);
    for (unsigned shared = 0; shared < 2; ++shared) {
        capture_alias(shared);
        list_alias(shared);
        partial_fallback(shared);
    }
    puts("PASS: retained one capture, string and list aliases, shared PAP, partial and two-capture fallback");
    return 0;
}

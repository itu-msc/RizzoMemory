/* Include the actual compiled program; use only values valid for its types. */
#define main generated_main
#include "model.c"
#undef main

static void require(bool ok, const char *what) {
    if (!ok) {
        fprintf(stderr, "regression failed: %s\n", what);
        exit(1);
    }
}

static uint64_t digest = UINT64_C(14695981039346656037);
static void mix(uint64_t x) { digest = (digest ^ x) * UINT64_C(1099511628211); }

static void integer(rz_box_t b, int64_t expected, const char *what) {
    require(b.kind == RZ_BOX_INT && rz_unbox_int(b) == expected, what);
    mix((uint64_t)expected);
}
static void boolean(rz_box_t b, bool expected, const char *what) {
    require(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b) == rz_bool_ctor(expected), what);
    mix(expected);
    rz_refcount_dec_box(b);
}
static void string(rz_box_t b, const char *expected) {
    size_t n = strlen(expected);
    require(rz_string_byte_length(b) == n && !memcmp(rz_string_data(b), expected, n),
            "string contents");
    for (size_t i = 0; i < n; i++) mix((unsigned char)expected[i]);
}
static rz_box_t field(rz_box_t b, unsigned i) {
    require(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b)->header.num_fields == 2
            && rz_object_tag(rz_unbox_ptr(b)) == 0, "tuple");
    return rz_object_get_field(rz_unbox_ptr(b), i);
}
static void one(rz_fun *fn, int64_t x, int64_t expected, const char *what) {
    rz_box_t b = rz_call(fn, 1, (rz_box_t[]){rz_make_int(x)});
    integer(b, expected, what);
    rz_refcount_dec_box(b);
}
static void two(rz_fun *fn, int64_t x, int64_t y, int64_t expected, const char *what) {
    rz_box_t b = rz_call(fn, 2, (rz_box_t[]){rz_make_int(x), rz_make_int(y)});
    integer(b, expected, what);
    rz_refcount_dec_box(b);
}

static void arithmetic(void) {
    for (int i = 0; i < 128; i++) {
        int64_t x = i % 127 - 63, y = (i * 31) % 89 - 44;
        two(rizz_reg_affine, x, y, 3*x+y, "affine");
        two(rizz_reg_chain, x, y, 10*x+2*y, "chain");
        two(rizz_reg_wide_call, x, y,
            x*y+(x+1)*(y+2)-(x-3)*(y-4)+(x+5)*(y+6), "wide call");
        one(rizz_reg_constant, x, -17, "constant");
        one(rizz_reg_id_int, x, x, "monomorphic identity");
        two(rizz_reg_branch, x, y, x < y ? x+y : x-y, "branch");
        int64_t n = x % 33, sum = y;
        for (int64_t j = 1; j <= n; j++) sum += 3*j;
        two(rizz_reg_recursive, n, y, sum, "recursive");
        int64_t divisor = y ? y : 1;
        two(rizz_reg_div, x, divisor, x/divisor, "division");
        two(rizz_reg_mod, x, divisor, x%divisor, "modulo");
        two(rizz_reg_transitive_control, x, divisor, x/divisor+7, "ineligible callee");
        one(rizz_reg_other, x, x < 0 ? -x : x, "abs");
        one(rizz_reg_poly_int, x, x, "polymorphic identity");
        two(rizz_reg_unknown, x, y, 3*x+y, "captured closure");
        two(rizz_reg_shadow, x, y, x-y, "local function shadow");
        two(rizz_reg_shadow_builtin, x, y, x-y, "local builtin shadow");
        two(rizz_reg_partial_use, x, y, 6*x+2*y+1, "reused integer PAP");
        boolean(rz_call(rizz_reg_equal, 2, (rz_box_t[]){rz_make_int(x), rz_make_int(y)}),
                x == y, "integer equality");
        boolean(rz_call(rizz_reg_equal, 2, (rz_box_t[]){rz_make_int(x), rz_make_int(x)}),
                true, "integer self equality");
    }
    /* Valid 64-bit inputs beyond the 32-bit range, including signed extremes
       on the identity path where no signed arithmetic can overflow. */
    one(rizz_reg_id_int, INT64_MIN, INT64_MIN, "minimum Int");
    one(rizz_reg_id_int, INT64_MAX, INT64_MAX, "maximum Int");
    two(rizz_reg_chain, INT64_C(1)<<40, -123, (INT64_C(10)<<40)-246, "64-bit chain");
    rz_box_t wide = rz_call(rizz_reg_wide, 8, (rz_box_t[]){
        rz_make_int(1), rz_make_int(-2), rz_make_int(3), rz_make_int(4),
        rz_make_int(5), rz_make_int(-6), rz_make_int(7), rz_make_int(8)});
    integer(wide, 96, "eight-argument boxed entry");
    rz_refcount_dec_box(wide);
    rz_box_t unit = rz_call(rizz_reg_unit, 1, (rz_box_t[]){RZ_UNIT});
    integer(unit, 8, "Unit control");
    rz_refcount_dec_box(unit);
}

static void managed(void) {
    rz_box_t label = rz_make_string_len("reading", 7);
    rz_box_t same = rz_make_string_len("reading", 7);
    rz_box_t other = rz_make_string_len("different", 9);
    require(rz_unbox_ptr(label) != rz_unbox_ptr(same), "independent managed strings");
    boolean(rz_call(rizz_reg_string_eq, 2, (rz_box_t[]){label, same}), true, "managed equality");
    boolean(rz_call(rizz_reg_string_eq, 2, (rz_box_t[]){label, other}), false, "managed inequality");
    boolean(rz_call(rizz_reg_string_eq, 2, (rz_box_t[]){label, rz_make_str_lit("reading")}),
            true, "mixed string representation equality");
    rz_refcount_dec_box(same);
    rz_refcount_dec_box(other);

    rz_box_t out = rz_call(rizz_reg_poly_string, 1, &label);
    string(out, "reading");
    rz_refcount_dec_box(out);
    string(label, "reading");
    require(rz_unbox_ptr(label)->header.refcount == 1, "borrowed string refcount");
    out = rz_call(rizz_reg_mixed, 2, (rz_box_t[]){rz_make_int(12), label});
    integer(out, 14, "mixed Int/String parameters");
    rz_refcount_dec_box(out);
    string(label, "reading");
    out = rz_call(rizz_reg_string, 1, (rz_box_t[]){rz_make_int(-13)});
    string(out, "-12");
    rz_refcount_dec_box(out);

    /* reg_label_partial consumes its input; retain one independent reference.
       The PAP is shared for the first application and owned for the second. */
    rz_refcount_inc_box(label);
    rz_box_t pap = rz_call(rizz_reg_label_partial, 1, &label);
    require(pap.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(pap)) == RZ_PARTIAL_APP,
            "managed PAP");
    rz_refcount_inc_box(pap);
    out = rz_apply1(rz_unbox_ptr(pap), rz_make_int(9));
    string(out, "reading:9");
    rz_refcount_dec_box(out);
    out = rz_apply1(rz_unbox_ptr(pap), rz_make_int(-4));
    string(out, "reading:-4");
    rz_refcount_dec_box(out);
    string(label, "reading");
    require(rz_unbox_ptr(label)->header.refcount == 1, "PAP capture released");

    /* Rizzo-generated PAP reuse and tuple result, with both a shared and a
       unique managed argument. */
    rz_refcount_inc_box(label);
    out = rz_call(rizz_reg_label_reuse, 2, (rz_box_t[]){label, rz_make_int(40)});
    string(field(out, 0), "reading:40");
    string(field(out, 1), "reading:41");
    rz_refcount_dec_box(out);
    string(label, "reading");
    require(rz_unbox_ptr(label)->header.refcount == 1, "shared PAP capture released");
    out = rz_call(rizz_reg_label_reuse, 2, (rz_box_t[]){label, rz_make_int(0)});
    string(field(out, 0), "reading:0");
    string(field(out, 1), "reading:1");
    rz_refcount_dec_box(out);
}

static void signal(rz_box_t b, int64_t v, bool updated) {
    require(b.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(b)) == RZ_SIGNAL, "signal");
    rz_signal_t *s = (rz_signal_t*)rz_unbox_ptr(b);
    require(rz_signal_updated(s) == updated, "signal updated flag");
    mix(updated);
    integer(s->head, v, "signal arithmetic");
}
static void check_reactive(rz_box_t root, int64_t x, bool updated) {
    signal(field(root, 0), x, updated);
    signal(field(field(root, 1), 0), 3*x+7, updated);
    signal(field(field(root, 1), 1), 10*(3*x+7)+4, updated);
}
static void reactive(void) {
    rz_channel_t input = rz_channel_alloc(), idle = rz_channel_alloc();
    rz_box_t root = rz_call(rizz_reg_reactive, 1, (rz_box_t[]){rz_make_channel(input)});
    int64_t x = 0;
    check_reactive(root, x, false);
    for (unsigned i = 0; i < 128; i++) {
        bool changed = i % 7 != 6;
        int64_t v = (int64_t)(i/2 % 43)-21;
        if (changed) x = v;
        rz_step(changed ? input : idle, rz_make_int(v));
        check_reactive(root, x, changed);
    }
    rz_refcount_dec_box(root);
    require(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail
            && rz_heap_tail.prev == &rz_heap_head, "empty signal heap");
}
int main(void) {
    rz_init_rizzo();
    arithmetic();
    managed();
    reactive();
    one(rizz_reg_effect, 5, 54, "effectful integer caller");
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    printf("\nregression ok %016" PRIx64 "\n", digest);
    return 0;
}

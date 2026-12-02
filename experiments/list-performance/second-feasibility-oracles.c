/* Run without timing. Native independent ownership and value checks. */
#include "pure_oracles.h"

static void same(rz_box_t a, rz_box_t b) {
    require(a.kind == RZ_BOX_PTR && b.kind == RZ_BOX_PTR && a.as.obj == b.as.obj, "same object");
}
static int rc(rz_box_t x) { return x.as.obj->header.refcount; }
static rz_box_t cons(rz_box_t h, rz_box_t t) { return ctor(1, 2, (rz_box_t[]){h,t}); }
static rz_box_t nil(void) { return ctor(0, 0, NULL); }

/* Accumulator owns its immediate; each callback consumes a managed head.
   Decimal digits verify order, not only the commutative sum. */
static rz_box_t fold_digit(size_t n, rz_box_t *args) {
    require(n == 2 && args[0].kind == RZ_BOX_INT && rz_box_is_string(args[1]), "fold args");
    const char *s = rz_string_data(args[1]);
    require(s[0] >= '1' && s[0] <= '9' && !s[1], "fold digit");
    int64_t value = args[0].as.i64 * 10 + s[0] - '0';
    rz_refcount_dec_box(args[1]);
    return rz_make_int(value);
}
static rz_box_t fold(rz_box_t x) {
    rz_box_t f = rz_lift_c_fun(fold_digit, 2, NULL, 0);
    return rz_call(rizz_list_fold, 3, (rz_box_t[]){f,rz_make_int(0),x});
}

static void check_fold(bool shared, bool mixed, bool wider) {
    rz_box_t head = rz_make_string_len("1",1), second = rz_make_string_len("2",1);
    rz_box_t tail = cons(second, nil());
    rz_box_t extra = rz_make_string_len("extra",5);
    rz_refcount_inc_box(head);
    rz_refcount_inc_box(second);
    rz_refcount_inc_box(extra);
    if (mixed) rz_refcount_inc_box(tail);
    rz_box_t p = wider ? ctor(1,3,(rz_box_t[]){head,tail,extra}) : cons(head,tail);
    if (!wider) rz_refcount_dec_box(extra);
    if (shared) rz_refcount_inc_box(p);
    /* Count above 2 must remain correct as well. */
    if (shared) rz_refcount_inc_box(p);
    rz_box_t result = fold(p);
    require(result.kind == RZ_BOX_INT && result.as.i64 == 12, "fold order");
    require(rc(head) == (shared ? 2 : 1), "head reference");
    require(rc(second) == ((shared || mixed) ? 2 : 1), "second reference");
    require(rc(extra) == (wider && shared ? 2 : 1), "extra reference");
    if (shared) {
        require(rc(p) == 2, "shared parent count");
        same(field(p,0),head);
        same(field(p,1),tail);
        rz_refcount_dec_box(p);
        rz_refcount_dec_box(p);
    }
    if (mixed) {
        require(rc(tail) == 1, "retained tail count");
        same(field(tail,0),second);
        rz_refcount_dec_box(tail);
    }
    require(rc(head) == 1 && rc(second) == 1 && rc(extra) == 1, "fold teardown");
    rz_refcount_dec_box(head); rz_refcount_dec_box(second); rz_refcount_dec_box(extra);
}

static void check_wide_reset(bool shared) {
    rz_box_t extra = str(99);
    rz_refcount_inc_box(extra);
    rz_box_t p = ctor(1,3,(rz_box_t[]){str(0),list(1,2,false),extra});
    if (shared) rz_refcount_inc_box(p);
    rz_box_t out = rz_call(rizz_pc_reverse,1,&p);
    check_list(out,0,3,true,false,false);
    if (shared) {
        require(rc(p) == 1 && rc(extra) == 2, "wide retained");
        same(field(p,2),extra);
        rz_refcount_dec_box(p);
    }
    require(rc(extra) == 1, "wide discarded extra");
    rz_refcount_dec_box(extra);
    rz_refcount_dec_box(out);
}

int main(void) {
    /* Unique prefix, retained suffix, aliased managed heads. */
    rz_box_t head = str(7), tail = cons(head,nil());
    rz_refcount_inc_box(head); rz_refcount_inc_box(tail);
    rz_box_t p = cons(head,tail), out = rz_call(rizz_pc_reverse,1,&p);
    same(field(out,0),head); same(field(field(out,1),0),head);
    same(field(tail,0),head);
    require(rc(tail) == 1 && rc(head) == 3, "mixed counts");
    rz_refcount_dec_box(out); require(rc(head) == 1, "mixed teardown");
    rz_refcount_dec_box(tail);

    /* Retained self-append: borrowed second argument aliases the first. */
    head = str(8); p = cons(head,nil());
    rz_refcount_inc_box(p);
    out = rz_call(rizz_pc_append,2,(rz_box_t[]){p,p});
    require(out.as.obj != p.as.obj, "self append allocation");
    same(field(out,0),head); same(field(out,1),p);
    require(rc(p) == 2 && rc(head) == 2, "self append counts");
    rz_refcount_dec_box(out); require(rc(p) == 1 && rc(head) == 1, "self append teardown");
    rz_refcount_dec_box(p);

    /* Static Boolean is a field, never a valid Cons owner. */
    if (!RZ_SECOND_OFF) {
        rz_box_t b = rz_make_ptr(&RZ_BOOL_TRUE);
        int old = rc(b);
        rz_refcount_inc_box(b); p = cons(b,nil());
        out = rz_call(rizz_pc_reverse,1,&p);
        same(field(out,0),b);
        rz_refcount_dec_box(out);
        require(rc(b) == old, "static Boolean balance");
    }
    check_fold(false,false,false);
    check_fold(true,false,false);
    check_fold(false,true,false);
    if (!RZ_SECOND_PROVEN) {
        /* Not a typed Cons. Explicit fallback probes for general layouts;
           A is intentionally restricted to proven ordinary two-field sites. */
        check_fold(false,false,true);
        check_fold(true,false,true);
        check_wide_reset(false);
        check_wide_reset(true);
    }
    puts(RZ_SECOND_PROVEN ? "typed ownership probes passed" : "typed and wider-layout ownership probes passed");
}

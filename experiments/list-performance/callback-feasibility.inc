/* Manual C feasibility variant; not a runtime or compiler change. */
static inline rz_fun *rz_retained_exact(rz_box_t f, unsigned arity) {
    if (f.kind != RZ_BOX_PTR || !f.as.obj ||
        f.as.obj->header.obj_type != RZ_PARTIAL_APP ||
        f.as.obj->header.num_fields != 0 || f.as.obj->header.tag != arity)
        return NULL;
    return rz_unbox_fun(f)->fun;
}

/* The caller retains f and transfers ownership of a. */
static inline rz_box_t rz_apply1_retained(rz_box_t f, rz_box_t a) {
    rz_fun *fn = rz_retained_exact(f, 1);
    if (fn)
        return fn(1, (rz_box_t[]){a});
    rz_refcount_inc_box(f);
    return rz_apply1(rz_unbox_ptr(f), a);
}

/* Only for consecutive applications where the intermediate has one use.
   The caller retains f and transfers ownership of both arguments. */
static inline rz_box_t rz_apply2_retained(rz_box_t f, rz_box_t a, rz_box_t b) {
    rz_fun *fn = rz_retained_exact(f, 2);
    if (fn)
        return fn(2, (rz_box_t[]){a,b});
    rz_refcount_inc_box(f);
    rz_box_t p = rz_apply1(rz_unbox_ptr(f), a);
    return rz_apply1(rz_unbox_ptr(p), b);
}

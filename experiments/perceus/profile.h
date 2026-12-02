/* Included in the temporary core.h after the runtime types and helpers. */
#pragma once
#define PC_SITE_MAX 4096
#define PC_FIELDS(X) \
    X(box_inc_pointer) X(box_inc_immediate) X(box_inc_null) \
    X(box_dec_pointer) X(box_dec_immediate) X(box_dec_null) \
    X(raw_inc_pointer) X(raw_dec_pointer) X(raw_inc_null) X(raw_dec_null) \
    X(raw_inc_immortal) X(raw_dec_immortal) \
    X(generated_inc_pointer) X(generated_inc_immediate) X(generated_inc_null) \
    X(generated_dec_pointer) X(generated_dec_immediate) X(generated_dec_null) \
    X(ordinary_drop_unique) X(ordinary_drop_shared) \
    X(ordinary_reset_unique) X(ordinary_reset_shared) \
    X(generated_drop_unique) X(generated_drop_shared) \
    X(generated_reset_unique) X(generated_reset_shared) \
    X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse) \
    X(proj_inc_pointer) X(proj_inc_immediate) X(proj_no_inc_pointer) X(proj_no_inc_immediate)
struct pc_counts {
#define PC_DECL(n) uint64_t n;
    PC_FIELDS(PC_DECL)
#undef PC_DECL
};
static struct pc_counts pc;
struct pc_site { uint64_t unique, shared, unique_pointer_fields, unique_immediate_fields,
                 shared_pointer_fields, shared_immediate_fields, unique_immortal_fields, shared_immortal_fields; };
static struct pc_site pc_sites[PC_SITE_MAX];

/* Appended to the disposable core.h. */
static bool pc_ordinary(rz_object_t *p) {
    return p && p->header.obj_type == RZ_OBJECT && p->header.refcount > 0;
}
static void pc_gen_inc(rz_box_t box) {
    if (rz_is_boxed(box)) ++pc.generated_inc_immediate;
    else if (box.as.obj) ++pc.generated_inc_pointer;
    else ++pc.generated_inc_null;
    rz_refcount_inc_box(box);
}
static void pc_gen_dec(rz_box_t box) {
    if (rz_is_boxed(box)) ++pc.generated_dec_immediate;
    else if (box.as.obj) {
        ++pc.generated_dec_pointer;
        if (pc_ordinary(box.as.obj)) {
            if (box.as.obj->header.refcount == 1) ++pc.generated_drop_unique;
            else ++pc.generated_drop_shared;
        }
    } else ++pc.generated_dec_null;
    rz_refcount_dec_box(box);
}
static rz_object_t *pc_gen_reset(rz_object_t *p) {
    if (pc_ordinary(p)) {
        if (p->header.refcount == 1) ++pc.generated_reset_unique;
        else ++pc.generated_reset_shared;
    }
    return rz_reset_object(p);
}
static void pc_proj(rz_box_t field, bool inc) {
    bool ptr = field.kind == RZ_BOX_PTR && field.as.obj;
    if (inc) { if (ptr) ++pc.proj_inc_pointer; else ++pc.proj_inc_immediate; }
    else { if (ptr) ++pc.proj_no_inc_pointer; else ++pc.proj_no_inc_immediate; }
}
static void pc_candidate(unsigned site, rz_box_t parent, unsigned n, const rz_box_t *fields) {
    if (parent.kind != RZ_BOX_PTR || !pc_ordinary(parent.as.obj)) return;
    struct pc_site *s = &pc_sites[site];
    bool unique = parent.as.obj->header.refcount == 1;
    if (unique) ++s->unique;
    else ++s->shared;
    for (unsigned i = 0; i < n; ++i) {
        rz_box_t field = fields[i];
        if (field.kind == RZ_BOX_PTR && field.as.obj) {
            if (unique) ++s->unique_pointer_fields;
            else ++s->shared_pointer_fields;
            if (field.as.obj->header.refcount < 0) {
                if (unique) ++s->unique_immortal_fields;
                else ++s->shared_immortal_fields;
            }
        } else if (rz_is_boxed(field)) {
            if (unique) ++s->unique_immediate_fields;
            else ++s->shared_immediate_fields;
        }
    }
}
static void pc_clear(void) {
    memset(&pc, 0, sizeof(pc));
    memset(pc_sites, 0, sizeof(pc_sites));
}
static void dp_print(void) {
    printf("{\"counts\":{");
#define PC_PRINT(n) printf("\"" #n "\":%" PRIu64 ",", pc.n);
    PC_FIELDS(PC_PRINT)
#undef PC_PRINT
    printf("\"sites\":{");
    bool first = true;
    for (unsigned i = 0; i < PC_SITE_MAX; ++i) {
        struct pc_site *s = &pc_sites[i];
        if (!s->unique && !s->shared) continue;
        printf("%s\"%u\":{\"unique\":%" PRIu64 ",\"shared\":%" PRIu64
               ",\"unique_pointer_fields\":%" PRIu64 ",\"unique_immediate_fields\":%" PRIu64
               ",\"shared_pointer_fields\":%" PRIu64 ",\"shared_immediate_fields\":%" PRIu64
               ",\"unique_immortal_fields\":%" PRIu64 ",\"shared_immortal_fields\":%" PRIu64 "}",
               first ? "" : ",", i, s->unique, s->shared, s->unique_pointer_fields,
               s->unique_immediate_fields, s->shared_pointer_fields, s->shared_immediate_fields,
               s->unique_immortal_fields, s->shared_immortal_fields);
        first = false;
    }
    printf("}}}");
}
#define dp_free free

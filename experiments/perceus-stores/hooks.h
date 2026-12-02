/* Only observations. The generated call and the runtime stores remain intact. */
struct store_site {
    uint64_t attempts, null_token, nonordinary, ordinary, layout_mismatch,
        ordinary_fields, potential_fields, narrow_fields, potential_hits, narrow_hits;
};
static struct store_site store_sites[4096];
static bool store_equal(rz_box_t a, rz_box_t b) {
    if (a.kind != b.kind) return false;
    switch (a.kind) {
    case RZ_BOX_INT: return a.as.i64 == b.as.i64;
    case RZ_BOX_PTR: return a.as.obj == b.as.obj;
    case RZ_BOX_STRING_LITERAL: return a.as.str == b.as.str;
    }
    return false;
}
static rz_object_t *store_observe(unsigned id, uint64_t same, uint64_t narrow,
    rz_object_t *obj, int16_t tag, int16_t n, rz_box_t *args) {
    struct store_site *s = &store_sites[id];
    ++s->attempts;
    if (!obj) ++s->null_token;
    else if (obj->header.obj_type != RZ_OBJECT) ++s->nonordinary;
    else {
        ++s->ordinary;
        s->ordinary_fields += n;
        if (obj->header.refcount != 1 || obj->header.num_fields != n || obj->header.tag != tag || n > 64)
            ++s->layout_mismatch;
        else {
            rz_object_fields_t *p = (rz_object_fields_t *)obj;
            for (unsigned i=0; i<(unsigned)n; ++i) {
                if (!(same & (UINT64_C(1)<<i))) continue;
                if (!store_equal(p->fields[i],args[i])) {
                    fprintf(stderr,"Store witness failed at site %u field %u\n",id,i);
                    abort();
                }
                ++s->potential_fields;
                if (narrow & (UINT64_C(1)<<i)) ++s->narrow_fields;
            }
            s->potential_hits += same != 0;
            s->narrow_hits += narrow != 0;
        }
    }
    return rz_reuse_object(obj,tag,n,args);
}
static void store_print(void) {
    bool first = true;
    for (unsigned i=0;i<4096;++i) {
        struct store_site *s = &store_sites[i];
        if (!s->attempts) continue;
        printf("%s\"%u\":{",first ? "" : ",",i);
        first = false;
#define SP(k) printf("\"" #k "\":%" PRIu64 ",",s->k)
        SP(attempts); SP(null_token); SP(nonordinary); SP(ordinary); SP(layout_mismatch);
        SP(ordinary_fields); SP(potential_fields); SP(narrow_fields); SP(potential_hits);
#undef SP
        printf("\"narrow_hits\":%" PRIu64 "}",s->narrow_hits);
    }
}

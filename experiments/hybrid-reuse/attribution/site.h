/* Called only from emitted C, after the runtime definitions. */
struct sp_site {
    uint64_t calls, unique, shared, reused, mallocs, stages;
    uint64_t rc_one, rc_two, rc_three, rc_more, rc_nonpositive;
    uint64_t field0_scalar, field0_unique, field0_shared,
             field1_scalar, field1_unique, field1_shared;
};
static struct sp_site sp[10000];
static void sp_field(struct sp_site *s, rz_box_t b, int k) {
    int ptr = b.kind == RZ_BOX_PTR && b.as.obj;
    int unique = ptr && b.as.obj->header.refcount == 1;
    if (k == 0) {
        if (!ptr) s->field0_scalar++;
        else if (unique) s->field0_unique++;
        else s->field0_shared++;
    } else {
        if (!ptr) s->field1_scalar++;
        else if (unique) s->field1_unique++;
        else s->field1_shared++;
    }
}
static void sp_ownership(struct sp_site *s, rz_object_t *obj) {
    int rc = obj->header.refcount;
    if (rc == 1) s->rc_one++;
    else if (rc == 2) s->rc_two++;
    else if (rc == 3) s->rc_three++;
    else if (rc > 3) s->rc_more++;
    else s->rc_nonpositive++;
    if (obj->header.obj_type == RZ_OBJECT) {
        if (obj->header.num_fields >= 1) sp_field(s, rz_object_get_field(obj,0),0);
        if (obj->header.num_fields >= 2) sp_field(s, rz_object_get_field(obj,1),1);
    } else if (obj->header.obj_type == RZ_SIGNAL) {
        rz_signal_t *sig = (rz_signal_t *)obj;
        sp_field(s, sig->head,0); sp_field(s,sig->tail,1);
    }
}
#define SP_RESET(name,orig) \
static rz_object_t *name(unsigned i, rz_object_t *obj) { \
    struct sp_site *s = &sp[i]; s->calls++; sp_ownership(s,obj); \
    uint64_t before = dp.malloc_calls; rz_object_t *out = orig(obj); \
    s->mallocs += dp.malloc_calls-before; \
    if (out) s->unique++; else s->shared++; return out; \
}
SP_RESET(sp_reset_object,rz_reset_object)
SP_RESET(sp_reset_signal,rz_reset_signal)
static rz_object_t *sp_reuse_object(unsigned i, rz_object_t *obj,int16_t tag,int16_t n,rz_box_t *args) {
    struct sp_site *s = &sp[i]; s->calls++;
    uint64_t before = dp.malloc_calls;
    rz_object_t *out = rz_reuse_object(obj,tag,n,args);
    s->mallocs += dp.malloc_calls-before; s->reused += obj && out == obj;
    return out;
}
static rz_object_t *sp_ctor(unsigned i, int16_t tag,int16_t n,rz_box_t *args) {
    struct sp_site *s = &sp[i]; s->calls++;
    uint64_t before = dp.malloc_calls; rz_object_t *out = rz_ctor(tag,n,args); s->mallocs += dp.malloc_calls-before;
    return out;
}
#define sp_ctor_var(i,t,n,...) sp_ctor(i,t,n,(rz_box_t[]){__VA_ARGS__})
static rz_object_t *sp_reuse_signal(unsigned i, rz_object_t *obj,rz_box_t head,rz_box_t tail) {
    struct sp_site *s = &sp[i]; s->calls++;
    uint64_t before = dp.malloc_calls; uint64_t recycled = dp.signal_reused;
    rz_object_t *out = rz_reuse_signal(obj,head,tail);
    s->mallocs += dp.malloc_calls-before; s->reused += dp.signal_reused-recycled;
    return out;
}
static rz_object_t *sp_signal_ctor(unsigned i,rz_box_t head,rz_box_t tail) {
    struct sp_site *s = &sp[i]; s->calls++;
    uint64_t before = dp.malloc_calls;
    rz_object_t *out = rz_signal_ctor(head,tail); s->mallocs += dp.malloc_calls-before; return out;
}
#if RZ_HEAP_DESTINATION
static rz_box_t sp_destination_reuse_signal(unsigned i,rz_destination_t *dest,rz_object_t *obj,rz_box_t head,rz_box_t tail) {
    struct sp_site *s=&sp[i]; s->calls++;
    uint64_t before=dp.malloc_calls, recycled=dp.signal_reused;
    rz_box_t out=rz_destination_reuse_signal(dest,obj,head,tail);
    s->mallocs+=dp.malloc_calls-before; s->reused+=dp.signal_reused-recycled;
    s->stages += dest && dest->filled; return out;
}
static rz_box_t sp_destination_signal(unsigned i,rz_destination_t *dest,rz_box_t head,rz_box_t tail) {
    struct sp_site *s=&sp[i]; s->calls++;
    uint64_t before=dp.malloc_calls; rz_box_t out=rz_destination_signal(dest,head,tail);
    s->mallocs+=dp.malloc_calls-before; s->stages+=dest&&dest->filled; return out;
}
#endif
static void sp_print(const char *phase) {
    for (unsigned i=0;i<10000;i++) {
        struct sp_site *s=&sp[i];
        if (!s->calls) continue;
        fprintf(stderr,"%s,%u",phase,i);
        const uint64_t *p=(const uint64_t *)s;
        for (unsigned j=0;j<sizeof(*s)/sizeof(*p);j++) fprintf(stderr,",%" PRIu64,p[j]);
        fprintf(stderr,"\n");
    }
}

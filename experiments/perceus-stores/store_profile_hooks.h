/* Included after the instrumented runtime functions. */
static rz_object_t *store_site_call(unsigned id, rz_object_t *obj, int16_t tag, int16_t n, rz_box_t *args) {
    struct store_site_counts *prior = active_store_site;
    active_store_site = &actual_sites[id];
    ++active_store_site->calls;
    rz_object_t *out = rz_reuse_object(obj,tag,n,args);
    active_store_site = prior;
    return out;
}
static rz_object_t *store_masked_site_call(unsigned id, rz_object_t *obj, int16_t tag, int16_t n, uint64_t mask, rz_box_t *args) {
    struct store_site_counts *prior = active_store_site;
    active_store_site = &actual_sites[id];
    ++active_store_site->calls;
    rz_object_t *out = rz_reuse_object_preserving(obj,tag,n,mask,args);
    active_store_site = prior;
    return out;
}
static void actual_print(void) {
    printf("{");
#define STORE_PRINT(name) printf("\"" #name "\":%" PRIu64 ",", stores.name);
    STORE_FIELDS(STORE_PRINT)
#undef STORE_PRINT
    printf("\"sites\":{");
    bool first = true;
    for (unsigned i=0;i<4096;++i) {
        struct store_site_counts *s=&actual_sites[i];
        if (!s->calls) continue;
        printf("%s\"%u\":{\"calls\":%" PRIu64,first ? "" : ",",i,s->calls);
        first=false;
#define STORE_PRINT_SITE(name) printf(",\"" #name "\":%" PRIu64,s->counts.name);
        STORE_FIELDS(STORE_PRINT_SITE)
#undef STORE_PRINT_SITE
        printf("}");
    }
    printf("}}");
}

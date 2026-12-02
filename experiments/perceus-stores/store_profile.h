/* Disposable instrumentation only. Included after the prior RC profiler. */
#define STORE_FIELDS(X) \
    X(ctor_payload_writes) X(ctor_metadata_writes) \
    X(reuse_payload_writes) X(reuse_metadata_writes) \
    X(masked_payload_writes) X(masked_metadata_writes) X(masked_payload_skipped) \
    X(masked_attempts) X(masked_hits) X(masked_null_fallbacks) X(masked_layout_fallbacks) \
    X(runtime_alloc_calls) X(runtime_free_calls) X(runtime_alloc_bytes)
struct store_counts {
#define STORE_DECL(name) uint64_t name;
    STORE_FIELDS(STORE_DECL)
#undef STORE_DECL
};
struct store_site_counts {
    uint64_t calls;
    struct store_counts counts;
};
static struct store_counts stores;
static struct store_site_counts actual_sites[4096];
static struct store_site_counts *active_store_site;
#define STORE_ADD(name, value) do { \
    stores.name += (value); \
    if (active_store_site) active_store_site->counts.name += (value); \
} while (0)
#define STORE_INC(name) STORE_ADD(name, 1)
static inline void *store_malloc(size_t n) {
    STORE_INC(runtime_alloc_calls);
    STORE_ADD(runtime_alloc_bytes,n);
    return rz_malloc(n);
}
static inline void store_free(void *p) {
    if (p) STORE_INC(runtime_free_calls);
    rz_free(p);
}
#undef rz_malloc
#undef rz_free
#define rz_malloc(n) store_malloc(n)
#define rz_free store_free

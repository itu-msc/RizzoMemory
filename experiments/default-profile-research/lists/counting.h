/* Included at the end of the copied allocation.h for counted builds only.
   The max_align_t union preserves the alignment of the underlying allocator. */
#include <stddef.h>
#include <stdint.h>
#include <assert.h>
typedef union { max_align_t alignment; size_t requested; } request_prefix;
static uint64_t requested_live, requested_peak, requested_total, requests, releases;
static void *request_malloc(size_t n) {
    request_prefix *p = malloc(sizeof(*p) + n);
    if (!p) abort();
    p->requested = n;
    ++requests;
    requested_total += n;
    requested_live += n;
    if (requested_live > requested_peak) requested_peak = requested_live;
    return p + 1;
}
static void request_free(void *ptr) {
    if (!ptr) return;
    request_prefix *p = (request_prefix *)ptr - 1;
    assert(requested_live >= p->requested);
    requested_live -= p->requested;
    ++releases;
    free(p);
}
#undef rz_malloc
#undef rz_free
#define rz_malloc(n) request_malloc(n)
#define rz_free request_free

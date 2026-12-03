/* Disposable runtime profiling only. Counts requested bytes, not allocator overhead. */
#pragma once
#include <assert.h>
#include <stdint.h>
#include <inttypes.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#define FIELDS(X) X(malloc_calls) X(malloc_requested_bytes) X(free_calls) X(free_requested_bytes) \
 X(realloc_calls) X(realloc_old_bytes) X(realloc_new_bytes) X(live_requested_bytes) X(peak_requested_bytes) \
 X(pointer_inc) X(pointer_dec) X(box_inc_calls) X(box_dec_calls) X(parent_zero_writes) X(direct_shared_dec) \
 X(pap_inc) X(pap_dec) X(pap_alloc) X(pap_free) X(pap_bytes) X(advances) \
 X(callback1_hits) X(callback1_fallbacks) X(callback2_hits) X(callback2_fallbacks) X(ho_forward)
#define DECLARE(x) uint64_t x;
static struct { FIELDS(DECLARE) } dp;
#undef DECLARE
/* Align every payload; never change the production object layout. */
typedef union { max_align_t align; size_t bytes; } dp_prefix;
static void dp_add(size_t n) {
    dp.live_requested_bytes += n;
    if (dp.live_requested_bytes > dp.peak_requested_bytes) dp.peak_requested_bytes = dp.live_requested_bytes;
}
static void dp_sub(size_t n) { assert(dp.live_requested_bytes >= n); dp.live_requested_bytes -= n; }
static void *dp_malloc(size_t n) {
    dp_prefix *p = malloc(sizeof(*p) + n); assert(p); p->bytes = n;
    ++dp.malloc_calls; dp.malloc_requested_bytes += n; dp_add(n); return p+1;
}
static void dp_free(void *p) {
    if (!p) return;
    dp_prefix *m = (dp_prefix *)p - 1; size_t n = m->bytes;
    ++dp.free_calls; dp.free_requested_bytes += n; dp_sub(n); free(m);
}
static void *dp_realloc(void *p, size_t n) {
    if (!p) return dp_malloc(n);
    dp_prefix *m = (dp_prefix *)p-1; size_t old = m->bytes;
    m = realloc(m, sizeof(*m)+n); assert(m); m->bytes=n;
    ++dp.realloc_calls; dp.realloc_old_bytes += old; dp.realloc_new_bytes += n;
    dp_sub(old); dp_add(n); return m+1;
}
static void dp_print(void) {
    printf("{\"counts\":{\"rc_mutations\":%" PRIu64, dp.pointer_inc+dp.pointer_dec+dp.parent_zero_writes);
#define PRINT(x) printf(",\"" #x "\":%" PRIu64, dp.x);
    FIELDS(PRINT)
#undef PRINT
    printf("}}");
}

/* Included by the disposable allocation.h. No runtime layout changes. */
#pragma once
#include <assert.h>
#include <inttypes.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

enum dp_kind { DP_OTHER, DP_CTOR, DP_PAP, DP_STRING, DP_SIGNAL, DP_KINDS };
static const char *dp_kind_names[] = {"other", "ctor", "pap", "string", "signal"};

#define DP_FIELDS(X) \
    X(advances) X(boxed_results) X(stage_results) X(stage_return_ctor) X(stage_return_reuse) \
    X(stage_payload_pointer_transfers) X(signal_creations) X(signal_fresh) X(signal_reused) \
    X(signal_reset_unique) X(signal_reset_shared) X(object_reset_unique) X(object_reset_shared) X(object_reused) \
    X(pointer_inc) X(pointer_dec) X(signal_frees) \
    X(ret_ctor_creations) X(ret_reuse_creations) X(ret_reuse_fresh) \
    X(result_unique) X(result_immediate_free) X(result_created_here) X(result_created_here_unique) \
    X(result_fresh_unique) X(result_reused_unique) \
    X(result_return_ctor_fresh_unique) X(result_return_reuse_fresh_unique) \
    X(result_return_reuse_recycled_unique) X(result_other_fresh_unique) \
    X(result_payload_pointer_inc) X(result_payload_pointer_dec)
struct dp_counts {
#define DP_DECLARE(n) uint64_t n;
    DP_FIELDS(DP_DECLARE)
#undef DP_DECLARE
    uint64_t alloc[DP_KINDS], frees[DP_KINDS], alloc_bytes[DP_KINDS], free_bytes[DP_KINDS];
};
static struct dp_counts dp;
static uint64_t dp_serial;
static uint64_t dp_current;
static void *dp_expected_free;

/* Use aligned prefix metadata so address recycling cannot misidentify a result.
   Original allocation kind is retained across reset/reuse. */
typedef union dp_prefix {
    max_align_t align;
    struct {
        size_t bytes;
        enum dp_kind kind;
        uint64_t signal_generation;
        unsigned fresh : 1;
        unsigned return_site : 2; /* 1 = RCtor Signal; 2 = RReuse Signal */
    } m;
} dp_prefix;
static dp_prefix *dp_meta(void *p) { return (dp_prefix *)p - 1; }
static void *dp_alloc(size_t bytes, enum dp_kind kind)
{
    dp_prefix *p = malloc(sizeof(*p) + bytes);
    if (!p) abort();
    *p = (dp_prefix){.m = {.bytes = bytes, .kind = kind}};
    ++dp.alloc[kind];
    dp.alloc_bytes[kind] += bytes;
    return p + 1;
}
static void dp_free(void *p)
{
    if (!p) return;
    if (p == dp_expected_free) {
        ++dp.result_immediate_free;
        dp_expected_free = NULL;
    }
    dp_prefix *m = dp_meta(p);
    ++dp.frees[m->m.kind];
    dp.free_bytes[m->m.kind] += m->m.bytes;
    free(m);
}
/* Treat a realloc request as retiring the old logical allocation and
   acquiring the new one, even when the address stays the same. */
static void *dp_realloc(void *p, size_t bytes)
{
    if (!p) return dp_alloc(bytes, DP_OTHER);
    dp_prefix *old = dp_meta(p);
    enum dp_kind kind = old->m.kind;
    size_t old_bytes = old->m.bytes;
    dp_prefix *m = realloc(old, sizeof(*m) + bytes);
    if (!m) abort();
    m->m.bytes = bytes;
    ++dp.frees[kind];
    dp.free_bytes[kind] += old_bytes;
    ++dp.alloc[kind];
    dp.alloc_bytes[kind] += bytes;
    return m + 1;
}
static void dp_signal_created(void *p, int fresh)
{
    dp_prefix *m = dp_meta(p);
    m->m.signal_generation = dp_current;
    m->m.fresh = fresh;
    m->m.return_site = 0;
    ++dp.signal_creations;
    if (fresh) ++dp.signal_fresh;
    else ++dp.signal_reused;
}
static void dp_mark_return(void *p, unsigned site)
{
    dp_prefix *m = dp_meta(p);
    m->m.return_site = site;
    if (site == 1) ++dp.ret_ctor_creations;
    else {
        ++dp.ret_reuse_creations;
        if (m->m.fresh) ++dp.ret_reuse_fresh;
    }
}
static void dp_advance_begin(void)
{
    assert(dp_current == 0);
    dp_current = ++dp_serial;
    ++dp.advances;
}
static void dp_mark_stage(unsigned site)
{
    assert(dp_current != 0);
    if (site == 1) ++dp.stage_return_ctor;
    else ++dp.stage_return_reuse;
}
static void dp_stage_result(unsigned payload_ptrs)
{
    assert(dp_current != 0);
    ++dp.stage_results;
    dp.stage_payload_pointer_transfers += payload_ptrs;
    dp_current = 0;
}
static void dp_result(void *p, int unique, unsigned payload_ptrs)
{
    assert(dp_current != 0);
    ++dp.boxed_results;
    dp_prefix *m = dp_meta(p);
    dp.result_payload_pointer_inc += payload_ptrs;
    if (unique) {
        assert(dp_expected_free == NULL);
        dp_expected_free = p;
        ++dp.result_unique;
        dp.result_payload_pointer_dec += payload_ptrs;
    }
    if (m->m.signal_generation == dp_current) {
        ++dp.result_created_here;
        if (unique) {
            ++dp.result_created_here_unique;
            if (m->m.fresh) {
                ++dp.result_fresh_unique;
                if (m->m.return_site == 1) ++dp.result_return_ctor_fresh_unique;
                else if (m->m.return_site == 2) ++dp.result_return_reuse_fresh_unique;
                else ++dp.result_other_fresh_unique;
            } else {
                ++dp.result_reused_unique;
                if (m->m.return_site == 2) ++dp.result_return_reuse_recycled_unique;
            }
        }
    }
    dp_current = 0;
}
static void dp_print(void)
{
    assert(dp_current == 0 && dp_expected_free == NULL);
    printf("{\"counts\":{");
#define DP_PRINT(n) printf("\"" #n "\":%" PRIu64 ",", dp.n);
    DP_FIELDS(DP_PRINT)
#undef DP_PRINT
    printf("\"allocations\":{");
    for (unsigned i = 0; i < DP_KINDS; ++i)
        printf("%s\"%s\":{\"alloc\":%" PRIu64 ",\"free\":%" PRIu64
               ",\"alloc_bytes\":%" PRIu64 ",\"free_bytes\":%" PRIu64 "}",
               i ? "," : "", dp_kind_names[i], dp.alloc[i], dp.frees[i], dp.alloc_bytes[i], dp.free_bytes[i]);
    printf("}}}");
}

#pragma once

#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

#include <assert.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

#define main corpus_generated_main
#include "model.c"
#undef main

/* The host owns its explicit refs. Runtime console registrations own theirs. */
static inline void corpus_begin(void)
{
    rz_init_rizzo();
}

static inline void corpus_snapshot(const char *name)
{
#ifdef DP_PROFILE
    /* Snapshot names are nonempty ASCII identifiers (hyphens allowed). */
    assert(*name);
    for (const char *p = name; *p; ++p)
        assert((*p >= 'a' && *p <= 'z') || (*p >= 'A' && *p <= 'Z') ||
               (*p >= '0' && *p <= '9') || *p == '_' || *p == '-');
    printf("@resource {\"name\":\"%s\",\"signals\":%zu", name, rz_heap_size);
#ifdef RZ_HEAP_STATS
    printf(",\"live_edges\":%" PRIu64
           ",\"edge_links\":%" PRIu64 ",\"edge_unlinks\":%" PRIu64,
           rz_heap_stats.live_edges, rz_heap_stats.edge_links, rz_heap_stats.edge_unlinks);
#ifdef RZ_HEAP_CHANNEL_HEADS
    printf(",\"live_wait_heads\":%" PRIu64
           ",\"destination_attempts\":%" PRIu64 ",\"destination_hits\":%" PRIu64,
           rz_heap_stats.live_wait_heads, rz_heap_stats.destination_attempts,
           rz_heap_stats.destination_hits);
#endif
#endif
    printf(",\"configuration\":{\"scheduler\":%d", RZ_HEAP_SCHEDULER);
#ifdef RZ_HEAP_DESTINATION
    printf(",\"destination\":%d,\"defer_blocks\":%d,\"stable_tail\":%d,"
           "\"channel_heads\":%d,\"ho\":%d",
           RZ_HEAP_DESTINATION, RZ_HEAP_DEFER_BLOCKS, RZ_HEAP_STABLE_TAIL,
           RZ_HEAP_CHANNEL_HEADS, RZ_HEAP_DESTINATION_HO);
#endif
    printf("},\"profile\":");
    dp_print();
    puts("}");
#else
    (void)name;
#endif
}

static inline void corpus_end(void)
{
    assert(rz_global_port_output_signals->count == 0);
    for (size_t i = 0; i < rz_global_output_signals->count; ++i)
        rz_refcount_dec((rz_object_t *)rz_global_output_signals->signals[i]);
    assert(rz_heap_size == 0);
#ifdef RZ_HEAP_STATS
    assert(rz_heap_stats.live_edges == 0);
    assert(rz_heap_stats.edge_links == rz_heap_stats.edge_unlinks);
#ifdef RZ_HEAP_CHANNEL_HEADS
    assert(rz_heap_stats.live_wait_heads == 0);
#endif
#endif
    /* Capture the edge counts before heap_init clears scheduler statistics. */
    corpus_snapshot("released");
    rz_heap_init();
#ifdef DP_PROFILE
    dp_free(rz_global_output_signals);
    dp_free(rz_global_port_output_signals);
#else
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
#endif
    rz_global_output_signals = NULL;
    rz_global_port_output_signals = NULL;
    corpus_snapshot("teardown");
#ifdef DP_PROFILE
    assert(dp.live_requested_bytes == 0);
    assert(dp.malloc_calls == dp.free_calls);
    assert(dp.malloc_requested_bytes + dp.realloc_new_bytes ==
           dp.free_requested_bytes + dp.realloc_old_bytes);
    assert(dp.pap_alloc == dp.pap_free);
#endif
}

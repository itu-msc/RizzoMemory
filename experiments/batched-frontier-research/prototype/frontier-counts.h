#pragma once
#include <stdint.h>

/* Optional one-translation-unit counter storage. Use -include with this file.
   Nothing is exported or added to rz_heap_stats. */
static struct
{
    uint64_t shortcut_tests;
    uint64_t activation_gate_tests, activation_neighbor_tests, activation_deferred_blocks;
    uint64_t activation_interval_flushes, activation_interval_range_repairs;
    uint64_t activation_interval_list_visits, activation_interval_rank_steps;
    uint64_t activation_interval_checks, activation_interval_visits;
} rz_heap_frontier_counts;

#define RZ_HEAP_FRONTIER_COUNT(field) (++rz_heap_frontier_counts.field)

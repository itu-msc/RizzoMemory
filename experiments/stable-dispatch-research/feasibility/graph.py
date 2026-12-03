#!/usr/bin/env python3
"""Extend the historical graph probe with index identity and truthful work counters."""
from pathlib import Path
import sys

p, out = map(Path, sys.argv[1:])
s = p.read_text()
def replace(old, new):
    global s
    assert s.count(old) == 1, old
    s = s.replace(old, new, 1)

replace('static uintptr_t roots[MAX_ROWS][4];', '''static uintptr_t roots[MAX_ROWS][4];
#if RZ_HEAP_SCHEDULER >= 3
static uintptr_t edges[MAX_ROWS];
#endif''')
replace('''        if (capture) memcpy(roots[i], now, sizeof(now));''', '''#if RZ_HEAP_SCHEDULER >= 3
        if (rz_heap_index_available) {
            rz_heap_edge_t *edge = owner->subscriptions;
            assert(edge != NULL && edge->owner == owner && edge->next_subscription == NULL);
            assert(edge->trigger.mask == RZ_DEP_TAIL && edge->trigger.key.source == global);
            assert(edge->target_link != NULL && *edge->target_link == edge);
            if (capture) edges[i] = (uintptr_t)edge;
            else assert(edges[i] == (uintptr_t)edge);
        }
#endif
        if (capture) memcpy(roots[i], now, sizeof(now));''')
replace('''                uint64_t before = formulas[COUNT_D];''', '''                uint64_t before = formulas[COUNT_D];
                __typeof__(rz_heap_stats) stats_before = rz_heap_stats;''')
replace('''                check_graph(rows, false, RZ_HEAP_TAIL_REPLACEMENT);''', '''                check_graph(rows, false, RZ_HEAP_TAIL_REPLACEMENT);
#define CHANGE(field) (rz_heap_stats.field - stats_before.field)
                printf("event rows=%d life=%d edit=%zu effective=%d", rows, life, j, effective);
#define PRINT(field) printf(" " #field "=%" PRIu64, CHANGE(field))
                PRINT(destination_attempts); PRINT(destination_hits);
                PRINT(delta_attempts); PRINT(delta_refreshes); PRINT(delta_stable_hits);
                PRINT(stable_tail_checks); PRINT(stable_tail_skips); PRINT(stable_tail_nodes);
                PRINT(edge_links); PRINT(edge_unlinks); PRINT(enqueues); PRINT(fallbacks);
                PRINT(candidate_visits); PRINT(scan_visits); PRINT(dependent_edge_visits);
                PRINT(delta_nodes); PRINT(delta_refresh_trigger_adds); PRINT(delta_refresh_trigger_removes);
#if RZ_TEST_DIRECT
                assert(CHANGE(retained_direct_publications) == (uint64_t)(rows * effective));
#if RZ_HEAP_SCHEDULER >= 3
                assert(CHANGE(retained_refresh_skips) == (uint64_t)(rows * effective));
                assert(CHANGE(retained_survivor_skips) == (uint64_t)(rows * effective));
#else
                assert(CHANGE(retained_refresh_skips) == 0 && CHANGE(retained_survivor_skips) == 0);
#endif
                PRINT(retained_direct_publications); PRINT(retained_refresh_skips); PRINT(retained_survivor_skips);
#endif
                printf("\\n");
#undef PRINT
#undef CHANGE''')
out.write_text(s)

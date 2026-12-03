# Scheduler counts after scalar continuation retention

Research at `74ca09f9fbe24142d98cb51e60cf419164fb0581`. No product changes, elapsed-time samples or commits. The counted builds use the actual B generated workbook and B runtime in `/tmp/rizzo-tail-overhead.agnsXw/ready-f1-b`. The scan B archive has identical generated C, runtime headers, host and workbook frontend. Both contain scalar continuations, shared root inspection, fused delay and retained scalar tails.

## Build and verification

| Mode | Scheduler | Destination | Defer blocks | Stable tail | Channel heads | HO destination | Delay fusion | Tail replacement |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| ready4 | 4 | 1 | 1 | 2 | 0 | 1 | 1 | 1 |
| delta | 3 | 1 | 0 | 2 | 0 | 0 | 1 | 1 |
| scan | 0 | 1 | 0 | 0 | 0 | 0 | 1 | 1 |

Ready and scan use the earlier B flags, verified against their mode metadata (4/11 and 0/1). Delta uses the earlier lean-delta profile (3/9) from [baseline](../../spreadsheet-dense-followup/baseline/README.md), with the same B fusion and retention settings. The HO policy header selects HO destination only for ready4. The new delta build is not an earlier measured binary.

```sh
D=experiments/stable-dispatch-research/counts
A=/tmp/rizzo-tail-overhead.agnsXw
S=$(mktemp -d /tmp/rizzo-stable-counts.XXXXXX)
rmdir "$S"
python3 "$D/prepare.py" "$A" "$S"
node "$D/replay.mjs" "$S" "$A" > "$S/results.json"
```

The build copies inputs into scratch and inserts counters in the runtime. It does not edit generated C, the workbook host or the oracle. Both native and Emscripten builds compile at -O2. The native wrapper emits effective action counts, counter snapshots and every workbook cell as an Int32 word. The Wasm wrapper exports the same counters. The replay compares full cell arrays, effective action counts, Wasm projection publication and every non-byte counter delta with the independent oracle and native counterpart. It checks each of the five ordinary traces at 128 and 1,280 rows, both as original batches and individual actions. It also checks reset batches, disposal and indexed root tick acceptance. It compares ready4 and scan against all earlier B counted per-batch visit and formula records. The checks use no timing API. All three modes passed 970 replay events, 24 reset batches and 20 workbook lifetimes per target. All report the established oracle SHA-256 `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Every native/Wasm per-event non-byte count signature matches exactly. Byte quantities differ with pointer widths and are retained in the raw data.

See [manifest](manifest.json) for exact compiler arguments, source and binary SHA-256, compiler versions and prior evidence hashes; [verification log](verification.log); [raw counts](counts.json.gz) for every event, initial state, totals and disposal in both targets. The input counted C hash is `2ef19587ab158dd9b99535c797396a78d90ef07e9dff49e09dbeb18d075d2bc1`; the B heap header hash is `88ccbd5e4e21d3e953c031d48508cd57f4a22ad2eeee087ca7fd31641f56b91c`. Scratch path is recorded in [scratch-path.txt](scratch-path.txt). The generated workbook is the one evaluated in [B feasibility](../../tail-retention-overhead/feasibility/README.md).

## Exact dense work per effective global write

Each size has 13 effective global writes in 12 batches. One batch changes the global and restores it. It still performs two complete updates. Within a size, all 13 individual updates have identical counter deltas. Each table entry is per update, so the replay total is 13 times the entry. A dash means that mode does not use the operation.

| Count | 128 ready4 | 128 delta | 128 scan | 1,280 ready4 | 1,280 delta | 1,280 scan |
|---|---:|---:|---:|---:|---:|---:|
| Channel seed calls | 1 | 1 | 0 | 1 | 1 | 0 |
| WAIT bucket edge visits | 1 | 1 | 0 | 2 | 2 | 0 |
| Dependent edge visits | 128 | 128 | 0 | 1,280 | 1,280 | 0 |
| Notification calls | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Empty notification lists | 128 | 128 | 0 | 1,280 | 1,280 | 0 |
| First-source notification edges | 128 | 128 | 0 | 1,280 | 1,280 | 0 |
| Notification order and mask tests, each | 128 | 128 | 0 | 1,280 | 1,280 | 0 |
| Ready block order steps | 1,041 | 0 | 0 | 18,679 | 0 | 0 |
| Ready block rank pairs | 122 | 0 | 0 | 1,274 | 0 | 0 |
| Queue order comparisons | 0 | 1,756 | 0 | 0 | 30,373 | 0 |
| Queue moves | 0 | 1,427 | 0 | 0 | 22,809 | 0 |
| Enqueue attempts / successful enqueues, each | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Candidate pops | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Ready bit clears / delta queue removes | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Ready tree steps | 352 | 0 | 0 | 5,744 | 0 | 0 |
| Ready block activations / deactivations, each | 39 | 0 | 0 | 375 | 0 | 0 |
| Root tick checks | 129 | 129 | 897 | 1,281 | 1,281 | 8,961 |
| Rejected root ticks | 0 | 0 | 768 | 0 | 0 | 7,680 |
| Recursive tick nodes | 258 | 258 | 2,306 | 2,562 | 2,562 | 23,042 |
| Root fusion inspections | 129 | 129 | 129 | 1,281 | 1,281 | 1,281 |
| Shared target lookups | 129 | 129 | 129 | 1,281 | 1,281 | 1,281 |
| Retention inspections / hits, each | 128 | 128 | 128 | 1,280 | 1,280 | 1,280 |
| Ordinary delay fusion hits | 1 | 1 | 1 | 1 | 1 | 1 |
| Generic Later advance nodes | 1 | 1 | 1 | 1 | 1 | 1 |
| Destination attempts / hits, each | 129 | 129 | 129 | 1,281 | 1,281 | 1,281 |
| Singleton refresh checks / stable matches, each | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Singleton refresh Later nodes | 258 | 258 | 0 | 2,562 | 2,562 | 0 |
| Singleton trigger comparisons | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Survivor attachment passes | 129 | 129 | 0 | 1,281 | 1,281 | 0 |
| Actual survivor attachments during advance | 0 | 0 | 0 | 0 | 0 | 0 |
| D formula evaluations | 128 | 128 | 128 | 1,280 | 1,280 | 1,280 |

No mode has an order rejection, WATCH eligibility test, edge churn, fallback, relabel, block move, general clock collector node or other formula evaluation on dense. In indexed modes every root tick sees one APP and its WAIT or TAIL. At 1,280 rows that is 1,281 APPs, one WAIT and 1,280 TAILs. Scan additionally visits 7,680 unrelated signals. Its recursive tick counts are 8,961 APP, 3,841 WAIT, 7,680 TAIL, 2,560 SYNC. The single generic advance node is the channel WAIT under the ordinarily fused global continuation. All D calls go directly through the retained formula. The retention optimization has removed the generic delay dispatch and tail rebuild from D, but has not removed root inspection, tick traversal, singleton refresh or notification.

The ready order counter includes one entry per `rz_heap_block_before` call and one per visited rank ancestor. At 1,280 rows, three notification edges compare slots in the same block, three compare adjacent blocks, and 1,274 require two ranks. Those rank walks account for 17,399 of 18,679 steps. Delta queue comparisons count each actual comparison of two signal orders in priority queue placement; they exclude loop bounds and notification order comparisons. Queue moves count writes to a queue position and its owner position field. Ready tree steps count refresh visits, not instructions. Neither comparisons nor nodes imply elapsed-time shares.

## Controls at 1,280 rows

Totals over the individual-action replay. All modes agree on formula counts and successful root ticks. Attachment changes are host actions, not heap updates.

| Workload | Heap updates | Successful root ticks | Ready4/delta tick nodes | Scan tick nodes | Ready4 order steps | Ready4 tree steps | Delta queue comparisons | Delta queue moves |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Sparse | 60 | 280 | 896 | 1,382,632 | 280 | 1,826 | 280 | 560 |
| Switch | 96 | 224 | 768 | 2,212,160 | 160 | 2,517 | 64 | 320 |
| Churn | 32 | 180 | 552 | 737,868 | 483 | 1,478 | 160 | 340 |
| Diamond | 64 | 320 | 1,024 | 1,474,816 | 320 | 2,052 | 320 | 640 |

The controls have zero first-source notification edges and zero retention hits. Formula totals L/R/J/S/C are 56/56/56/56/0 for sparse, 32/32/32/64/0 for switch, 32/32/32/32/44 for churn and 64/64/64/64/0 for diamond. D is zero. The indexed root checks never reject in these cases. Inner SYNC tick checks remain necessary: 224, 192, 128 and 256 respectively. These are distinct from root checks; recursive tick-node totals include both.

## Source trace and recommendation

The following locations refer to the pinned B archive, not the product runtime at commit 74ca09f.

- `web/.build/spreadsheet-counted.c:71-80,605-610,796-816`: the shared root table recognizes the scalar thunk first and sets the formula pointer. The formula reads two immediate integer arguments and adds them once. The ordinary recurrence would allocate the next Tail/PAP/Delay/App graph.
- `src/runtime/heap.h:404-440,446-491`: B's retained root verifies shape, liveness and uniqueness, verifies the TAIL source has updated in this epoch and has an immediate head, calls the formula and transfers the unchanged tail to the destination. Other thunks use generic delay fusion or ordinary advance.
- `src/runtime/heap.h:592-615,664-709,711-755,761-798`: root tick precedes the inspection. Publication writes the new head/tail and epoch. Indexed modes refresh, notify, attach survivors, then take the next candidate. Scan tests every live node. Generic SYNC advancement at lines 858-886 tests each branch again.
- `src/runtime/heap_index.h:755-849,862-942`: singleton refresh decodes the clock again and compares the existing edge. Notification visits every source edge, tests heap order, then trigger eligibility. Survivor registration is a separate backwards-prefix traversal.
- `src/runtime/heap_index.h:137-195,227-246` and `src/runtime/heap_blocks.h:379-443`: delta queue placement sifts by order label; ready4 compares block ranks, sets/clears ready bits and updates the cached first ready block.

**First choice: restore the first-live-source notification shortcut in ready4.** The first-source test is true for exactly the one global notification and all 1,280 of its dependent edges on every large dense write. Reject self-edges by identity in this case; otherwise preserve the existing block-order test. This removes all 18,679 order steps per large write, or 242,827 per replay, without changing candidate membership or order. It also removes 1,041 steps per small write. The ordinary control edge sets still need the original order test. This is the earlier [first-node recommendation](../../spreadsheet-dense-followup/scheduler/README.md), now confirmed on B. The proof depends on the source being the first linked live node *at notification*, not on which channel fired or where the source was created. Every indexed edge owner must still be live and linked. The first node precedes every other live node. Preserve the original self-edge rejection, WATCH mask test, ready-tree ordering, fallback and detach rules. The candidate queue operations do not change heap order. Re-evaluate the condition each notification rather than caching it across different updates.

**Next experiment: a retained-tail scheduler completion path.** Report a distinct successful retention outcome, not just a successful fusion or destination fill. In modes 3/4, when the unchanged graph is proved by a successful retention guard and the formula certificate guarantees pure immediate evaluation with no allocation, ownership mutation or signal creation, skip the redundant descriptor decode and survivor attachment pass. Keep epoch publication and downstream notification; skip the notification call only when the dependent list is empty. With an available index, an already installed TAIL singleton edge and no deferred insertions, the old edge is still the exact complete descriptor after a retained advance. In particular, no graph object or source is released. The predecessor must not be an unindexed survivor from an earlier transition. Restrict the fast path to healthy indexed candidate processing and assert these invariants in counted/debug builds. Fall back to the full existing postlude otherwise. Do not infer these properties merely from pointer identity, destination fill or the singleton fast path. For this workbook the opportunity is 1,280 refresh checks, 2,560 refresh Later nodes, 1,280 trigger comparisons, 1,280 empty notifications and 1,280 empty survivor passes per large write. The global source still needs its normal refresh, notification and survivor handling. Unlike a terminal-only optimization, the refresh omission is compatible with retained owners that have downstream dependents, provided notification remains ordered and complete.

A further bounded experiment can avoid the redundant root tick only on the same certified retained path: the live guard for the exact APP(TAIL(source)) checks `rz_signal_updated(source)`, which is precisely its recursive tick predicate. Do not move generic fusion or effectful advancement ahead of the ordinary tick. A failed retained preflight must leave state unchanged and use the ordinary tick and advance, including generic SYNC branch tests. Scan needs special care because 7,680 of 8,961 visits reject before graph inspection; a universal preflight would add work there. Up to 2,560 Later-node tests per large indexed write can be removed on retained D. Any broader root-tick omission needs a separate proof of persistent trigger validity until pop, including source retirement, WATCH eligibility, duplicate candidates, heap reuse and scan fallback.

No optimization in this report has been implemented or timed on B. These recommendations need valid-language differential tests including sharing, effect order, selector switching, downstream chains, source retirement and index failure, then count and elapsed-time measurements. None can eliminate the required pure formula evaluations or justify skipping equal-head propagation.

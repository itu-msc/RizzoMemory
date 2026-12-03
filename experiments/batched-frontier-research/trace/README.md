# Count-only batched frontier traces

Base: `8919591`. Instrumentation was applied to the original B counted workbook archive at `90a4ada:experiments/stable-dispatch-research/counts/artifacts.tar.gz`, not the product runtime. The generated C and oracle are unchanged. The pinned archive passed all member hash checks. The build adds a monotonic allocation ID to each block and records operations to stderr. This adds block bytes, so the verification excludes byte quantities. Every other native counter delta matches the original B archive in every replay batch.

All ten size/scenario combinations passed the independent full-cell oracle, effective action checks, reset batches and disposal. There are 344 original host batches in total and 12 reset batches. The independent trace parser validates the actual minimum ready owner at every pop, each mask operation, cached minimum refresh, parent link, in-order tree order, rank work, all tree steps, slot moves and the attempt counts. No elapsed timing was taken. The native count build and all runs have stopped. No C scheduler candidate, product code edit, commit or remote action was made.

## Exact dense topology and sequence

| Per effective write | 128 rows | 1,280 rows |
|---|---:|---:|
| Live signals | 897 | 8,961 |
| Blocks | 38 | 374 |
| Blocks with 24 slots | 37 | 373 |
| Final block slots | 9 | 9 |
| AVL height (nodes) | 6 | 9 |
| Root ID | 16 | 128 |
| Order steps | 1,041 | 18,679 |
| Order comparison entries | 128 | 1,280 |
| Same/adjacent block comparisons | 6 | 6 |
| Distant rank pairs | 122 | 1,274 |
| Rank ancestor steps | 913 | 17,399 |
| Ready-tree steps | 352 | 5,744 |
| Activation refresh steps | 176 | 2,872 |
| Deactivation refresh steps | 176 | 2,872 |
| Seed activation/deactivation refresh steps each | 5 | 8 |
| Notification activation / subsequent drain refresh steps each | 171 | 2,864 |
| Activation/deactivation transitions each | 39 | 375 |
| Successful enqueues / pops each | 129 | 1,281 |
| Block structural mutations / moves | 0 | 0 |

The order and ready-tree counters measure different work. Order accounts for 74.7% and 76.5% of their respective sums. These are count shares, not elapsed cost shares.

Block IDs are the actual allocation sequence. In these workbooks they coincide with in-order ranks starting at 1. The complete parent, left and right arrays are in the initial `S/N/Z` snapshot of every trace. All 13 effective dense writes are identical at each size, including two writes in the eighth host batch. The sequence is:

1. Seed block 1, slot 0. Pop it and clear its bit.
2. The global source notifies dependents in strictly descending heap order. Activate blocks 38 through 1 or 374 through 1. Within each block the dependent slots also arrive in descending order.
3. All blocks have pending bits before the first dependent pops. Pop blocks in ascending order, lowest bit first. Every dependent notification is empty.
4. After the last dependent pop all masks and cached minima are empty.

The first dependent mask in block 1 is `00204080`, slots 7, 14 and 21. The last block mask is `00000102`, slots 1 and 8. The 128-row mask population distribution is 22 blocks with 3 marks, 15 with 4, and 1 with 2. The 1,280-row distribution is 214 with 3, 159 with 4, and 1 with 2. The complete masks, activation/deactivation IDs and pop sequence for a representative write are in `analysis.json.gz`. The exact full replay and reset are in the corresponding trace.

All nonempty dense notifications originate at the first live source, not merely the first indexed block. The previously proposed first-source shortcut would remove every order step on these writes, leaving 4,576 and 74,672 tree steps over the 13-write replay, plus enqueue, dequeue, notification and evaluation work. The union of ancestor paths for the notification is the entire 38- or 374-node tree. The existing notification refresh visits each path repeatedly because the dependent list proceeds in reverse order. Likewise, draining the ready blocks visits the entire union repeatedly. A batched algorithm must account for its own dirty-marking, repair, successor and sparse gating work. The union size alone is not the cost of a candidate.

## Sparse controls and mutations

Totals over each original host replay, not reset.

| Rows / workload | Heap updates | Pops | Order steps | Tree steps | Activations | Slot moves |
|---|---:|---:|---:|---:|---:|---:|
| 128 sparse | 60 | 280 | 280 | 1,042 | 119 | 0 |
| 128 switch | 96 | 224 | 160 | 1,401 | 160 | 0 |
| 128 churn | 32 | 178 | 284 | 890 | 87 | 21 |
| 128 diamond | 64 | 320 | 320 | 1,052 | 134 | 0 |
| 1,280 sparse | 60 | 280 | 280 | 1,826 | 119 | 0 |
| 1,280 switch | 96 | 224 | 160 | 2,517 | 166 | 0 |
| 1,280 churn | 32 | 180 | 483 | 1,478 | 87 | 54 |
| 1,280 diamond | 64 | 320 | 320 | 2,052 | 132 | 0 |

All these controls have zero first-live-source notification edges. Each size has the same initial topology as its dense replay. There are no split, merge or redistribution mutations in any of the ten original replays. Churn changes slots during host attachment actions; trace I/D records preserve the affected block and slot. Setup and disposal are checked by counters and the full-cell oracle, but not traced operation by operation. The source archive has hooks for splits, merges, redistribution, rotations and clears; those paths have no new coverage from these fixtures.

## Trace contract and exact notification reconstruction

The gzip text records encode decimal IDs and indices. All masks are 32-bit hexadecimal. IDs are lifetime-specific; zero means null. Slots are zero-based.

| Tag | Fields and interpretation |
|---|---|
| S, N, Z | Snapshot beginning with root ID; N records `id count mask parent left right first_ready` in linked order; Z ends the snapshot. |
| K | Initial absolute counters. |
| B | Host batch size. |
| U, V | Host action `index code row value` and effective boolean result. |
| H, J | Heap update ordinal and end absolute counters. |
| Q | Host batch end absolute counters. |
| O | Order comparison `source_id source_slot target_id target_slot`. One per dependent edge visit. |
| E, C | Successful enqueue or clear `id slot old_mask new_mask`. Duplicate enqueue attempts do not emit E. |
| P | Candidate pop `id slot`, immediately before C. |
| R | Ready refresh visit `id old_first_ready new_first_ready`, including an early stop when equal. |
| T | Structural AVL refresh `id parent left right first_ready`. |
| A, F | Block allocation / free ID. |
| I, D | Slot insertion / removal `id slot new_count new_mask`. |
| M | Boundary movement `left_id right_id left_count left_mask right_count right_mask`. |
| X | Clear `id old_mask`. |

K/J/Q counters in order: order steps, tree steps, activations, deactivations, splits, merges, redistributions, slot moves.

The original runtime calls `rz_heap_block_before` only from `rz_heap_notify` (archived heap_index.h). The indexed pop calls `rz_heap_advance_current`; on acceptance exactly one notification follows refresh and precedes survivor attachment (archived heap.h). Every P has one accepted root tick and one notification in these traces; there are no fallback or rejected root ticks. Each group of O records following P and preceding the next P or J belongs to that P source. The parser confirms source block and slot identity. The H-to-first-P E records are the complete seed attempts, including the possibility of zero attempts for a miss. Per batch, their number equals total enqueue attempts minus O records. All O records pass the order and trigger eligibility tests: zero rejects and WATCH tests, O count equals mask-test count and dependent edge visits. Therefore each O represents an enqueue attempt even if E is absent. A P with no O has no notification edge attempts. The per-edge raw trigger mask numeric value and exact notification function entry and exit were not logged. The reconstructed attempt groups are exact for these fixtures, not a general trace contract for a changed runtime.

First-live-source classification is checked against the measured `notify_first_source` and `notify_first_source_edges` per batch. In these fixtures it agrees with P/O source equal to the first indexed block's slot 0. This does not establish the equivalence in a general context with deferred unindexed predecessors. The recorded counters have zero survivor attachments. No model may substitute first indexed for first live without the required predicate in an actual implementation.

## Earlier local evidence

All references are local Git objects. `37440a9:web/bench/spreadsheet-scheduler.md` states the canonical list and suffix invariant for order-sensitive head reads. Its 1,280-row sparse, dense, switch, churn and diamond cases have 280, 16,653, 224, 180 and 320 candidate visits. The adaptive mode records 13 fallbacks on dense and 14,573 enqueues, with the same 116,493 scan visits as scanning outright. This is the older candidate implementation, not B.

The raw counts at `e11df91:experiments/ready-blocks/results.json` (runtime `ed5573c`) are extracted in `historical-counts.txt`. Key adverse controls:

- With fixed 8 active signals and 100,000 dormant, 256 events give 2,048 pops, 1,792 order steps and 40,960 ready-tree steps (2,048 activations). Scan gives 25,602,048 visits. There are no block splits or merges in the measurement phase. For zero dormant signals the same 2,048 pops take 4,096 ready-tree steps. A long chain can empty and reactivate the same block on each pop.
- Clustered and scattered each give 32,768 pops. Clustered gives 1,536 activations and 19,968 tree steps; scattered gives 32,768 activations and 536,064 tree steps. A sparse gate must not replace a scattered event with a full-heap visit.
- Native large dense, 8,192 waiters per event, gives 524,288 pops with 21,888 activations and 266,880 tree steps, no order steps. It is direct channel seeding rather than source fan-out.
- Same-gap has 5,030 pops in either indexed mode. Delta relabels 52 times and visits 5,242,120 signals for relabels. Ready4 has zero relabels, 105 splits, 4 merges, 108,798 slot moves and 11,661 tree steps. Grow-shrink has 151 splits and 150 merges. The earlier C probe separately tests redistribution while ready bits are pending. None of these structural counts is from the new B trace.
- Earlier 1,280-row workbook dense (`e11df91:experiments/ready-blocks/README.md`) has 242,827 order steps and 74,672 tree steps, but 382,980 slot moves, unlike B. The accumulated deferred block and tail-retention work has removed the transient structural cost on B.

The adaptive report at `924906e:experiments/adaptive-scheduler/README.md` states that no budget reliably beats the best static scheduler and that a seed may have just one waiter before a large transitive fan-out. Its count/verification reports confirm that results depend on graph shape and index maintenance. A full scan or adaptive scan policy is not the proposed local ready-tree work reduction.

The stable dispatch report at `90a4ada:experiments/stable-dispatch-research/counts/README.md` distinguishes rank work, ready refresh, generic tick and dispatch, formula work and index refresh. It identifies all dense first-source edges and proposes the first-source shortcut. Its separate direct-publication experiment was not integrated. This trace reuses its original B archive, not that prototype. The earlier Lean file at `e11df91:experiments/ready-blocks/ReadyBlocks.lean` proves `first_eq_flat`, `first_move_boundary` and `first_is_queue_pop` for abstract matching order and marks. It does not prove the C AVL implementation or a stale-cache interval. No separate frontier proof is present at the named local heads inspected at trace collection.

## Reproduction and artifacts

- `source-and-binary.tar.gz`: exact modified count-only runtime, generated C, host, native driver, oracle and executable. Member SHA-256 in `source-and-binary.members.sha256`.
- `instrument.py`, `commands.txt`, `provenance.txt`: exact instrumentation, build and input provenance. Source and raw count archive hashes identify the pinned prior Git objects.
- `replay.mjs`, `verification.log`, `counts.json.gz`: per-batch oracle and counted verification, including reset and disposal.
- `*.input.txt`, `*.trace.gz`: exact original replay plus resets for each case.
- `analyze.py`, `analysis.json.gz`, `replay-analysis.log`: independent replay checks and dense representative summary.
- `SHA256SUMS`: archive and evidence file hashes.

The instrumentation source has no elapsed timing calls. The instrumented executable is not a performance measurement or a product candidate.

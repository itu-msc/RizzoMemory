# Batched ready frontier model

The model reproduces the eager scheduler's ordered AVL block operations and all 10 collected workbook traces. The pending-mask notification batch reduces rank work on synthetic non-first-source fanout. It does not reduce work on the recorded dense notifications after the first-live-source shortcut. Contiguous activation repair and drain repair are stronger candidates for the recorded dense workload. Test them independently if work proceeds beyond this model.

This experiment counts operations. It makes no elapsed-time claim and changes no runtime or product code.

## Models

`frontier.py` implements the block capacity, split, redistribution, merge, slot shifts, AVL link/unlink/rotations, subtree ranks, adjacent-block order tests, first-ready propagation with early exit, and eager pop of the first set bit from `src/runtime/heap_blocks.h`. The default capacity is 32. Capacity 4 forces more structural changes in small tests.

- **eager.** Compare every dependency owner by block/slot, adjacency or two AVL ranks. Enqueue and dequeue update the summaries immediately.
- **shortcut.** When the source is the first linked live signal, compare identity instead of doing an order test. Otherwise use eager order. A deferred survivor before the source prevents the shortcut, even if the survivor has no block.
- **batch.** Start with shortcut. For non-first sources, do ordinary eager work until cumulative actual rank parent hops reach 2B, where B is the number of live blocks. On the next edge, switch to a separate pending bit mask per block. Eligible owners are marked without testing order, except WATCH-only owners before the first qualifying lazy head read. Skip bits already ready or already marked. At the end, if any bits were marked, walk the block list once. Reject pending bits in prior blocks and at or before the source slot, OR later bits into ready, clear pending, and rebuild first-ready in postorder once.
- **activation.** Start with shortcut and eager first `max(4, root.height)` actual block activations per nonempty seed/notification. On further zero-to-nonzero transitions, mark the block and ancestors until the first already-marked node. Repair the marked union in postorder at loop exit. The dirty set in Python represents hypothetical per-block flags, not a hash table in a proposed C implementation.
- **interval.** Same activation gate, but defer only a contiguous interval of newly activated blocks. Extend the interval on either side for an adjacent zero-to-nonzero transition. Flush on a nonadjacent transition before publishing its bit, then start a new interval. At the loop exit, flush the final interval. For at most two blocks, use ordinary eager propagation. For longer runs, compute endpoint ranks and repair the affected subtree union in postorder using subtree counts. No per-block dirty field or intervening gap scan.
- **drain.** Start with shortcut. Arm after a seed or notification causes at least `max(4, root.height)` real activations. On an armed pop that empties a block, defer the summary update only if its immediate successor is ready. Cache that ready successor. Subsequent pops still remove the lowest bit of the earliest ready block. Record contiguous emptied blocks. Flush on a gap or at the end of a run, before any insertion, removal, immediate enqueue, nonempty notification, seed, clear or release. A barrier disarms the mode. Flush short intervals eagerly and longer ones with the same rank-pruned repair as interval activation.
- **interval_drain.** Combine the two interval models. Neither changes the other model's gate.

The batch starts after two block passes' worth of observed rank hops, not a threshold chosen from timings. The rank budget is a sunk-cost heuristic, not a bound on work saved in the remaining suffix. It can switch just before the end of a notification. The activation/drain gate uses the tree height as a lower bound on a substantial run, with a minimum of four blocks. The two-block eager repair bypass avoids endpoint ranks on short intervals. None of these thresholds is tuned to elapsed time.

The trace baseline uses the actual block topology, rather than building a balanced tree from a signal count. The synthetic baseline runs the actual modeled split policy while inserting at the tail.

## Correctness argument

All batch/activation modes require a notification (or a seed for activation) to have stable block layout, source head, and subscriptions. That matches the no-callback, enqueue-only loop in `src/runtime/heap_index.h`. A TAIL bit always qualifies; a WATCH-only bit qualifies if the head is SOME. A combined TAIL/WATCH mask qualifies even if the head is not SOME. The model preserves the lazy tag read in C. Until the first WATCH-only owner has passed the ordinary order test, such edges still use eager order even in the pending suffix. Only then may the model read and cache SOME; this prevents a head read on an earlier-only WATCH when the head has a non-Option representation. Combined TAIL/WATCH needs no tag read.

For pending-mask batching, eligible suffix edges produce a set of owners. No scheduler action observes it until commit. The block list and slot numbers still encode source order. Intersecting that set with strictly later slots gives the same union as individual successful eager enqueue calls. Existing ready bits never get removed by commit, repeated owner bits are idempotent, and the postorder rebuild yields the exact same first-ready summaries. The original eager first-ready pop is unchanged. Pending bits are zero at every notification boundary.

For activation, ready masks are authoritative even while cached summaries are dirty. The dirty union is exactly the changed blocks' ancestor closure. Postorder repairs children before parents. For interval activation, the set of changed blocks is contiguous; every ancestor of a changed block has a subtree rank interval intersecting that interval. Recompute such nodes in postorder and leave disjoint subtrees alone. Gaps flush before the new bit changes. No selection or mutation uses a stale summary inside the seed or notification.

For drain, a nonempty current block is the earliest ready block, even while summaries point to emptied prefix blocks. When the current block empties, an adjacent nonempty successor is necessarily the next earliest ready block. Otherwise flush before another root selection. No skipped gap scan is needed. The dirty interval contains exactly the consecutive emptied blocks, whose ready masks are zero. The tree topology and ranks do not depend on readiness. Every ancestor of the dirty interval has an intersecting subtree interval, so the same postorder repair restores all stale summaries. A mutation barrier repairs stale summaries before changing block identities or readiness out of normal pop order. In particular a newly enqueued bit in an emptied block, or an earlier owner during advance, cannot be skipped by the cached successor.

These arguments address the abstract frontier contract. The model is not a proof of valid-program runtime ownership, allocator behavior, C layout, or compiler output.

## Verification

`check.py` compares every primitive operation against an independent live-list scan and ready set. It compares the exact selected signal, not just sets or final counts. It checks block masks, list/tree order, parent links, subtree sizes, AVL heights and cached summaries after each small/adversarial operation. During dirty drain it also checks the clean subtree summaries, contiguous dirty interval, and exact cached next-ready block.

- 72,944 exhaustive cases cover all masks, ready subsets, source positions and watch heads for up to four signals, with reversed edge order and duplicates. The multiple-block extension permutes five selected owners across eight signals and three source positions.
- Twelve deterministic random seeds run 900 adversarial actions each. Across them, the oracle verifies 4,070 insertions, 2,227 removals, 2,442 deferred survivors, 3,192 notifications, 1,104 immediate enqueues, 1,075 seeds, 4,434 pops and 1,072 clear/fallback operations. Counts include initialization and drain operations. The traces exercise 922 splits, 1,833 pending-mask commits, 147 deferred-drain blocks and 46 long interval repairs.
- Directed tests force redistribution and merge with ready bits present, and verify no head read for earlier-only WATCH owners after entering the batched suffix. They also interrupt a live dirty drain with an insertion, removal, immediate enqueue, nonempty notification, clear, release and ordinary continuation. These tests explicitly cover the cases a random trace did not reach.
- Four independent multi-epoch scheduler lifecycles compare actual advancing signals and final live graph with a naive ordered scan of current clocks, without consulting the candidate ready state. They use selector rewires, earlier-source retirement, deferred insertions, WATCH/SOME, stale candidate tick guards, forced epoch wrap/reset, and permanent mid-update fallback. They compare 296, 373, 338 and 390 advances respectively.
- The 65 synthetic count cases cover first/non-first sources, ordered and shuffled fanout, a mixture of earlier/self/filtered owners, duplicates, gapped owners, and fanout sweeps.

`replay.py` consumes the independently collected compressed workbook traces. The trace worker verified all logged O edges are eligible and that seed attempts exactly match the initial E records. It also verified true first-live source classification for nonempty notifications on these recordings. The replay uses those properties only for these files. It reconstructs seed calls from E, notifications from O groups, structural insert/remove from I/D, and compares every recorded P and following C mask. At every J and Q it reproduces all eight cumulative eager counters after subtracting the initial K snapshot. Each final update verifies all models have empty queues and valid AVL summaries. The replay does not infer callback inputs or re-execute formulas. No structural split/merge/redistribution or fallback occurred in these recordings, so the directed/synthetic tests cover these separately.

## Workbook counts

The two dense traces each have 14 updates. They both process reverse block activation followed by contiguous forward block drain. The other eight traces never cross any candidate gate.

| Rows | Eager order steps | Shortcut identity tests | Shortcut activation steps | Shortcut deactivation steps |
|---:|---:|---:|---:|---:|
| 128 | 14,574 | 1,792 | 2,464 | 2,464 |
| 1,280 | 261,506 | 17,920 | 40,208 | 40,208 |

Order steps include the initial order test and rank parent hops. Shortcut performs zero AVL order steps on these notifications. Pending-mask batching adds no commit, marks or rank guards on this first-source path, and has the same ready-summary work as shortcut.

| Rows | Mode | Eager activation/deactivation steps | Repaired nodes | Total ready-summary visits |
|---:|---|---:|---:|---:|
| 128 | shortcut | 4,928 | 0 | 4,928 |
| 128 | activation union | 2,982 | 448 | 3,430 |
| 128 | interval activation | 2,982 | 448 | 3,430 |
| 128 | drain | 2,534 | 532 | 3,066 |
| 128 | combined intervals | 588 | 980 | 1,568 |
| 1,280 | shortcut | 80,416 | 0 | 80,416 |
| 1,280 | activation union | 41,342 | 5,138 | 46,480 |
| 1,280 | interval activation | 41,342 | 5,138 | 46,480 |
| 1,280 | drain | 40,320 | 5,236 | 45,556 |
| 1,280 | combined intervals | 1,246 | 10,374 | 11,620 |

The 1,280-row interval activation alone reduces activation summary visits from 40,208 to 6,272. Drain alone reduces deactivation summary visits from 40,208 to 5,348. Combined summary visits decrease 85.5%, but this metric excludes the added control and repair work.

| Rows | Alternative | Gate tests | Adjacency tests | Endpoint rank hops | Non-null repair checks | Other checks/marks |
|---:|---|---:|---:|---:|---:|---|
| 128 | activation union | 546 | 0 | 0 | 462 | 882 mark tests, 448 marks |
| 128 | interval activation | 546 | 434 | 84 | 462 | 14 flushes |
| 128 | drain | 546 | 532 | 126 | 532 | 1,820 select tests, 28 arm tests, 28 barriers |
| 1,280 | activation union | 5,250 | 0 | 0 | 5,166 | 10,234 mark tests, 5,138 marks |
| 1,280 | interval activation | 5,250 | 5,096 | 210 | 5,166 | 14 flushes |
| 1,280 | drain | 5,250 | 5,236 | 210 | 5,236 | 17,948 select tests, 28 arm tests, 28 barriers |

For drain, gate tests are the armed checks on zero-ready transitions. Arm tests compare the activation count with the height at nonempty batch exit. Non-null repair checks include repaired nodes; do not add these columns as if they were independent node visits. The raw JSON separates mark tests, mark writes, ready summary changes/visits, range checks, endpoint hops and list visits. A branch, pointer access, ready-summary recomputation and rank hop do not have equal measured cost.

Sparse/complex controls keep exactly the shortcut counts for order, activation, deactivation and structural operations. All added counts below are guards; there are no batch commits, dirty marks, interval repairs or deferred drain blocks.

| Rows | Control | Shortcut order steps | Shortcut ready steps | Rank batch guards | Interval activation gates | Drain select tests | Drain gates | Drain arm tests | Drain barriers |
|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 128 | churn | 349 | 1,160 | 243 | 115 | 288 | 115 | 198 | 244 |
| 128 | diamond | 420 | 1,408 | 420 | 177 | 504 | 177 | 336 | 336 |
| 128 | sparse | 515 | 1,908 | 515 | 219 | 623 | 219 | 417 | 417 |
| 128 | switch | 295 | 2,353 | 295 | 267 | 580 | 267 | 376 | 376 |
| 1,280 | churn | 553 | 1,954 | 250 | 116 | 296 | 116 | 204 | 252 |
| 1,280 | diamond | 435 | 2,824 | 435 | 180 | 522 | 180 | 348 | 348 |
| 1,280 | sparse | 555 | 3,620 | 555 | 236 | 671 | 236 | 449 | 449 |
| 1,280 | switch | 320 | 4,593 | 320 | 301 | 640 | 301 | 416 | 416 |

The barrier count is at modeled explicit barrier sites. Empty notifications do no frontier work. Selection tests include unsuccessful pops. The raw `drain_pop_tests` count separately records successful pops and is a subset of selection tests, not a second added check. These are modeled operation counts, not an instruction-count estimate. A C implementation would have to count the additional branches and loads in the actual generated code.

## Synthetic crossover and adverse cases

At 8,960 signals the actual tail-split model has 373 blocks. A non-first source at slot index 2,240 sends reverse-order fanout to later owners.

| Fanout | Shortcut order steps | Batch order steps | Batch list + rebuild visits | Pending writes | Batch guard tests |
|---:|---:|---:|---:|---:|---:|
| 32 | 480 | 480 | 0 | 0 | 32 |
| 64 | 936 | 802 | 746 | 9 | 56 |
| 128 | 1,824 | 802 | 746 | 73 | 56 |
| 256 | 3,600 | 802 | 746 | 201 | 56 |
| 6,719 | 92,607 | 802 | 746 | 6,664 | 56 |

At 64 edges the gate causes excess work. At 128 saved order steps exceed both block passes and the number of pending writes/guard tests, before considering the different costs of those operations. At 256 and full fanout the order-work difference is much larger. The 70-edge gapped pattern saves only 151 order steps but makes 746 block visits. The duplicate-only pattern saves 99,975 order steps and commits no pending masks because the owner is already ready. The mixed earlier/self/WATCH-filtered pattern saves 120,637 order steps with 5,933 pending writes. It does not reproduce the workbook's first-source condition.

On 8,960 first-source signals with reverse activation, shortcut takes 5,726 ready-summary visits; interval activation takes 3,309; drain takes 3,244; combined takes 827. With random activation, the respective counts are 3,901, 3,901, 1,419 and 1,419. Interval activation offers no summary-visit reduction on that shuffled workload, and adds guard/adjacency/short flush work. The dirty-union alternative does reduce random activation summary work, but uses per-block dirty state and mark tests. On 128 first-source signals the same gate gives little or no activation improvement. On gapped or very sparse owners, drain does not skip gaps.

The narrowest candidate for the observed workload is interval activation alone, compared against shortcut. It reduces large reverse-contiguous activation work with no per-pop guard. Drain is independently promising, but requires an additional invariant across advancement and more sparse-path checks. Treat the combined result as a separate model, not evidence that either change is free.

## Memory and invariants

No model allocates pending owner lists. Pending-mask batching has one 32-bit mask per block, 1,496 logical bytes for 374 workbook blocks or 1,492 for 373 synthetic blocks. In the current block field order, the extra mask can fit the alignment padding before `signals` on LP64 (328-byte block unchanged). On Wasm32 it would add four bytes to a 168-byte block. These are layout calculations, not compiled measurements.

A dirty flag for activation union can fit LP64 padding. A separate byte field would round up to four additional bytes per block on Wasm32. The model's Python set is not the proposed memory representation. Interval activation and drain require no per-block fields. Estimate constant state for interval activation as two endpoints, count and gate counter (32 bytes LP64, 16 Wasm32). Drain adds two endpoints, cached successor, count and armed flag (40 bytes LP64, 20 Wasm32 with alignment). These estimates exclude ordinary local variables and recursion stack. Actual C layout would require compile-time verification.

## Reproduction

Run from this directory with Python 3 and no dependencies:

```sh
PYTHONDONTWRITEBYTECODE=1 python3 check.py > check.log
PYTHONDONTWRITEBYTECODE=1 python3 replay.py > replay.log
```

`synthetic-results.json` includes every synthetic case's raw counters, exhaustive and randomized coverage, directed cases and scheduler lifecycle results. `trace-results.json` includes all raw model counters, trace SHA-256 hashes, and exact recorded totals. Missing counter keys represent zero. `check.log` and `replay.log` record the fresh completion checks. Trace collection and provenance are in `../trace/`.

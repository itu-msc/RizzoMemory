# Ready-block scheduler experiment

Mode 4 removes the full-heap order relabel in mode 3. It improves same-gap churn and keeps sparse events independent of a heap-wide visit. The extra order bookkeeping costs time on several steady workloads. Keep scan as the default. Use mode 4 for experiments with frequent insertions into a narrow heap gap. Use indexed delta for sparse workloads with stable topology.

The experiment branches from `dot/rizzo-clock-delta` at `6b116074bf18afc6d387c272d78e56879f08f8d2`. Issue #13 proposed making signal dependencies explicit. The heap notes at `738dbda` give the reason to preserve the linked-list order. A closure can read another signal's head in the same event without an active `Later` edge to that signal. A dependency-only topological sort can change that read. New signals go immediately before the cursor, so creation order also differs from heap order. [Issue #13](https://github.com/itu-msc/RizzoMemory/issues/13) · [Heap notes](../../notes/docs/signal-heap-graph.md) · [Prior experiment](../clock-delta/README.md)

## Order and event processing

The canonical linked list keeps lifetime and cursor semantics. Mode 4 packs consecutive signals into blocks of up to 32. Each signal stores its block pointer and slot in the existing five-field layout. A block has a ready mask, adjacent-block links, and a node in an implicit AVL tree. The in-order traversal of the tree agrees with the canonical list. Counts of blocks in subtrees allow two live blocks' positions to be compared by walking to the root. Signals in the same or adjacent blocks compare in constant time. The tree caches the leftmost block with a nonzero mask in each subtree. The root gives the next active block, and the lowest set bit gives its first ready signal. Rotations repair metadata at the nodes they change. They preserve in-order traversal and do not rewrite any descendant signal labels. This uses the two-level organization discussed by Bender et al. with explicit AVL navigation in place of fixed-width order labels. [Implementation](../../src/runtime/heap_blocks.h) · [Bender et al.](https://erikdemaine.org/papers/DietzSleator_ESA2002/paper.pdf)

Seeding sets bits for the matching wait channel. Each pop removes one bit. Nonzero masks can receive additional bits at any time. When A and C are initially marked and A publishes B between them, the next pop reads the current mask and returns B. Taking a snapshot of the mask at the first pop would miss this case. A pre-event order of all old owners would need a way to insert such newly ready owners and to retire deleted owners after address reuse. The tree handles those cases with the same order used for heap mutation, without building a snapshot.

Mode 4 shares mode 3's immediate clock index, old-tail handling, and copy-back. Tail and watch publish using the new epoch and head. The existing advancement evaluates both select branches with their own tick predicates, including left, right, and both. A replacement tail is installed only after advancement, and the order guard admits publication only to the surviving suffix. Allocations go before the current cursor and receive no ready bit. Their surviving clock registrations happen after advancement. Deletion erases the signal's bit before the allocator can reuse its address. Slots and ready bits move together during insertion, deletion, split, merge, or redistribution. Block pointers and edges are non-owning. [Heap and cursor](../../src/runtime/heap.h) · [Clock index](../../src/runtime/heap_index.h)

First-block and split allocation can fail. The runtime keeps the canonical list, discards pending candidates, retires the index, and scans at the untouched cursor or at the successor of the current advance. Index exhaustion during refresh uses the same path. The current signal still completes its normal copy-back. The remaining events use scan until heap initialization. No active queue allocation is needed in mode 4.

## Work bounds

Let `n` be the number of live signals, `B = 32` the capacity, and `m` the number of blocks. Every block except a possible sole block has at least eight slots occupied, so `ceil(n/B) <= m <= floor(4n/B)` for `m >= 2`. Storage for the order tree is `O(mB)`. The degree of each signal and the wait-table capacity determine the other index storage.

- A mark in an active block costs constant time. An empty-to-active or active-to-empty transition costs at most `O(log(m+1))` to update cached minima. A pop finds the minimum and its bit in constant time before any cache repair. Repeated activation of one block is possible, for example along a chain with one candidate pending at a time. A clustered fan-out amortizes cache changes across the bits already marked in each block. Scattered candidates can activate a different block per signal.
- Insertion or deletion changes at most `O(B)` slots. A split or merge adds `O(log(m+1))` tree maintenance. Redistribution moves slots between two consecutive blocks and repairs at most two ancestor paths. The bound also applies when repeatedly shortening the same gap or oscillating around an occupancy threshold. The merge limit is 24, below the split threshold of 32. A run of insertions without deletions can add at most `O(n/B)` blocks when starting empty. Under arbitrary grow and shrink, the worst-case local bound applies to each mutation. End-biased splits can leave a block close to its low-water mark, so arbitrary deletions need not be `Omega(B)` apart.
- For an event, let `W` count wait-bucket entries visited, `D` count dependent edges visited, `Q` count pops, `F` count distant block order comparisons, `A` count mask transitions, `U` count signal insertions and deletions, and `S` count their structural block changes. The scheduler work is bounded by `O(1 + W + D + Q + (F + A + S) log(m+1) + UB)` in addition to the shared clock extraction, index maintenance, and signal evaluation. Successful events do not clear a heap-wide bitmap. An event that advances `n` distinct signals must materialize `n` distinct updates and therefore takes `Omega(n)` work in this runtime.
- The inherited wait table visits all entries in the selected hash bucket. A collision with a common dormant channel can make `W` linear in the number of wait edges. Geometric wait-table growth rehashes old slots and edges and is amortized across growth in the high-water mark. Those buffers do not shrink on ordinary disposal. Epoch rollover clears the existing 32-bit freshness stamps after roughly 4.29 billion events. Exceptional index teardown also walks the live list. The counted builds distinguish rehash, rollover, teardown, scan, and relabel work.

## Native workloads

Run from the repository root with Python 3.10 or later and a C11 compiler.

```sh
python3 experiments/ready-blocks/bench.py --output experiments/ready-blocks/results.json
python3 experiments/ready-blocks/bench.py --quick --sanitize
```

The driver builds modes 0, 3, and 4 from the same C program. Use `--modes 0 3` on a checkout that predates mode 4. Set `CC` to choose a compiler. Repeat `--case NAME` to select workloads.

| Workload | Signals and events |
| --- | --- |
| `fixed-0` through `fixed-100000` | One directly triggered signal and seven downstream signals. The dormant signal count is 0, 100, 1,000, 10,000, or 100,000. |
| `clustered`, `scattered` | Both have 128 directly triggered signals and 32,768 dormant signals. Only the positions in the heap differ. |
| `dense` | All 8,192 signals wait on one channel. |
| `mixed` | 2,048 directly triggered signals and 2,048 dependents interspersed with 12,288 dormant signals. |
| `rewire` | 1,024 signals switch channels on every update. The input alternates between the two channels. |
| `same-gap` | A continuation inserts batches of 16 signals before the same cursor in a heap with 100,000 dormant signals. It periodically removes the oldest survivors. A probe channel updates the remaining survivors in heap order. |
| `grow-shrink` | Ten cycles with 1,024 dormant signals. Each cycle adds 256 signals in eight events, probes them, removes the signals in four events, and probes the empty interval. |

Every event calls `rz_step`. The timing builds omit runtime counters and trace recording. Each rotation runs the modes serially on the same workload with a fresh process for each mode. The report gives median and nearest-rank p95 for graph setup, the mean time per event across each rotation, and individual event times pooled across rotations. Churn workloads also report event times by operation. The default has 24 rotations. Each event measurement includes clock-read overhead. Setup ends before warm-up. Churn starts with an empty interval and measures all growth and removals.

The counted builds check the expected callback order, output values, update flags, and survivor counts after each event. The driver compares the digests across modes, including warm-up events, and requires mode 3 to relabel in `same-gap`. Counter values are totals for each phase. Signal counts, live edges, and current bytes are snapshots at phase end. Peak bytes are high-water marks since process start. Block bytes are part of the index reserved bytes. The teardown snapshot is taken after dropping all signal owners and before resetting the heap.

The recorded run pinned the three modes to CPU 5 on a Ryzen 5 8600G and used GCC 14.2 at `-O3`. The table gives median and p95 in microseconds per individual event. Setup took 14.520, 21.554, and 22.986 milliseconds at the largest fixed size, respectively. [Native results](results.json)

| Workload | Scan median / p95 | Delta median / p95 | Ready blocks median / p95 |
| --- | ---: | ---: | ---: |
| Fixed, 0 dormant | 0.450 / 0.491 | 0.580 / 0.630 | 0.669 / 0.720 |
| Fixed, 100 dormant | 0.610 / 0.640 | 0.580 / 0.640 | 0.790 / 0.860 |
| Fixed, 1,000 dormant | 4.060 / 4.141 | 0.580 / 0.631 | 0.790 / 0.830 |
| Fixed, 10,000 dormant | 39.210 / 45.601 | 0.590 / 0.730 | 0.890 / 1.050 |
| Fixed, 100,000 dormant | 480.358 / 561.414 | 0.581 / 0.670 | 0.920 / 0.991 |
| Clustered | 133.171 / 145.861 | 9.610 / 11.530 | 10.950 / 14.551 |
| Scattered | 137.111 / 150.562 | 10.080 / 10.469 | 16.030 / 16.800 |
| Dense | 468.899 / 532.205 | 928.303 / 994.038 | 767.596 / 826.156 |
| Mixed | 280.887 / 312.952 | 488.873 / 519.214 | 505.434 / 547.584 |
| Rewire | 88.522 / 95.851 | 100.550 / 110.762 | 100.101 / 110.082 |
| Same gap | 510.038 / 594.744 | 7.165 / 314.703 | 3.189 / 10.840 |
| Grow and shrink | 5.141 / 17.581 | 2.919 / 20.021 | 1.890 / 21.580 |

- In each fixed case, the two indexed modes saw 256 wait edges and 1,792 dependent edges and popped 2,048 signals. With 100,000 dormant signals, scan visited 25,602,048 nodes. Ready blocks took 40,960 tree maintenance steps as the eight-signal chain repeatedly emptied and activated its block. Mode 4 held 1,366,776 block bytes at that size.
- Clustered and scattered each popped 32,768 candidates. Clustered activated 1,536 blocks and took 19,968 cache repair steps. Scattered activated 32,768 blocks and took 536,064 steps. In native dense, blocks saved time compared with the binary queue but scan was faster than both. The indexed modes each refreshed 196,608 changed edges in the rewire replay, in which scan was also fastest.
- Same-gap inserts ran over a 100,002-signal base with additional surviving signals. Delta relabeled 52 times and visited 5,242,120 signals during those relabels. Ready blocks recorded zero relabels, zero scan visits, and zero wait rehashes. It split 105 times, merged four times, and moved 108,798 slots. For just the insertion events, p95 was 328.853 microseconds in delta and 7.040 in ready blocks. Probe events could update over a thousand survivors, so their latency still includes that fan-out.
- Grow and shrink split 151 times and merged 150 times. The probe separately forces redistribution with pending bits. Ready-block p95 for removal was 4.149 microseconds, compared with 2.470 for delta. At teardown, all blocks and edges had been freed. Ready blocks kept the 16,384-byte wait table. Delta kept 18,432 bytes for the wait table and queue. Neither mode rehashed during the measured churn events.

## Spreadsheet traces

Build all three Wasm variants with the same spreadsheet compiler inputs and host and run the existing workbook store through the Node adapter. The commands in the browser setup provide the local opam switch and Emscripten. [Toolchain setup](../../web/README.md#browser-lane-commands)

```sh
experiments/ready-blocks/run-workbooks.sh experiments/ready-blocks/workbooks.json
```

Each mode passed 1,804 checked batches across 36 workbook lifetimes in both counted and production Wasm. Per-event digests match across modes. The counted digest includes the updated-cell masks. The 1,280-row runs made the same number of formula calls and had the same candidate counts in both indexed modes. Mode 4 recorded zero scan visits or relabel visits in the warmed traces.

The table gives median and p95 in milliseconds for the sum of core times across one prepared replay. There are 21 warm samples per case. The first mode rotates in serial paired order. Core is the Wasm host's ordered input processing. Bridge and publication times, cold setup, individual samples, and counters are in the raw results. These timings run in Node without DOM work. Small medians and the large dense p95 spread limit close comparisons. [Workbook results](workbooks.json)

| 1,280 rows | Scan median / p95 | Delta median / p95 | Ready blocks median / p95 | Scan visits / indexed pops |
| --- | ---: | ---: | ---: | ---: |
| Sparse | 3.825 / 3.851 | 0.078 / 0.083 | 0.087 / 0.091 | 537,660 / 280 |
| Dense | 3.465 / 7.148 | 3.527 / 8.221 | 3.726 / 9.973 | 116,493 / 16,653 |
| Switch | 5.962 / 6.046 | 0.067 / 0.078 | 0.082 / 0.092 | 860,256 / 224 |
| Churn | 1.976 / 2.729 | 0.057 / 0.066 | 0.064 / 0.071 | 286,982 / 180 |
| Diamond | 3.894 / 3.945 | 0.086 / 0.095 | 0.091 / 0.102 | 573,504 / 320 |
| Stable dense | 3.241 / 3.266 | 3.305 / 3.329 | 3.440 / 3.547 | 107,532 / 15,372 |
| High rewiring | 4.581 / 4.597 | 5.720 / 5.919 | 5.691 / 5.863 | 107,532 / 15,360 |
| Mixed | 11.459 / 11.592 | 9.433 / 9.698 | 10.288 / 10.713 | 716,948 / 30,924 |

Both indexed modes retained 368,672 live edge bytes after a 1,280-row fan-out. Ready blocks used 95,600 reserved bytes, including 62,832 for 374 blocks, against 40,960 reserved for delta. Disposal released all blocks and edges. Ready blocks retained 32,768 wait-table bytes. Delta retained 40,960 bytes for its wait table and binary queue. The large dense replay replaced 296,517 delta queue placements with 74,672 tree maintenance steps, 242,827 order steps, and 382,980 slot moves. Much of the slot work comes from structurally indexing the temporary signal created by advancement before releasing it. Across blocks, the dynamic order comparator also visits ancestors. The clustering benefit alone did not recover those costs in this trace.

## Verification

```sh
experiments/ready-blocks/test-blocks.sh
python3 experiments/ready-blocks/bench.py --sanitize
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
RZ_HEAP_SCHEDULER=4 EMCC_CFLAGS=-DRZ_HEAP_SCHEDULER=4 npm --prefix web test
```

- Full native compiler and runtime tests passed 173 cases per mode in 0, 3, and 4. A temporary GCC wrapper supplied the scheduler definition to `opam exec -- dune runtest --force --disable-promotion`. The release packaging script included the new header and the packaged compiler built and ran a mode 4 executable. Raw `dune install` has pre-existing runtime path and standard-library omissions, so that entry point did not pass its compiler smoke test.
- The native differential runner passed modes 0 through 4 with identical traces and nested-step rejection. ASan and UBSan passed three seeds of 20,000 events. The deterministic inputs cover watch Some, same-channel sample and head reads, select left, right and both, old-tail triggers, and source retirement and reuse.
- The focused probe passed with sanitizers in modes 0, 3, and 4. Its 4,506 events check the exact A, B, C order, current-cursor split, pending-slot merge and redistribution, marked-address reuse, fresh-tail exclusion, and recovery after a failed split allocation. The independent list oracle also checks three seeded grow and shrink runs. [Probe](block-probe.c)
- The native microbenchmarks compare counted per-event results across all three modes. The full Chromium suite passed 35 tests per mode in 0, 3, and 4 through the production preview, plus the Wasm ABI smoke test and spreadsheet oracle in each mode.
- Lean 4.30.0 checked that the cached minimum agrees with filtering the flattened order, that moving a block boundary preserves the first ready owner when the marks follow their owners, and that this minimum satisfies the prior abstract `OrderedQueue.First` relation. The proof assumes matching list order and mark membership. The C obligations include mask shifts and prefix eligibility, AVL repairs, non-owning reference lifetimes, and fallback cursor position. The differential and sanitizer runs exercise those obligations. The C implementation has no refinement proof. [Ready block lemmas](ReadyBlocks.lean) · [Ordered queue equivalence](../clock-delta/formal/OrderedQueue.lean)

For the Lean check, follow the prior experiment's toolchain and compile steps through `ClockDelta.olean`. Build the ordered queue module into the same evidence directory and run the ready-block file against it. [Lean setup](../clock-delta/formal/README.md#reproduce-the-check)

```sh
lake env env LEAN_PATH="$formal_tmp/evidence:$(lake env printenv LEAN_PATH)" \
  lean -o "$formal_tmp/evidence/OrderedQueue.olean" "$formal_src/OrderedQueue.lean"
lake env env LEAN_PATH="$formal_tmp/evidence:$(lake env printenv LEAN_PATH)" \
  lean "$formal_src/../../ready-blocks/ReadyBlocks.lean"
```

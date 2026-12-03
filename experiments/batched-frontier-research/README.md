# Batched ready frontier research

Base: `89195917385e35cfecf68fab9669f60cf3674eb8`, the approved publication bundle. This branch investigates ordering independently of the dense continuation optimizations. It does not change the publication branch, the ready default, or the rejected direct-publication decision.

## Question and existing evidence

The ready-block AVL tree already caches the first ready block at its root. A pop does not search the tree from the root. The remaining costs are maintaining that cache when blocks cross between empty and nonempty, and comparing the heap order of distant source and dependent blocks. The tree's dynamic insertion and removal behavior must remain intact.

The historical ready-block experiments at `e11df91:experiments/ready-blocks/README.md` show why an unconditional scan is unsuitable. With 100,000 dormant signals, scan visits 25,602,048 signals for 2,048 advances. Ready blocks report 40,960 tree steps. For scattered activation, 32,768 activations cost 536,064 tree steps, compared with 19,968 steps for 1,536 clustered activations. Delta ordering relabels 5,242,120 signals in the same-gap insertion case.

The residual phase profile at `90a4ada:experiments/stable-dispatch-research/results/phases/README.md` assigns 34–38% of native samples to queue and order. It cannot resolve these costs separately in optimized Wasm. That is a reason to count work, not a prediction of proportional elapsed-time improvement.

The trace study uses the pinned earlier cumulative B artifact at `90a4ada`. B left the scheduler unchanged. B is not part of the approved publication profile. The exact trace is evidence about scheduler operations, not a new timing baseline.

| Per effective global write | 128 rows | 1,280 rows |
|---|---:|---:|
| AVL blocks | 38 | 374 |
| AVL height | 6 | 9 |
| Ready activations | 39 | 375 |
| Candidate pops | 129 | 1,281 |
| Order steps | 1,041 | 18,679 |
| Ready tree steps | 352 | 5,744 |

All 13 effective global writes have the same pattern. The source is notified first. Its dependents activate blocks in reverse order, then the scheduler drains the ready blocks in increasing order. There is no structural mutation within these dense phases. The tree steps split equally between activating and emptying blocks. See [exact trace evidence](trace/).

The earlier first-node shortcut at `ac7693b:experiments/spreadsheet-dense-followup/front-order/README.md` already removed all 242,827 dense order steps across the 13 large writes. Its timings were mixed. It remains an essential comparison: removing rank walks in this particular workload is not new evidence of a useful batched algorithm.

## Candidate invariants

The source of truth is the live heap order, not a snapshot of candidate signals. Each pop must select the first live marked owner. The subsequent callback, head publication, immediate notification and survivor attachment must finish before the next pop. A callback can activate an owner between two previously marked owners, or remove a marked owner entirely.

The runtime implementation points are [heap_blocks.h](../../src/runtime/heap_blocks.h) for masks, order comparisons, AVL maintenance and the cached minimum, and [heap_index.h](../../src/runtime/heap_index.h) for seed and notification. The [advance loop](../../src/runtime/heap.h) controls the causal order.

Two bounded phases can reduce work without extending the lifetime of any signal or edge:

- Activation. Seed and notify loops do not call user code or mutate block topology. After a structural threshold of actual empty-to-nonempty transitions, defer cache repair until the end of that loop. Mark the changed blocks and their ancestors until the first already marked ancestor. Repair marked nodes in postorder. A clean child retains its exact cached minimum. The repair must visit all marked ancestors even when an earlier minimum is unchanged.
- Drain. Use one exact current minimum block. Pop its lowest set bit. When it empties, an adjacent ready block is the next minimum. An AVL successor search can skip dormant gaps without scanning them. The right subtrees consulted in a monotone drain lie ahead of all emptied blocks, so their cached minima remain exact. Track the stale cache region and repair before returning to ordinary tree operations. A contiguous interval variant can restrict the repair to the relevant rank interval and its ancestors.

A drain barrier must precede every structural indexed insertion or removal, including slot movement, split, merge, redistribution and release. A nonempty notification must also close the drain phase before it can mark a new owner. Clear, fallback, survivor registration and event termination require the same treatment. An empty notification does not create a new candidate. No new signal references persist across callback execution.

For distant order comparisons, an independent notification-local batch may stage owner bits and perform an ordered traversal rather than rank every edge. It must reject earlier owners and source/self slots, preserve preexisting marks, and respect the existing WATCH and TAIL mask rules. In particular, WATCH-only qualification must not read a non-Option head for an owner that would have failed the ordinary order predicate. The first-live shortcut must compare actual heap order, including deferred unindexed nodes, rather than first indexed block alone.

## Complexity and decision criterion

Let B be the number of blocks, H the AVL height, k the number of distinct changed blocks, and E the number of edges inspected. Ordinary rank comparisons can take O(E H). Ordinary cache maintenance can take O(k H), with an early stop when a minimum does not change. An ancestor-union repair visits O(min(B, k H)) distinct nodes and can take O(B + k) work for a dense activation. A monotone successor drain across a fixed topology can visit O(B) tree edges over its phase. A contiguous interval repair can take O(k + H). None of these bounds includes user callbacks or dynamic allocation, and none implies linear time for an adversarial sequence that forces a barrier after every advance.

Before implementing C, compare exact pop and mark sequences against the eager AVL and an independent ordered-set model. Include dynamic insert/remove, mask shifts, stale-cache barriers, earlier and same-block reactivation, gaps, duplicate and WATCH notifications, clearing and fallback. Measure all additional metadata operations rather than only the existing tree-step counter. Compare the dense result against the first-live shortcut, not only the original rank walks. Require a substantial reduction in tree maintenance work (at least 20% on the large dense trace), and retain the eager sparse path below a structural gate. Count sparse branch and memory overhead separately. If the reduction does not justify the extra state, retain the model and reject the C experiment.

Only operation counts and differential model results support the initial decision. If a candidate passes, test an isolated implementation with the accepted dense profile and the ordinary ready profile, native and Wasm oracles, Chromium, sanitizer checks and both serial timing orders. No timing has been taken for this research.

## Model decision

The [model report](model/README.md) verifies 72,944 exhaustive cases, twelve deterministic adversarial traces, four scheduler lifecycles and all 23,014 recorded workbook pops. It reproduces the eager counts at each update and batch boundary. The model results below include the reset write as well as the thirteen original dense writes.

| Ready-summary visits, 1,280 rows | Count | Reduction versus shortcut |
|---|---:|---:|
| First-live shortcut | 80,416 | 0% |
| Interval activation | 46,480 | 42.2% |
| Interval drain | 45,556 | 43.3% |
| Combined intervals | 11,620 | 85.5% |

Interval activation eliminates 33,936 summary visits, with 5,250 gate tests, 5,096 adjacency tests, 210 endpoint rank hops and 5,166 non-null repair checks. The repair checks include the 5,138 recomputed nodes. Counts do not establish instruction costs. All eight other workbook traces retain the ordinary cache operation counts and never open the gate. The shuffled dense synthetic case shows no summary-visit gain from interval activation and pays added checks and short flushes. Pending-mask order batching increases work on a gapped synthetic case and does not improve the recorded dense workbook over the first-live shortcut.

The interval activation candidate passes the predeclared 20% visit-reduction criterion. Test it in isolation. It changes no pop, adds no per-block metadata and cannot leave stale summaries across a callback. The drain variant stays in the model because it adds pop checks and cross-callback state. Compare the implementation with both the original accepted profile and the earlier first-live-source shortcut. No claim of elapsed benefit or sparse non-regression follows from the model.

## C verification and final decision

The [isolated patch](prototype/frontier.patch) implements notification-local contiguous activation intervals. Its ordinary pop path, ownership, persistent block layout and statistics ABI are unchanged. The [regression report](regression/README.md) records 40 native sanitizer and 28 Node Wasm combinations, 160 directed events, 4,511 dynamic block events, nested update rejection, ordered effect checks and allocation-failure fallback. The [measurement verification](measurement/README.md) covers 100 native cases, 970 operations across 20 lifetimes per Node artifact, and 344 Chromium DOM batches per engine and bundle. Native and Wasm operation count deltas agree. No product file changed.

The actual large dense replay, excluding reset, has 74,672 ready-tree steps with the first-live shortcut and 43,160 with interval activation. Both have zero order steps. The interval saves 42.2% of the tree-step count but adds gate, adjacency, endpoint rank and repair checks. This is consistent with the model.

The timing window ran both serial orders after the Aspire build/test lane confirmed heavy work had stopped and the formal lane agreed to hold compilation. Both lanes were released on completion. The [raw window log](results/raw/window.log) records the elapsed run chronology. A one-second process CPU snapshot before the window found no active compiler work; this is not a proof of machine-wide CPU exclusivity.

| Large dense core median ratio | Forward | Reverse |
|---|---:|---:|
| Native interval / shortcut | 0.973 | 0.980 |
| Node interval / shortcut | 0.971 | 0.965 |
| Chromium interval / shortcut | 0.900 | 1.038 |
| Native shortcut / ordinary | 0.901 | 0.897 |
| Node shortcut / ordinary | 0.845 | 0.853 |
| Chromium shortcut / ordinary | 0.938 | 0.789 |

The interval fails the adoption criterion. Its isolated large dense gain is small, and the browser median changes direction even after matched JS normalization. Large sparse native and Node medians regress in both orders. The combined general-ready candidate regresses the large switch native median by 28–29%. Most of the improvement over ordinary dense is attributable to the previously studied first-live shortcut, not interval activation. The data do not establish a general-ready shortcut-only recommendation because that build was not separately timed. The [timing report](results/README.md) preserves all medians, p95s, comparisons with matched JS and adverse controls.

Keep this as a local research result. The contiguous activation phase has an O(k + H) repair bound and preserves immediate causal order, but the count reduction does not justify the added C logic. The drain model remains a separate unimplemented alternative, not an elapsed-performance result. Historical scan and delta measurements are from earlier windows. The approved publication branch remains at 8919591.

The pre-timing Councils identified missing tracked logs and a scratch-manifest pin. Commit 5950b15 tracks the original logs, checks the scratch manifest against the repository copy and passes both preflights without taking new samples. Original timing reports and artifact hashes are unchanged.

## Final independent review

Both Councils reviewed the same commit `5311e611f3b0844ccd3cc28dadba515ea940bb91` against `8919591`.

| Criterion | Astra | Sol |
|---|---:|---:|
| Workload, model and complexity | 2.0 | 2.0 |
| C correctness and compatibility | 2.0 | 2.0 |
| Regression coverage | 2.0 | 2.0 |
| Evidence, counts and timing | 1.9 | 1.8 |
| Decision and scope | 2.0 | 2.0 |
| Total | 9.9 | 9.8 |

Both approve the completed research and reject interval adoption. Neither found a material blocker. Both independently recomputed representative raw timing ratios and verified the prepared archive, timing reports and regression trace hashes. Astra found a rounding error in one forward native absolute median. The report now gives 0.677 ms instead of 0.678 ms. Its original raw measurement is 0.677495 ms; the ratio and derived results were already correct. The quiet-window log does not prove CPU exclusivity, and the archive is not a self-contained build environment. No new timing or product changes followed the review.

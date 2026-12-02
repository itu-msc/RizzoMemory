# Stable-tail performance follow-up

## Decision

Carry deferred ready-block registration forward as the first candidate for integration review. It removes block maintenance for temporary result signals without changing the linked heap, the Later representation, or the allocator. The one-pass singleton refresh improves native rewiring and is worth retaining independently for modes 3 and 4. Its additional value over the original stable-tail guard is workload dependent, especially in Wasm. Keep both options off by default. Mode 3 still wins many sparse workloads and scan still wins dense fan-out.

The integrated scheduler benchmark at `c29901622b79af3fc0fc033aefde8a5b49fd8168` is described in [the scheduler experiments](../README.md). This work follows [channel subscription heads](../channel-heads/README.md) at `4d0063515fa2d24a22317b439dbc804caad67da8` and [guarded stable tails](../stable-tail/README.md) at `2d910dde329f9dd823513ee89e4de9ba0b2f3c19`. The candidate runtime and initial tests are in `48682725c7e9ebb719c99b01679817b179e91b29`. The follow-up coverage and benchmark validation changes are in `9ae9d42dabdefabdc414cb341b1647894c6a4574`; the runtime is unchanged. All experiments were local. No scheduler default, compiler representation, destination-passing worktree or remote branch changed.

The native matrix uses the same generated C and compiler flags for all variants. GCC preprocessing of the runtime with counters disabled matches the exact 4d00635 runtime for plain mode 4 and channel heads, and the exact 2d910dd runtime for 4-stable, after normalizing whitespace and the include path in diagnostic strings. The [preprocessing check](results/preprocess-equivalence.txt) records matching normalized hashes. The candidate header SHA-256 is `0a8b722c07a22cbedba144208189e4d835565cba3ead95aa4da4702b47a53e32`. Initial matrix and tail measurements preceded the candidate commit but record that header hash. Later repeats record the committed revision and benchmark source hashes.

## Changes and semantic conditions

- `RZ_HEAP_DEFER_BLOCKS=1` changes mode 4 only. During advancement, a fresh signal enters the linked heap at the same cursor as before. It receives the existing unindexed marker but no block slot or subscription. A temporary result that dies before the end of the advance needs no block insertion, shift, split or removal. At the existing survivor pass after publication, registration walks backward from the current signal. Each successful insertion has an indexed successor, even if its predecessor is another unindexed survivor. Fresh signals start unticked and cannot be candidates on their creation event. If allocating a survivor's block fails, the runtime disables the index, clears pending candidates and scans the remaining suffix. This change adds no per-signal fields. [Heap insertion](../../src/runtime/heap.h) and [survivor registration](../../src/runtime/heap_index.h).
- `RZ_HEAP_STABLE_TAIL=2` is a separate mode 3/4 experiment. Decode the new owned tail once when the owner has exactly one installed edge. A matching key and role is a no-op, a changed role updates that edge, `never` removes it, and a changed key follows the same allocation and unlink order as the sorted patch. Complex clocks and owners with zero or multiple edges use the unchanged collector. This does not memoize Later evaluation. The original guard remains level 1. [Singleton refresh](../../src/runtime/heap_index.h).
- Neither option changes the tick predicate, sync branch selection, the signal result, or the order of callbacks. The code still releases the result before refreshing descriptors, and source retirement removes a transitioning owner's obsolete edge. Both options fall back to the existing scan algorithm on index allocation failure.

## Native measurements

December 2, 2026. AMD Ryzen 5 8600G, GCC 14.2.0, `-O3 -std=c11`, logical CPU 4. A first 12-rotation matrix covers 13 configurations and ten cases. Timing builds omit counters. Separate counted builds check heads, updated flags, survivor counts and callback order where the benchmark observes callbacks. The compiled stable cases use [model.rizz](../stable-tail/model.rizz) and the normal compiler; the other cases in this native matrix use C continuations. The new scattered case interleaves compiled active owners with dormant signals. Scan, delta and ready-block modes compare identical workloads.

Median / nearest-rank p95 of individual events, microseconds, from [the first matrix](results/native-matrix.json.gz).

| Workload | Scan 0 | Delta 3-single | Ready blocks 4 | 4-stable | 4-defer | 4-defer-stable | 4-defer-single |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Compiled sparse | 133.75 / 145.33 | 9.36 / 9.76 | 12.08 / 12.70 | 11.61 / 12.14 | 10.74 / 11.30 | 9.71 / 10.24 | 9.73 / 10.68 |
| Compiled scattered | 137.27 / 151.57 | 9.87 / 10.22 | 17.02 / 18.46 | 16.53 / 17.68 | 15.40 / 15.67 | 14.39 / 17.00 | 14.48 / 15.24 |
| Compiled dense | 492.70 / 510.68 | 905.87 / 1166.30 | 830.38 / 855.75 | 800.46 / 832.31 | 730.83 / 749.65 | 664.10 / 681.87 | 668.60 / 715.37 |
| Mixed | 295.09 / 415.82 | 478.37 / 506.82 | 500.92 / 546.86 | 483.19 / 534.24 | 481.81 / 514.78 | 452.34 / 496.71 | 455.16 / 505.32 |
| Rewire | 88.73 / 95.67 | 97.13 / 106.49 | 99.73 / 105.02 | 99.27 / 104.81 | 89.61 / 133.89 | 88.77 / 158.09 | 82.10 / 87.34 |
| Same-gap churn | 521.15 / 639.11 | 6.83 / 307.39 | 3.12 / 10.71 | 3.09 / 10.71 | 3.04 / 10.88 | 3.02 / 11.11 | 3.03 / 11.10 |

The combined singleton candidate reduces the compiled sparse and dense medians by 19.5% and the rewire median by 17.7% relative to plain mode 4. The paired mean-time speedup ratios are 1.244, 1.242 and 1.216, respectively. The original stable-tail guard alone saves about 4%. The native rewire workload benefits from decoding and patching once: 4-single records 393,216 guard nodes and zero collector nodes, versus 393,216 each for the original guard. Other singleton cases show similar performance for the two guards. Same-gap p95 is slightly higher despite a better mean. These are workload-specific results, not an argument for default mode 4.

A second [full matrix](results/native-full-repeat.json.gz) covers all 17 workloads and the same 13 configurations with 12 rotations. The compiled sparse, dense and scattered medians for 4-defer-single are 9.78, 665.74 and 14.40 µs, versus 12.17, 831.61 and 16.99 µs for plain 4. Rewire is 81.52 / 87.11 µs versus 99.17 / 105.28. Same-gap is 3.00 / 7.95 µs versus 3.10 / 10.19. Grow-shrink is 1.85 / 17.97 µs versus 1.90 / 21.27. The speedups replicate.

The repeat also found a dense p95 regression: 4-defer-single's pooled compiled dense p95 rose to 1,131.56 µs versus 859.51 µs for plain 4. All 39 observations at or above the combined variant's pooled p95 came from a single run out of 12. The median of the 12 per-run p95 values was 677.24 µs, versus 844.80 µs for plain 4. The synthetic dense workload shows the same concentration in a different run. This does not disprove the recorded tails or establish their cause. It reinforces the need to keep the options experimental. The original guard plus deferral had a compiled dense p95 of 709.38 µs in this repeat. The evidence supports deferral more strongly than choosing one guard universally.

Block moves during measured events:

| Workload | 4 / 4-stable / 4-single | 4-defer / 4-defer-single |
| --- | ---: | ---: |
| Compiled sparse | 634,368 | 0 |
| Compiled scattered | 630,784 | 0 |
| Compiled dense | 10,539,648 | 0 |
| Rewire | 4,518,912 | 0 |
| Same-gap | 108,798 | 27,250 |

The counted run records the same requested live index bytes where the block layout is unchanged. Compiled sparse uses 2,552,984 requested index bytes after events in both variants. Compiled dense uses 636,464 for the original and 636,136 for the deferred variant. The difference is a retained block, not a smaller signal object. Channel-head variants still excel at the intentionally colliding absent-channel workload. In the full repeat, the few-channel miss median / p95 was 87.25 / 108.18 µs in plain mode 4, versus 0.020 / 0.030 µs with heads. Requested setup index bytes fell from 2,544,872 to 2,020,760. The many-channel case uses 3,331,136 bytes with heads versus 2,544,872 without, and hit medians of 0.680 versus 0.671 µs. With deferral and singleton refresh, heads do not improve the fixed 100,000-dormant median (0.790 µs in both) and p95 is 0.889 versus 0.859 µs. Keep the channel-head decision separate.

## Tail diagnosis

The original two 2d910dd runs reported sparse hit p95 increases of about 25%. A new 24-rotation repeat on 2d910dd did not reproduce them (plain 4: 19.429 µs, stable: 18.841 µs). Both tails were elevated. [Repeat](results/baseline-repeat.json.gz).

To distinguish occasional slow runs from an event-position effect, each long trial measured 2,048 events per rotation, 24 serial rotations, 1,792 hits per run, in clustered and scattered layouts. The raw JSON retains every event duration, phase and position; the summary computes per-run hit quantiles as well as the pooled hit p95. Trials use monotonic wall time on CPUs 4 and 2, plus a thread CPU clock on CPU 4. The CPU timer has higher measurement overhead (miss p95 about 531 ns rather than 31 ns); compare its variants to each other, not its absolute durations to the wall clock. No permission settings changed. The machine has no perf executable and kernel performance-event access is restricted, so the investigation cannot attribute cache, frequency or virtualization effects to specific hardware counters.

First long trial, pooled hit median / p95 in microseconds:

| Layout and clock | 4 | 4-stable | 4-defer-single |
| --- | ---: | ---: | ---: |
| Clustered, wall CPU 4 | 12.34 / 13.26 | 11.75 / 12.22 | 9.91 / 10.11 |
| Clustered, wall CPU 2 | 12.31 / 12.98 | 11.79 / 12.68 | 9.94 / 12.04 |
| Clustered, thread CPU 4 | 12.83 / 13.74 | 12.29 / 12.52 | 10.49 / 11.14 |
| Scattered, wall CPU 4 | 17.25 / 19.08 | 16.65 / 17.50 | 14.63 / 15.31 |
| Scattered, wall CPU 2 | 17.24 / 17.91 | 16.74 / 18.31 | 14.68 / 16.83 |
| Scattered, thread CPU 4 | 17.88 / 19.15 | 17.36 / 18.41 | 15.39 / 16.28 |

The added six-mode repeats include deferral plus the original guard. Pooled hit p95 for clustered on CPU 4 is 12.60 / 12.28 / 11.05 / 10.59 µs for plain 4, 4-stable, 4-defer-stable and 4-defer-single. On CPU 2 it is 13.15 / 12.87 / 10.68 / 11.03 µs. The median difference between the combined guards is about 0.1 µs or less. Standalone deferral also raised scattered hit p95 in the second CPU 4 wall-clock trial. Plain mode 4 measured 17.18 / 18.70 µs, versus 15.58 / 25.04 µs with deferral alone. The three runs with the most tail observations accounted for 95.7% of observations at or above the deferral p95. This regression matters for the independent deferral candidate. Measure its tails on another machine before considering a default change. The scattered thread-clock repeat had much higher tails in all variants. This is a negative result for any claim of uniform tail latency. Both combined variants beat plain ready blocks in the long repeats, but neither guard consistently beats the other.

Roughly 53% to 73% of the clustered wall-clock observations at or above pooled p95 in the first CPU 4 trial occur in the three runs with the most tail observations out of 24. The seven hit positions in the eight-event cycle have similar tail counts. Clustering by process persists with thread CPU time. This evidence does not identify a deterministic slow position or establish that the original regression came from preemption. Process-level conditions, allocator/cache state and frequency remain hypotheses. No causal explanation for the original +25% is established. Retain the opt-in designation.

[Tail summary](results/tail-summary.txt) and raw compressed data: [CPU 4 wall](results/tail-wall-cpu4.json.gz), [CPU 2 wall](results/tail-wall-cpu2.json.gz), [CPU 4 thread](results/tail-thread-cpu4.json.gz). Six-mode repeats: [CPU 4 wall](results/tail-with-defer-stable-wall-cpu4.json.gz), [CPU 2 wall](results/tail-with-defer-stable-wall-cpu2.json.gz), [CPU 4 thread](results/tail-with-defer-stable-thread-cpu4.json.gz). Use `summarize-tail.py` to reproduce the aggregation.

## Wasm and browser

The initial nine-build workbook comparison compiled [spreadsheet.rizz](../../web/spreadsheet.rizz) with the standard compiler and Emscripten 4.0.10. The actual Node workbook entry point checked 1,804 batches across 36 lifetimes per production and counted build, including updated-cell masks. All per-event digests matched. Timing uses 21 warm samples of the sum of core durations in a replay, in milliseconds, with two cold samples separately recorded.

At 1,280 rows, median / p95 of warm replay core time:

| Workload | Scan | Delta | Ready blocks | Stable tail | Singleton | Deferred blocks | Deferred singleton |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse | 3.629 / 3.703 | 0.077 / 0.084 | 0.096 / 0.108 | 0.094 / 0.103 | 0.093 / 0.100 | 0.088 / 0.096 | 0.091 / 0.098 |
| Dense | 3.441 / 3.473 | 3.482 / 3.507 | 4.015 / 4.094 | 3.953 / 4.012 | 3.922 / 3.982 | 3.694 / 3.788 | 3.669 / 3.750 |
| Stable dense | 3.172 / 3.187 | 3.273 / 3.311 | 3.721 / 3.775 | 3.644 / 3.694 | 3.657 / 3.707 | 3.419 / 3.481 | 3.418 / 3.487 |
| High rewiring | 4.693 / 4.717 | 5.912 / 6.119 | 6.130 / 6.222 | 6.292 / 6.427 | 6.258 / 6.370 | 5.852 / 5.952 | 5.876 / 5.984 |
| Mixed | 11.636 / 11.754 | 9.724 / 9.859 | 10.787 / 11.057 | 10.938 / 11.106 | 10.861 / 10.978 | 10.164 / 10.318 | 10.202 / 10.318 |

Deferral eliminated 353,520 block moves on stable dense, 352,920 on high rewiring and 710,204 on mixed. The stable dense allocated index bytes (464,272) and Wasm linear memory capacity (16,908,288 bytes) remained identical after replay. The one-pass singleton refresh offers little extra in Wasm high rewiring because the [selected-cell continuation](../../web/spreadsheet.rizz) uses a sync of the active source tail and switch-channel wait. See [raw results](results/wasm-matrix.json.gz) and [verification log](results/wasm-matrix.log).

The ten-build [follow-up matrix](results/wasm-matrix-reviewed.json.gz), which includes deferred blocks plus the original guard, matched the same digests for 1,804 batches across 36 lifetimes per build. At 1,280 rows, median / p95 core replay times in that repeat were:

| Workload | Plain 4 | 4-defer | 4-defer-stable | 4-defer-single |
| --- | ---: | ---: | ---: | ---: |
| Sparse | 0.135 / 0.195 | 0.132 / 0.178 | 0.130 / 0.177 | 0.133 / 0.173 |
| Dense | 4.227 / 4.651 | 3.788 / 3.897 | 3.756 / 3.976 | 3.773 / 3.989 |
| Stable dense | 3.798 / 3.904 | 3.439 / 3.487 | 3.444 / 3.506 | 3.448 / 3.525 |
| High rewiring | 6.052 / 6.155 | 5.695 / 5.775 | 5.655 / 5.702 | 5.652 / 5.706 |
| Mixed | 10.739 / 10.936 | 10.036 / 10.278 | 9.982 / 10.163 | 9.995 / 10.155 |

Absolute sparse times were higher in the second run. The two combined guards remain indistinguishable for practical purposes on these Wasm workloads. Deferral accounts for most of the gain. [Verification log](results/wasm-matrix-reviewed.log).

The production Chromium workload uses the standard `npm --prefix web test` and `bench:spreadsheet-browser` entry points. Scan, ready blocks, stable tail, deferred blocks, deferred stable and deferred singleton each passed 35 Playwright tests, plus the actual Wasm smoke and spreadsheet core suites. Each smoke run checked 20,480 signed updates and 190 list steps across ten model lifetimes. Each production and counted spreadsheet core run checked 898 batches across 14 lifetimes. Headless Chromium 159.0.8154.6 ran on CPUs 2 and 4. Nine warm browser replay samples per case and three trusted input samples make p95 the maximum observed value, not a robust tail estimate. The browser profile samples the actual generated Wasm spreadsheet inside Chromium through CDP. It measures Wasm and page JavaScript separately; minified Wasm function indices do not establish the precise cost of each runtime function.

At 1,280 rows the median outer replay times were:

| Workload | Scan | Ready blocks | Guard | Deferred blocks | Deferred stable | Deferred singleton |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Dense | 3.575 | 4.100 | 4.380 | 4.010 | 3.870 | 3.750 |
| Sparse | 3.900 | 0.165 | 0.170 | 0.165 | 0.170 | 0.170 |
| Switch | 6.095 | 0.150 | 0.160 | 0.150 | 0.145 | 0.150 |

 The browser bridge and DOM work can conceal small core differences. These serial browser launches do not supply matched cross-variant latency pairs. The Node Wasm matrix supplies the better controlled comparison. [Browser artifacts](results/browser/).

## Allocation and representation assessment

A native allocation probe uses the actual compiled `stable_model`. For 128 owners and 1,024 hits, every tested configuration allocates and frees 655,360 objects. Per owner per hit the calls request:

| Site | Calls | Bytes |
| --- | ---: | ---: |
| Two lifted closures, `rz_malloc_func` | 2 | 64 |
| Delay and LaterApp constructors, `rz_ctor` | 2 | 64 |
| Temporary signal, `rz_reuse_signal` | 1 | 88 |
| Total | 5 | 216 |

This excludes allocator metadata and setup/teardown. Scheduler deferral removes block work around the temporary signal, not this allocation. `gprof -pg -O3` runs the compiled dense case for 4,096 measured events. The baseline sampled self-time is mostly reference count decrement, generated continuation and `mk_sig`, plus the step and collector. The combined candidate no longer calls the collector in the repeatedly stable refresh path; allocation/closure/refcount work remains. Profiling adds instrumentation and does not attribute libc allocator internals reliably. Use the ordinary timing matrix for performance claims. [Allocation counts and profiles](results/profile/).

The earlier runtime-allocation report at commit `a6852a729bcf14ec30cd2a7b3a5e4738a4a492a2`, `experiments/dense-ui/README.md`, found that fixed fanout reduced allocations per dense leaf from eight to six, with about 23% median savings. That is separate from this experiment. Known `mk_sig` specialization could retain its existing concrete tail across recursion, avoiding reconstruction of the two closures, delay and LaterApp. It requires compiler knowledge of the exact standard-library combinator and an ownership proof for captured Later values. It must still advance the supplied Later separately for each owner. The temporary-result allocation is a separate destination-passing problem, already under investigation elsewhere; this branch does not modify that effort.

Unconditional epoch memoization is **not** valid. The compiled test uses two owners of the identical shared Later with `random_int`; seed 1 must produce 269761 and 853505, not one cached value. A representation that elides the continuation can also break structural equality: `shared == shared` for `mk_sig (wait c)` and `s == s` for `0 :: shared` both evaluate to false because closure equality returns false. The new compiled native and Wasm differential tests preserve both results. A new tag or compact field layout needs equality, refcount, reset/reuse and alias tests. No representation or semantic optimization was attempted here.

## Verification and further experiments

The tested code uses normal compiler output and the actual runtime entry point `rz_step`. Native:

- All 185 normal Dune tests passed.
- Deterministic traces and nested-step rejection matched scan in 15 scheduler configurations.
- ASan, UBSan and leak checks passed three seeds of 20,000 inputs for each configuration. The same deterministic and churn traces also matched on production GCC `-O3` binaries without runtime counters.
- The focused ready-block probe matched scan across 4,511 events, including transient results, surviving sources and dependents, address reuse, mutations while pending marks exist, and failure at a later block allocation after partial survivor registration. The deferral probe checks that no block moves occur during an event containing only temporary results. Existing baseline tests still cover intra-callback slot changes, splits, merges and redistributions.
- The stable-tail probe covers matching and changed waits, role changes, sync, source retirement and fallback, including ascending and descending keys with channel heads and failure of a new head allocation after allocating its edge. Additional sanitizer runs execute compiled sparse, scattered, dense and rewire benchmarks.
- The compiled model tests shared effectful Later evaluations and closure equality. Wasm differential traces compare the same model against scan for deterministic cases and three 20,000-input churn seeds across 13 Wasm configurations.

The [native production](results/production-reviewed.log), [sanitizer](results/differential-reviewed.log), [block](results/blocks-final.log), [normal](results/normal-final.log) and [Wasm differential](results/wasm-differential-reviewed.log) logs are retained. No C runtime refinement proof or hardware-counter diagnosis is claimed. Counted native output checks and production differential builds exercise behavior; they do not establish that every intermediate output of each uninstrumented timed benchmark binary was identical.

Further work, in priority order:

1. Carry deferred block registration forward as an independent opt-in patch and measure real application graphs under more machine conditions. Compare mode 3 with the same singleton guard and assess adaptive scan fallback for dense fan-out. Keep same-event order and allocation-failure suffix semantics as acceptance tests.
2. A mode-3 analogue might defer assigning order labels to temporary results. Its relabel walk currently uses the full linked heap. It needs a proof or test that assigning survivor labels cannot disturb the pending binary queue.
3. Avoid rebuilding changed wait edges on singleton rewires by preserving the edge allocation and relinking its target. Channel-head growth, deletion of the final head, failed allocation and source ownership make this more involved than singleton decoding. Measure first.
4. For `sync` clocks, resume the general collector at the already discovered sync node instead of walking preceding LaterApp nodes twice. Measure deep LaterApp chains and normalized duplicate branches before adding complexity.
5. Investigate specialization of the known `mk_sig` continuation while retaining per-owner evaluation and closure-sensitive equality. Review alongside, but do not merge into, the independent destination-passing effort. Do not remove the outer tick check for indexed candidates until exact candidate membership, retirement, rewiring and watch semantics are established.

## Council review

Both reviewers independently inspected the same runtime, tests and measurements. The initial review of `2d910dd` scored 8.4 (Astra) and 8.3 (Sol). The first candidate review of `4868272` scored 9.1 and 8.8. It prompted the descending-key and channel-head failure tests, production differential checks, explicit rejection of unsupported singleton modes, and additional combined-guard comparisons.

The final review of `c596eed9bea8c493988349840f1a3e133959aaf5` scored **9.3 (Astra) and 9.2 (Sol)**. Both exceed the 9.0 review threshold. Neither identified a blocking correctness issue. Both recommended independent opt-in review of deferred block registration and retaining singleton refresh as an option. Both identified the standalone deferral scattered p95 regression as worth emphasizing; it is now included above. No runtime changes followed the final review. No separate Sol loop was needed because the Council follow-up resolved the coverage findings without changing runtime behavior.

## Reproduction

Use a working opam switch, GCC, Node.js 24, Emscripten 4.0.10, Chromium and installed web dependencies. The original local setup used OCaml 5.3.0 and Dune 3.20.2. The scripts create scratch build directories, do not change permission modes and do not contact a remote Git branch. Run timing trials serially on an otherwise idle CPU.

```sh
opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
opam exec -- bash src/test/run_scheduler_tests.sh --production
bash experiments/ready-blocks/test-blocks.sh

taskset -c 4 python3 experiments/ready-blocks/bench.py \
    --modes 0 3 3-stable 3-single 4 4-heads 4-stable 4-heads-stable \
    4-single 4-defer 4-defer-stable 4-defer-single 4-heads-defer-single \
    --repetitions 12 --raw-samples --output /tmp/rizzo-matrix.json

for cpu in 4 2; do
    taskset -c "$cpu" python3 experiments/ready-blocks/bench.py \
        --modes 4 4-stable 4-single 4-defer 4-defer-stable 4-defer-single \
        --case stable-sparse --case stable-scattered --repetitions 24 \
        --event-multiplier 8 --raw-samples --output "/tmp/rizzo-wall-$cpu.json"
done
taskset -c 4 python3 experiments/ready-blocks/bench.py \
    --modes 4 4-stable 4-single 4-defer 4-defer-stable 4-defer-single \
    --case stable-sparse --case stable-scattered --repetitions 24 \
    --event-multiplier 8 --cpu-clock --raw-samples --output /tmp/rizzo-thread.json

taskset -c 4 bash experiments/stable-tail-council/profile-native.sh /tmp/rizzo-profile
taskset -c 4 bash experiments/stable-tail-council/run-wasm.sh /tmp/rizzo-wasm.json --cold-samples 2
bash experiments/stable-tail-council/run-wasm-differential.sh
npm --prefix web ci
taskset -c 2,4 bash experiments/stable-tail-council/run-browser.sh /tmp/rizzo-browser
```

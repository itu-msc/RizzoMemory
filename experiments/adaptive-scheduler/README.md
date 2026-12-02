# Adaptive scheduler research

## Scope and mechanism

Branch `dot/rizzo-adaptive-scheduler` starts at the local combined frame-limited experiment `5c7d403`. No parent branch or remote changed. Compiler policy is held at eager for this study. The default remains static scan (scheduler 0) and all runtime opt-ins remain off. See [combined frame report](../combined-frame/README.md), [scheduler modes](../README.md), and [earlier stable-tail measurements](../stable-tail-council/README.md).

The old mode 2 uses a limit of one eighth of the starting heap size (minimum 64) on **simultaneously pending** candidates and retains the original eager subscription maintenance. A narrow chain can process many candidates without reaching that limit. This test does not assume that limit predicts the crossover with modern mode 4.

The independent opt-in `RZ_HEAP_SCAN_BUDGET` works only with mode 4. Zero retains static ready blocks. Positive percentages (5, 10, 20, 40, 80 in this study) process at most ceil(starting live signals × percentage / 100) wait and dependent edges. The next observed edge causes fallback before the runtime processes it. Each visited edge costs one unit, including collisions, duplicate wake attempts and owners before the current cursor. There is no heap traversal, per-channel allocation, extra signal field or index rebuild for the decision. The budget is a single per-event counter. Negative one forces the existing indexed runtime to scan the entire event with the index still maintained, to measure the cost of maintaining the index separately from queue work.

During seeding, fallback clears pending ready bits and scans from the head. During publication, fallback clears pending bits and scans from the current owner's successor after survivor registration, without advancing any prefix owner again. Existing index-allocation failures retain their prior disable-and-scan behavior. The counter does not change clock predicates or order. [Runtime](../../src/runtime/heap_index.h) · [Ready bit clearing](../../src/runtime/heap_blocks.h).

The candidate is deliberately simple. It spends part of the indexed work before making the decision. A threshold is not a prediction of actual CPU time. The forced indexed scan measures what is possible when the decision is made before any seeding, without pretending that dropping or rebuilding an index is free.

## Count first

The actual compiled dashboard uses 256 panels and 1,537 signals. Sweep 1, 2, 4, 8, 16, 32, 64, 128 and 256 groups, so local inputs and selectors reach 256 through one panel. Every eighth event is a global update and every eighth is a miss; two are selector changes, four local inputs. The sweep holds panel count fixed, but history occupancy differs as panels receive different numbers of inputs. Three small dashboards (7, 49 and 193 live signals), actual todo (2 signals), and actual counter/list (7 signals) test small graphs. The same compiled app driver checks values, order and updated flags at every event, and collects per-event advances, scan/candidate visits, wait/dependent edge visits, enqueues, order/tree work and discarded candidates in counted builds. The dashboard oracle traverses the whole graph outside the timer, so it can warm the next event's working set. [Source and oracle](../combined-frame/app-driver.c) · [Benchmark](../combined-frame/bench.py).

The native count matrix has 308 pairs (22 runtime configurations × 14 workloads), including static scan, scan+destination, mode 2, delta, delta+singleton+destination, ready blocks and combined opt-ins, all five budgets with and without deferred singleton destination, forced indexed scan, and selected channel-head combinations. The Wasm/Node count subset has 102 pairs; 30 native sanitized pairs cover five workloads and six configurations. All per-event outputs and advances agree within each case. The [analysis](analyze.py) checks each measured revision's source/runtime hashes and exact compiled scheduler flags including budget. The 102 native/Wasm and 30 native/sanitized comparisons match **all recorded per-event scheduler counters** and comparable allocation/RC counters. Native and Wasm generated C hashes match. [Count comparison](results/count-comparison.txt).

Mean advances as a fraction of starting live signals in the 256-panel sweep: 43.7%, 22.9%, 12.5%, 7.3%, 4.7%, 3.4%, 2.8%, 2.4%, 2.3%. It is not a uniform fanout distribution; e.g. the 32-group workload includes 257 advances on a global tick, 0 on a miss, 8 to 40 on local inputs, and 32 on a selector. The dense workload's local updates can cause 256 or 1,280 advances with the same 256 wait edges, depending on the selected branch. Direct wait fanout alone is insufficient.

| Dashboard | Budget | Seed / notify scan events | Discarded candidates | Scan visits | Candidate visits |
| --- | ---: | ---: | ---: | ---: | ---: |
| One group | 5% | 192 / 32 | 17,216 | 344,256 | 32 |
| One group | 10% | 192 / 32 | 34,464 | 344,256 | 32 |
| One group | 20% | 0 / 128 | 30,720 | 184,736 | 33,312 |
| One group | 80% | 0 / 64 | 768 | 4,736 | 168,096 |
| Eight groups | 5% | 0 / 160 | 4,736 | 162,816 | 9,632 |
| Eight groups | 10% | 0 / 96 | 4,960 | 53,696 | 20,064 |
| Eight groups | 20% | 0 / 0 | 0 | 0 | 28,704 |
| 32 groups | 5% | 0 / 32 | 2,432 | 49,152 | 5,152 |
| 32 groups | 10% | 0 / 32 | 4,896 | 49,152 | 5,152 |
| 32 groups | 20% | 0 / 0 | 0 | 0 | 13,344 |

Plain mode 4 in each case visits every actual candidate, and no scans occur. The forced indexed scan visits 393,472 signals per replay, irrespective of group count. It retains the same 135,728 bytes of requested setup index allocation as mode 4 (scan mode 0 has none). On the dense replay it still requests 2,209,184 mallocs vs 2,192,800 in mode 0. Scan with an index is not static scan. Neither budget nor forced scan changes allocation or reference-count counts relative to the same ready-block options in these runs.

The actual Wasm workbook (18 builds) passed 1,804 batches and 36 lifetimes per counted and production build, with equal event digests and asserted flags. At 1,280 rows, stable-dense has 15,372 candidate visits and 24 wait-bucket visits over 12 steps. Budget 5% discards 5,364 pending candidates after the global source has advanced and visits 107,520 signals by scan. Budget 10% discards 10,740 and scans the same suffix. Budget 20% never switches. High-rewiring has 15,360 candidate and wait-edge visits; budgets 5% and 10% switch during seeding, discard 5,388 and 10,764 candidates respectively, then walk the entire heap. On sparse replay, none of the budgets switch (280 candidate visits for 60 steps). Mixed workload budget 5% switches 24 times out of 80 steps; 20% never switches. [Workbook counts and exact flags](results/workbook-counts.json.gz).

An initial workbook run passed all event digests but stopped at a stale assertion requiring zero scan visits in every ready-block mode. It was a test-runner assumption, not a runtime divergence. The corrected revision checks budget phase counts and index failures separately and reran the full matrix. The initial log is retained.

## Correctness

- Normal compiler suite: 186 tests passed with defaults, and 186 passed with ready blocks, deferred singleton, destination, channel heads, budget 20%. The GCC wrapper recorded 30 invocations.
- Native ASan/UBSan and production differential: 60 distinct compiled settings each (27 prior plus 33 budget/force combinations including heads on/off), deterministic traces, nested-step rejection, three 20,000-event churn seeds and the compiled destination/effect checks. The dense fixture explicitly checks fallback during notification and seeding, preservation of the index, newly created signals, and a later disjoint input. Existing effectful shared Later, equality, source retirement and allocation failure tests remain in scope. [Sanitizer](results/native-differential-reviewed.log) · [Production](results/native-production-reviewed.log).
- Wasm: 55 modes (22 prior plus 33), deterministic and three 20,000-event seeds with exact compiled flags and compiled effect checks. [Wasm](results/wasm-differential-reviewed.log).
- Initial Council identified a valid 45% budget rejected by the fixture's hard-coded 40% expectation. Commit `ad3c32e` derives expected seed and notify decisions from the fixture's actual wait bucket, dependent count, and start-of-event heap size. The expanded matrices test 1, 5, 10, 20, 40, 45, 50, 80, 99, 100 and forced scan with plain, combined, and heads+combined options. A new failure-injection probe arms an index allocation failure only **after notification-triggered budget fallback**. It asserts that a before-source owner is not revisited, all 160 suffix followers and a later compiled rewire receive the expected head, the index disables without a second fallback, and the next event reaches the changed channel on scan. The probe executes in 24 positive-budget configurations through 80%, native and Wasm. The original count/timing builds remain unchanged; only tests and analysis changed after measurement.
- Native/Wasm app counts and actual workbook as above. No new browser DOM timing or browser end-to-end test in this scheduler-specific study.

## Native timing and crossover

The compiler lane explicitly released the quiet window after its own timing at 21:59:56. Our native window ran from 22:00:12 to 22:02:04 on 2026-12-02, followed by the Wasm wrapper until 22:03:16. Both pinned measured processes to logical CPU 4, Ryzen 5 8600G. GCC 14.2.0, `-O3 -std=c11`. The first complete counts preceded timing; the timing invocation checks and times each workload in turn. The 308 repeated native count pairs match the first matrix including all per-event counters, actual configuration and generated C hash. Twelve runs per mode and workload, rotating the starting variant and reversing on alternate repetitions. The raw samples retain every event position and duration. The rotation does not cover all 22 positions, and only six distinct variants run first across the twelve repetitions. Timer is monotonic wall time around `rz_step`; the oracle and input construction are outside it. This is one machine and one window, so small differences are not evidence of reproducible gains. [Timing archive](results/native-timing.json.gz) · [Per-event analysis](results/analysis.txt) · [Timing window](results/timing-window.log).

Median of run means, µs/event. All modes in this table enable destination passing. Delta uses singleton refresh. Mode 4 columns use deferral and singleton refresh, with heads off. Scan-index retains the ready-block index but never seeds a ready queue. Budget numbers are tested independently, not a proposed default.

| Groups / workload | Scan 0 | Delta 3 | Ready 4 | Scan-index | Budget 5 | Budget 10 | Budget 20 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 1 | 158.669 | 187.904 | 177.112 | 168.145 | 168.249 | 168.192 | 167.909 |
| 2 | 86.734 | 98.112 | 97.322 | 95.413 | 95.546 | 95.575 | 93.650 |
| 4 | 51.674 | 53.981 | 54.809 | 57.471 | 54.652 | 54.624 | 55.112 |
| 8 | 34.300 | 31.464 | 32.371 | 38.619 | 33.949 | 32.651 | 32.255 |
| 16 | 24.211 | 19.737 | 20.140 | 27.920 | 20.516 | 20.649 | 20.233 |
| 32 | 18.883 | 13.471 | 13.211 | 22.003 | 13.711 | 13.928 | 13.176 |
| 64 | 16.315 | 10.337 | 10.406 | 19.247 | 10.864 | 11.023 | 10.299 |
| 128 | 15.081 | 8.837 | 8.857 | 17.909 | 9.170 | 9.270 | 8.858 |
| 256 | 14.708 | 8.053 | 8.059 | 17.401 | 8.401 | 8.473 | 8.014 |
| One-panel dashboard | 0.662 | 0.708 | 0.727 | 0.725 | 0.703 | 0.703 | 0.693 |
| Todo | 1.480 | 1.509 | 1.532 | 1.539 | 1.511 | 1.507 | 1.503 |
| Counter/list | 0.356 | 0.393 | 0.389 | 0.390 | 0.401 | 0.392 | 0.392 |

At 256 panels, static scan with destination wins for one to four groups, where the mean advance fractions are 43.7%, 22.9% and 12.5%. The indexed modes win at eight groups (7.3%) and below. Those are replay-level crossovers, not a universal fraction threshold. Small dashboards of 49 and 193 signals instead favor static delta with destination (0.964 and 1.589 µs vs scan+destination 1.174 and 2.328). Todo and counter/list are too small to justify indexed readiness on this replay.

Compare the same event positions with the same 1,537-signal graph. In the one-group workload a local event on the inactive branch advances 256 signals and takes 24.305 µs in static scan+dest vs 22.871 in combined ready blocks. The global event advances 257 and takes 88.694 vs 98.901 µs. Nearly identical advance fraction, opposite relative performance. The local-active event advances 1,280 and takes 288.991 vs 327.587 µs. A miss takes 12.043 vs 0.044 µs. Fanout, clock complexity, owner placement, and the cost of evaluating continuation bodies all matter; a whole-heap fanout ratio cannot capture all these cases. In the eight-group workload 32 advances favor ready blocks (3.286 vs 11.546 µs), 128 advances are nearly tied (39.315 vs 39.261), and 257 global advances favor scan (88.866 vs 80.276). This is a useful measured range, not a calibration guaranteed elsewhere.

The budget can help dense mode 4 relative to itself. Combined budget 20 has a 167.909 µs median vs 177.112 for static combined in the one-group case, and 93.650 vs 97.322 for two groups. Both remain slower than static scan+destination. From four groups onward the best observed positive budget is within about 1% of the best indexed static configuration in several cases; high budgets often never switch. No robust adaptive advantage appears. In plain mode 4, budget 20 lowers dense median to 185.889 vs 193.455; scan alone is 162.896. The old mode 2 takes 189.853 on one group, 109.091 on two, 59.365 on four, 34.698 on eight, and 14.928 on 32; it is not the best static or adaptive option here.

Pooled p95, µs (these mix event types). One-group combined mode 4 is 337.072, budget 5 is 312.293, budget 20 is 320.962, static scan+dest 298.522. Eight-group: 94.141 / 95.531 / 92.211 / 85.781 respectively. 32 groups: 71.280 / 73.980 / 71.051 / 66.671. This experiment does not explain the earlier scattered/dense tail outliers.

### Cost of switching

The measurement compares the same event positions in the adaptive and forced-index-scan executables. This is a net cost, not an isolated timer for queue clearing. For seeding fallback the scan covers the same full heap, so the difference includes partial edge lookup/enqueue and clearing. For notification fallback the scan covers a suffix, and the difference includes prefix work saved or spent.

| Case, combined options | Phase | Events | Median paired net delta vs indexed scan, µs | Delta vs static ready blocks, µs | Mean discarded |
| --- | --- | ---: | ---: | ---: | ---: |
| One group budget 5 | seed | 192 | +1.150 | -11.919 | 77 |
| One group budget 10 | seed | 192 | +1.276 | -12.081 | 154 |
| One group budget 20 | notify | 128 | +5.780 | -16.266 | 240 |
| Two groups budget 20 | notify | 128 | +4.689 | -4.777 | 74.5 |
| Eight groups budget 5 | notify | 160 | -1.415 | +2.263 | 29.6 |
| 32 groups budget 5 | notify | 32 | -0.241 | +2.805 | 76 |
| 32 groups budget 10 | notify | 32 | +2.944 | +4.813 | 153 |

Dense fallback can avoid later candidate processing, but the index maintenance remains. In the one-group combined case forced indexed scan still costs 168.145 vs 158.669 for true scan+destination. In the sparse case it costs 22.003 vs 18.883 for true scan. A threshold of 5% causes 32 unnecessary switches on the 32-group case; here the global update remains faster without switching than with the charged prefix. The measurements do not establish how much comes from individual CPU microarchitectural effects.

## Actual Wasm workbook timing

Pinned Node and Emscripten 4.0.10. Twelve builds, both sparse and dense replay, 21 warm samples and two cold per scenario/size. Each run again verifies the actual configured flags and outputs. The 192 common workbook case/variant counter snapshots match the earlier count-only run exactly. The generated C, runtime source hashes, semantic digests and JS loader hashes match; the separately built Wasm file hashes differ. Generated C includes `__FILE__` diagnostics and the builds used different temporary paths, a plausible explanation that was not established by binary comparison. Both build manifests preserve the exact artifact hashes; same bytes are not claimed. Node reports one available CPU.

Median warm core replay milliseconds at 1,280 rows. Every column enables destination passing.

| Workload | Scan+dest | Delta+single+dest | Ready+defer+single+dest | Indexed scan+combined | Budget 5+combined | Budget 20+combined |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse | 3.735 | 0.106 | 0.133 | 5.173 | 0.128 | 0.132 |
| Dense | 3.295 | 3.012 | 3.438 | 3.364 | 3.586 | 3.336 |
| Stable-dense | 3.050 | 2.768 | 3.224 | 3.137 | 3.273 | 3.143 |
| High-rewiring | 4.285 | 4.963 | 5.340 | 5.149 | 5.100 | 5.175 |
| Mixed | 11.192 | 8.851 | 9.321 | 14.578 | 9.310 | 9.044 |

At 1,280 rows budget 20 never switches in these five cases, so variations in measured timing do not demonstrate gains from switching. Budget 5 on stable-dense adds enough discarded queue work to be slower than either forced indexed scan or static combined mode. High-rewiring budget 5 is faster than static combined ready blocks but scan+dest still wins; mixed budget 5 is nearly tied with static combined and loses to delta. The delta+single+dest configuration wins four of these five scenarios among the twelve measured builds. At 1,280 rows, mixed p95 in the same column order is 11.343, 8.984, 9.602, 14.770, 9.455 and 9.251 ms. With 21 samples the p95 is the second-highest, so tail differences require more sampling. No new browser timings. [Timing](results/workbook-timing.json.gz) · [Count-only](results/workbook-counts.json.gz) · [Build manifests](results/workbook-timing.json.builds.txt).

## Cheap indicators and next steps

- A head with a maintained direct waiter count could choose before seeding in constant time after the hash lookup; without channel heads the bucket may contain collisions. Direct counts cannot predict transitive updates. The workbook stable-dense first source and dashboard global source start with one matching wait but wake a large dependent list. Keeping an exact count on every source or channel adds maintenance and memory; it would estimate immediate fanout only, not unique reachable owners or clock/evaluation costs.
- The edge budget requires no per-signal or per-channel state, but already spends ready-queue work before switching. In a long chain a simultaneous pending count can stay small even when many owners advance. Counting total advances or edges catches this at the cost of a check per unit of work.
- An offline predictor in [analysis.txt](results/analysis.txt) chooses either static queue or forced indexed scan for each dashboard event using the last actual advance count for that channel. A cold channel chooses the queue. This estimates the potential of a simple cached fanout heuristic; it does not measure cache lookup/update/advance-count overhead, startup, invalidation, or any effects of different traversal on future cache state. For combined mode in one group, median per-position sample costs average 175.203 µs for queue and 167.218 for indexed scan, with an impossible oracle choosing the cheaper of those two for each event at 164.232. A historical 5% or 10% threshold estimates 165.970, yet true static scan estimates 157.723 using the same per-position median estimator (158.669 median of the actual run means). For two groups the ideal is 90.723 vs queue 96.099 and indexed scan 94.114; historical 10% estimates 90.932. At eight groups the ideal is 31.728 vs queue 31.870 (<0.5% headroom), and at 32 groups ideal 13.033 vs queue 13.057 (<0.2%). These are sums of per-position medians, not measurements of a new scheduler. A predictor with cache/rewiring overhead is unlikely to repay itself on those sparse graphs; do not tune and ship on this trace.
- A count of installed waiters or last fanout is cheap to read if stored, but observation and update costs still matter. A runtime policy that actually drops and rebuilds the index would need new allocation, block ordering and ownership work proportional to graph size; no such cost is measured here. The forced-index-scan control deliberately avoids that rebuild. The simpler alternative is to measure each application and select a static mode at configuration level. Scan+destination wins dense dashboard and tiny todo/FRP, but delta+singleton+destination wins the dense and stable-dense workbook. Density alone would select the wrong mode there. Keep static selection until a mixed workload demonstrates a repeatable adaptive advantage. Preserve current defaults. No general adaptive policy merits default integration on this evidence.

## Council review

Astra (9.5/10) and Sol (9.4/10) independently approved `c0460f6b85272889be7a7e8b31f5d342e9e40e5a` as a local research experiment, not as a production adaptive scheduler. Both reproduced the archived analysis and verified the expanded configuration and failure-test coverage from source and logs. Neither found a material runtime defect. The final minor rounding correction is included in the table. The reviewers did not rerun the builds or timings.

## Reproduce

Use the same opam and Emscripten setup as the parent reports. Native and Wasm commands record exact configuration and hashes. The positive percentages are sweep values; no threshold is production recommended.

```sh
# Native count matrix, then coordinated timing of exactly the same 22 modes/14 cases.
read -ra args < experiments/adaptive-scheduler/results/count-args.txt
python3 experiments/combined-frame/bench.py --reuse eager "${args[@]}" --output /tmp/adaptive-native.json
python3 experiments/combined-frame/bench.py --reuse eager "${args[@]}" --repetitions 12 --cpu 4 --output /tmp/adaptive-timing.json
# Wasm app count subset (17 modes, six cases):
modes=(0 0-dest 3 3-single-dest 4 4-defer-single-dest 4-budgetscan 4-budget5 4-budget10
       4-budget20 4-budget40 4-budget80 4-budgetscan-defer-single-dest
       4-budget5-defer-single-dest 4-budget20-defer-single-dest
       4-budget80-defer-single-dest 4-budget20-heads-defer-single-dest)
args=(); for mode in "${modes[@]}"; do args+=(--mode "$mode"); done
python3 experiments/combined-frame/bench.py --reuse eager --wasm "${args[@]}" \
  --case dashboard-g1 --case dashboard-g8 --case dashboard-g32 --case dashboard-small8 \
  --case todo --case web-frp --output /tmp/adaptive-wasm.json
python3 experiments/combined-frame/bench.py --reuse eager --sanitize \
  --mode 0 --mode 4 --mode 4-budget5 --mode 4-budget20 \
  --mode 4-budget80-defer-single-dest --mode 4-budget20-heads-defer-single-dest \
  --case dashboard-g1 --case dashboard-g8 --case dashboard-g32 --case todo --case web-frp \
  --output /tmp/adaptive-sanitized.json
RZ_TEST_ADAPTIVE=1 opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
RZ_TEST_ADAPTIVE=1 opam exec -- bash src/test/run_scheduler_tests.sh --production
RZ_TEST_ADAPTIVE=1 bash experiments/stable-tail-council/run-wasm-differential.sh
opam exec -- dune runtest --force
# All-on normal suite: use the parent GCC wrapper, adding -DRZ_HEAP_SCAN_BUDGET=20.
read -ra args < experiments/adaptive-scheduler/results/workbook-args.txt
bash experiments/combined/run-wasm.sh /tmp/adaptive-workbook.json "${args[@]}"
modes=(scan scan-dest delta delta-single-dest ready-blocks deferred-single-dest
       budgetscan budget5 budget20 budgetscan-deferred-single-dest
       budget5-deferred-single-dest budget20-deferred-single-dest)
args=(); for mode in "${modes[@]}"; do args+=(--mode "$mode"); done
taskset -c 4 bash experiments/combined/run-wasm.sh /tmp/adaptive-workbook-timing.json --timing "${args[@]}"
python3 experiments/adaptive-scheduler/analyze.py /tmp/adaptive-native.json \
  --wasm /tmp/adaptive-wasm.json --sanitized /tmp/adaptive-sanitized.json --timing /tmp/adaptive-timing.json \
  --workbook /tmp/adaptive-workbook.json /tmp/adaptive-workbook-timing.json
```

Run timing only during an agreed quiet window. Do not treat timings collected by incidental counted/plain correctness checks as performance evidence.

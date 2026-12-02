# Combined scheduler and destination experiment

## Scope

This local branch combines `b5578df` (deferred blocks and singleton refresh) with `59f960a` (destination passing from `9ca71aa`, hardened at `600f49c`). The merge commit is `25219406764b92a1e3be0b3f02198e8c69fe168c`. This merge did not move either parent branch. The separate compiler lane can continue advancing from its original destination branch. No published branch, compiler default or scheduler default changed.

Related reports: [stable-tail Council](../stable-tail-council/README.md), [destination stepping](../destination-passing/README.md), [destination Council and refinement limits](../destination-passing/council-review.md).

The runtime merge applied without code conflicts. The conflict in the scheduler test driver was resolved by passing independent flags to both sets of tests. The outer advance owns the staged head and tail until publication. The existing source retirement and deferred survivor registration happen in the same order as for ordinary boxed results. A staged signal result never enters the heap; any real nested survivor does. When the index fails during a refresh, the staged result is already installed and the scheduler scans the remaining suffix. The targeted compiled test checks a descending-key rewire, index allocation failure, subsequent input on the replacement channel, update flags, empty heap and destination hits.

## Configurations and measurement

The day-to-day defaults remain scheduler 0, destination 0, defer 0, stable-tail 0, channel heads 0. The factorial comparison fixes scheduler 4 and channel heads 0, varying destination, deferral and singleton refresh independently. Stable-tail 1 is the original guard; 2 is the one-pass singleton refresh. Additional scan, delta, original-guard and all-on (including channel heads) configurations act as controls. The native profiling driver checks each executable's actual five macro values and records its generated C, source and runtime hashes. The Wasm workbook verifies its exported scheduler mode and encoded experiment flags in both production and counted builds.

The six compiled native workloads exercise sparse and dense `mk_sig`, sparse and dense `map`, a mixed select/watch/switch/accumulation graph, and list-heavy maps. The counted driver checks every head, update flag and signal count against the workload oracle and compares digests to the plain binary and prior baseline. Allocation counts use the same aligned-prefix profiler as the destination experiment. Metadata and driver oracle allocations are excluded. Requested bytes are target-specific, not allocator resident bytes. Index work is counted separately. Wasm uses the same compiled model and checks counters in Node; the spreadsheet workbook supplies a separate realistic compiled graph and oracle.

## Measured counts

The [native count matrix](results/native-reviewed-counts.json.gz) covers 19 configurations and six compiled workloads (114 case/variant pairs). The [sanitized native matrix](results/combined-sanitized.json.gz) matches every event counter. The [Wasm allocation matrix](results/wasm-counts.json.gz) covers the eight mode-4 factorial configurations, scan off/on and mode 4 with all opt-ins including heads (66 pairs). Every shared case matches native digests, actual configuration, stage hits, fresh signal counts, block moves and allocation call counts by kind. Target-specific requested bytes differ in some cases. [Cross-check](results/count-comparison.txt).

Both profilers emitted the same generated C SHA-256, `e55202bdc59db5b467467ad72926a0c20e89b597eca44e5ee980d79ebbb3a6af`. The native and Wasm O3 counts identify clean revision `9e808017bea08071d419a97a21871c3cf589ba26`; the sanitized counts identify `eb724a18cf081162457ac1c16c3be0047322cfe8`. The runtime headers and model are identical. The comparison script verifies each recorded profiler source hash against its recorded Git revision.

Native event-region counts (plain mode 4, deferral only, destination only, combined deferral + singleton + destination):

| Compiled workload | Mode | Fresh signals | Block moves | Allocation calls |
| --- | --- | ---: | ---: | ---: |
| Dense mk_sig | 4 | 114,688 | 2,628,864 | 573,440 |
| | 4-defer | 114,688 | 0 | 573,440 |
| | 4-dest | 0 | 0 | 458,752 |
| | 4-defer-single-dest | 0 | 0 | 458,752 |
| Dense map | 4 | 229,376 | 5,252,368 | 1,261,569 |
| | 4-defer | 229,376 | 0 | 1,261,568 |
| | 4-dest | 0 | 0 | 1,032,192 |
| | 4-defer-single-dest | 0 | 0 | 1,032,192 |
| Mixed | 4 | 35,328 | 838,930 | 233,728 |
| | 4-defer | 35,328 | 4,544 | 233,728 |
| | 4-dest | 512 | 11,008 | 198,912 |
| | 4-defer-single-dest | 512 | 4,544 | 198,912 |
| List-heavy | 4 | 114,688 | 2,628,864 | 1,404,928 |
| | 4-defer | 114,688 | 0 | 1,404,928 |
| | 4-dest | 0 | 0 | 1,290,240 |
| | 4-defer-single-dest | 0 | 0 | 1,290,240 |

Dense map's one extra allocation without deferral is a block, not a language object. Destination passing stages 34,816 of the 35,072 mixed advances; 512 fresh signals remain. Deferral removes 6,464 of the 11,008 residual moves. The combined variant still records 44,800 singleton-guard nodes and 51,200 collector nodes in the mixed workload, versus 96,000 collector nodes without the guard. It traverses the same total number of clock nodes in that case, but avoids the general collector/patch work for the simple paths. With channel heads enabled as well, mixed records one extra 24-byte native index allocation. No default decision follows from that.

The 1,280-row compiled Wasm workbook is a second graph with a distinct oracle. All 16 configurations match event digests across 1,804 batches and 36 lifetimes per production/count build. The test reads the actual compiled flag bitmask, not just artifact directory names. Destination passing stages every advance in the listed workbook replays:

| Workbook replay | Destination hits | Plain block moves | Destination only | Combined |
| --- | ---: | ---: | ---: | ---: |
| Stable dense | 15,372 | 353,520 | 0 | 0 |
| High rewiring | 15,360 | 352,920 | 0 | 0 |
| Mixed | 30,924 | 710,204 | 0 | 0 |

The staged destination consumes the entire block-move opportunity on these workbook graphs. Singleton refresh still reduces collector visits on stable dense (30,744 to zero) and mixed (102,936 to 82,160); high rewiring remains at 61,440 visits because the selected-cell continuation's clock is a sync. [Workbook results](results/wasm-verify.json.gz), [build manifest](results/wasm-builds.txt), [verification log](results/wasm-verify.log).

## Verification

- All 186 normal tests passed with defaults off and with scheduler 4, destination 1, defer 1, singleton 2 and heads 1. The all-on compiler wrapper was invoked 30 times; it passes explicit flags to the actual GCC subprocess. [Off](results/normal.log), [on](results/normal-all-confirmed.log), [wrapper log](results/normal-all-gcc.log).
- All 27 distinct native configurations passed three 20,000-event seeds under ASan/UBSan/leak detection and production O3 without runtime counters. Both native binaries also report and check their exact configuration before each trace; the full runs were repeated after the Council correction. The destination probe runs with counters in both invocations to verify staging as well as semantics. It includes nested survivors, source retirement, successful/failed reset, recursive fallback, structural equality, seeded independent effects and the new staged rewire failure. [Sanitized](results/sanitize-final.log), [production](results/production.log).
- Existing block probes passed 4,511 events. The 8,192-owner dense probe matched all five counted modes with zero block moves for both destination and deferral. [Block trace](results/blocks.log), [dense probe](results/dense-probe.json.gz).
- The initial Wasm differential runner missed stable-tail flags for five names ending in `-dest`, yielding 18 distinct configurations under 22 labels. The Council caught this coverage error. Commit `3756868` parses whole option tokens and verifies both executable configurations via `--configuration`. The corrected trace and seeded effect replay passed three 20,000-event seeds for 22 distinct Wasm variants; the all-on case reports scheduler 4, destination 1, defer 1, singleton 2, heads 1. The independent allocation and workbook matrices were unaffected. The [initial mislabelled log](results/wasm-differential-initial-mislabelled.log) is retained as evidence of the error. The exact five cursor effects match native; Emscripten's Node console flush appends one newline to the last line. [Log](results/wasm-differential-final.log).
- The actual web production entry point passed 35 Playwright tests in each of six configurations (210 tests), including scan, ready blocks, destination, deferred singleton, both and all-on with heads, plus Wasm smoke and workbook core suites. [Browser build/test logs](results/browser/).

No C refinement proof, uniform stack bound or equivalence under allocation exhaustion is claimed. The destination branch's GCC recursion-depth caveat still applies.

## Interaction

Destination passing removes the entire eligible temporary signal construction, which also avoids the block insertion and removal work targeted by deferral. Therefore the timing gains from the two separate experiments cannot simply be added together. The mixed workload retains boxed results and surviving nested signals; those are precisely where deferral can still remove work. Singleton refresh operates on the new owned tail independent of whether the result was staged or boxed. It does not eliminate the language-level allocation of the tail or cache the Later application.

The original dense p95 outlier is not resolved by this argument. The earlier repeat had all 39 samples at or above the combined variant's dense p95 in a single process rotation, while standalone deferral also had a scattered p95 regression. That supports run-level variability as a hypothesis, not proof of noise. The original regression did not reproduce in the new dense trials below. That is evidence against a repeatable large regression under this particular configuration, not evidence that the original outlier was harmless or that all latency regressions are resolved.

## Coordinated timing

The frame-limited compiler lane confirmed its own timing finished at 21:02:36 local on December 2, 2026. This lane ran its serial timing window from 21:02:54 to 21:06:18, then explicitly released the window. The compiler lane agreed to avoid heavy compilation and tests during it. This coordination does not establish absence of other host/VM variability. [Window log](results/timing-window.log).

All timings use clean revision `b5002e1116b4b95dcf509d9197033e0d543ab55f` before the later differential test-driver correction. The runtime and compiler code are unchanged by the correction. Native uses GCC 14.2.0 at `-O3 -std=c11`, CPU 4, 24 serial rotations across 19 configurations. The profiler compares every event's checked output outside its timed region. Raw event times are saved; run-mean medians are not pooled individual-event medians.

Median of run means, microseconds per event:

| Compiled workload | Scan | Delta | Ready 4 | Defer | Singleton | Defer + singleton | Destination | Combined |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse mk_sig | 18.884 | 2.506 | 3.131 | 2.667 | 2.987 | 2.519 | 2.407 | 2.329 |
| Dense mk_sig | 55.417 | 83.322 | 90.110 | 78.127 | 87.137 | 74.512 | 71.201 | 69.040 |
| Sparse map | 36.794 | 5.349 | 6.635 | 5.781 | 6.468 | 5.485 | 5.334 | 4.968 |
| Dense map | 118.481 | 191.266 | 194.034 | 170.059 | 188.915 | 160.663 | 157.158 | 146.291 |
| Mixed | 58.779 | 78.259 | 83.790 | 76.510 | 81.306 | 74.053 | 73.444 | 69.208 |
| List-heavy | 152.771 | 190.100 | 194.948 | 182.530 | 193.200 | 178.583 | 179.652 | 174.046 |

Combined paired mean-time reduction relative to ready 4: 25.7%, 23.3%, 25.4%, 24.7%, 17.2%, 10.7% in table order. Relative to destination alone: 3.5%, 3.3%, 6.5%, 6.6%, 6.2%, 3.5%. Destination alone already removes all measured block moves in four stable cases and the list-heavy case. Deferral alone with destination can be slightly slower: list-heavy median 184.880 µs versus 179.652 µs without deferral. The combined guard's incremental gain is not a second allocation reduction. Scan still wins the dense, mixed and list-heavy native cases even compared with all-on ready blocks. All 114 counted profiles in the timing invocation match the earlier untimed profiles. All 2,736 timed runs retain their individual event samples. [Native timing raw data](results/native-timing.json.gz).

The 8,192-owner compiled dense retest repeats the original stable-tail workload, with the current generated C and runtime. Individual event median / pooled nearest-rank p95, µs, across 24 rotations:

| Mode | Wall time | Thread CPU time |
| --- | ---: | ---: |
| Plain 4 | 838.686 / 910.986 | 837.963 / 874.179 |
| 4-defer | 734.896 / 805.225 | 730.424 / 773.348 |
| 4-defer-single | 674.450 / 734.696 | 670.809 / 707.129 |
| 4-dest | 681.185 / 740.165 | 679.774 / 707.749 |
| 4-defer-single-dest | 661.590 / 701.974 | 658.979 / 702.619 |

The previous 1,131.56 µs p95 regression for deferral + singleton versus 859.51 µs for plain 4 did not reproduce in either clock repeat. At or above pooled p95, the three runs with the most tail observations account for 70-92% of wall observations across these modes, and 62-95% of thread CPU observations. Thread CPU time excludes time a thread is descheduled, but clustering persists. The cause is still unresolved; no hardware counters or other machine were available. The original scattered-deferral regression was not retested here. [Wall samples](results/dense-tail-wall.json.gz), [thread CPU samples](results/dense-tail-thread.json.gz).

The same quiet window includes the 16-build actual Wasm workbook comparison at 128 and 1,280 rows, pinned to logical CPU 4. Core replay durations use 21 warm samples and two separate cold samples. Values below are median / nearest-rank p95 of summed core time across each 1,280-row replay, milliseconds:

| Replay | Scan | Delta | Ready 4 | Defer + singleton | Destination | Combined |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse | 3.679 / 3.727 | 0.099 / 0.120 | 0.118 / 0.140 | 0.107 / 0.121 | 0.099 / 0.111 | 0.102 / 0.124 |
| Dense | 3.427 / 3.468 | 3.483 / 3.535 | 4.143 / 4.201 | 3.744 / 4.160 | 3.491 / 3.508 | 3.397 / 3.513 |
| Stable dense | 3.204 / 3.287 | 3.296 / 3.405 | 3.829 / 4.095 | 3.478 / 3.658 | 3.296 / 3.525 | 3.155 / 3.347 |
| High rewiring | 4.610 / 4.661 | 5.761 / 5.820 | 6.400 / 6.478 | 5.861 / 5.951 | 5.366 / 5.554 | 5.265 / 5.389 |
| Mixed | 11.745 / 12.194 | 9.658 / 10.590 | 11.063 / 11.324 | 10.213 / 10.358 | 9.213 / 9.363 | 9.130 / 9.220 |

Combined is slightly slower than destination alone on sparse and has only a modest additional advantage on dense, rewire and mixed. Delta with singleton and destination beats combined ready blocks on stable dense (2.787 ms) and mixed (8.757 ms). Scan and destination beats all ready-block options on high rewiring (4.339 ms). This does not support a single universal scheduler. All timed workbook variants again passed their production and counted traces and actual macro checks. [Wasm timing](results/wasm-timing.json.gz), [build manifest](results/wasm-timing-builds.txt).

## Recommendation

Keep destination passing, deferred registration and singleton refresh independently selectable. Destination passing has the greatest measured extra allocation saving and already eliminates most temporary block maintenance. Deferral is still useful for boxed results and nested survivors; it does not need to be bundled with destination passing. Singleton refresh remains a separate descriptor-work optimization. Native sparse and dense cases, mixed graphs and Wasm replay evidence do not justify promoting a single scheduler or enabling any of these options by default.

Carry the combined tests and evidence forward. Recheck the original scattered-tail regression on another machine and compare any later frame-limited compiler prototype against this exact factorial baseline. Do not add the frame-limited changes to this branch without separate review.

## Council review

The initial independent reviews of `b5002e1` scored 8.6 (Astra) and 8.5 (Sol). Both identified the Wasm differential flag mismatch and the missing all-on normal-suite reproduction command. The corrected runners check actual compiled configurations; the complete differential matrix passed again, and the timing evidence was added after a coordinated quiet window.

Both final reviewers approved `92b85fc33675315d64ab050d3bb36970d627ee92` at **9.6/10**. They independently reproduced the allocation comparisons, native paired reductions, dense tail results and Wasm timing summaries. Neither found a material correctness or coverage issue. The CPU affinity for reproducing the Wasm timings is now explicit below. The scattered p95 regression, hardware cause of the dense outlier, limited Wasm p95 sample size and destination recursion-depth caveat remain open. No runtime or compiler changes followed the final review, so no separate Sol loop was required.

## Reproduction

Use the same compiler, opam switch, Emscripten and browser setup described in the two parent reports.

```sh
opam exec -- dune runtest --force
# Repeat the ordinary compiler-driven suite with all opt-ins.
wrapper=$(mktemp -d)
python3 - "$wrapper/gcc" <<'PYWRAPPER'
import os, sys
fd = os.open(sys.argv[1], os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o700)
with os.fdopen(fd, "w") as f:
    f.write('#!/bin/sh\nexec /usr/bin/gcc "$@" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=1\n')
PYWRAPPER
PATH="$wrapper:$PATH" opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
opam exec -- bash src/test/run_scheduler_tests.sh --production
bash experiments/ready-blocks/test-blocks.sh

modes=(0 0-dest 3 3-single 3-dest 3-single-dest 4 4-dest 4-stable 4-stable-dest
       4-defer 4-single 4-defer-single 4-defer-dest 4-single-dest 4-defer-single-dest
       4-defer-stable 4-defer-stable-dest 4-heads-defer-single-dest)
args=(); for mode in "${modes[@]}"; do args+=(--mode "$mode"); done
python3 experiments/destination-passing/profile.py "${args[@]}" --output /tmp/combined-native.json
python3 experiments/destination-passing/profile.py "${args[@]}" --sanitize --output /tmp/combined-sanitized.json
wasm_modes=(0 0-dest 4 4-dest 4-defer 4-single 4-defer-single
            4-defer-dest 4-single-dest 4-defer-single-dest 4-heads-defer-single-dest)
wasm_args=(); for mode in "${wasm_modes[@]}"; do wasm_args+=(--mode "$mode"); done
python3 experiments/destination-passing/profile.py --wasm "${wasm_args[@]}" --output /tmp/combined-wasm-counts.json
python3 experiments/combined/compare-counts.py /tmp/combined-native.json /tmp/combined-sanitized.json /tmp/combined-wasm-counts.json
bash experiments/stable-tail-council/run-wasm-differential.sh
bash experiments/combined/run-wasm.sh /tmp/combined-workbook.json
npm --prefix web ci
bash experiments/combined/run-browser-checks.sh /tmp/combined-browser
```

For timing, coordinate a quiet window before invoking the native profiler with `--timing-repetitions 24 --cpu 4` or `taskset -c 4 bash experiments/combined/run-wasm.sh /tmp/combined-wasm-timing.json --timing`. The native timing output includes raw per-event samples and paired run means, with output checking outside each timed region. Reproduce the dense retest with:

```sh
for clock in wall thread; do
    flags=(); if [[ $clock == thread ]]; then flags=(--cpu-clock); fi
    taskset -c 4 python3 experiments/ready-blocks/bench.py \
        --modes 4 4-defer 4-defer-single 4-dest 4-defer-single-dest \
        --case stable-dense --repetitions 24 --raw-samples "${flags[@]}" \
        --output "/tmp/combined-dense-$clock.json"
done
```
Do not use the incidental single-run timestamps collected during correctness verification as latency evidence.

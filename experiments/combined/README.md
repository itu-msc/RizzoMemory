# Combined scheduler and destination experiment

## Scope

This local branch combines `b5578df` (deferred blocks and singleton refresh) with `59f960a` (destination passing from `9ca71aa`, hardened at `600f49c`). The merge commit is `25219406764b92a1e3be0b3f02198e8c69fe168c`. Both original branch tips remain unchanged. No published branch, compiler default or scheduler default changed.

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
- All 27 native configurations passed three 20,000-event seeds under ASan/UBSan/leak detection and production O3 without runtime counters. The destination probe runs with counters in both invocations to verify staging as well as semantics. It includes nested survivors, source retirement, successful/failed reset, recursive fallback, structural equality, seeded independent effects and the new staged rewire failure. [Sanitized](results/sanitize-final.log), [production](results/production.log).
- Existing block probes passed 4,511 events. The 8,192-owner dense probe matched all five counted modes with zero block moves for both destination and deferral. [Block trace](results/blocks.log), [dense probe](results/dense-probe.json.gz).
- The same compiled differential and seeded effect trace passed three 20,000-event seeds for 22 Wasm variants. The exact five cursor effects match native; Emscripten's Node console flush appends one newline to the last line. [Log](results/wasm-differential-final.log).
- The actual web production entry point passed 35 Playwright tests in each of six configurations (210 tests), including scan, ready blocks, destination, deferred singleton, both and all-on with heads, plus Wasm smoke and workbook core suites. [Browser build/test logs](results/browser/).

No C refinement proof, uniform stack bound or equivalence under allocation exhaustion is claimed. The destination branch's GCC recursion-depth caveat still applies.

## Interaction

Destination passing removes the entire eligible temporary signal construction, which also avoids the block insertion and removal work targeted by deferral. Therefore the timing gains from the two separate experiments cannot simply be added together. The mixed workload retains boxed results and surviving nested signals; those are precisely where deferral can still remove work. Singleton refresh operates on the new owned tail independent of whether the result was staged or boxed. It does not eliminate the language-level allocation of the tail or cache the Later application.

The original dense p95 outlier is not resolved by this argument. The earlier repeat had all 39 samples at or above the combined variant's dense p95 in a single process rotation, while standalone deferral also had a scattered p95 regression. That supports run-level variability as a hypothesis, not proof of noise. The combined evaluation needs a new uncontended timing matrix and per-event samples before any latency or default recommendation. I coordinated the timing order with the frame-limited compiler lane; it has the first quiet window. At the time of these counts no repeated timing was run.

## Reproduction

Use the same compiler, opam switch, Emscripten and browser setup described in the two parent reports.

```sh
opam exec -- dune runtest --force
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

For timing, coordinate a quiet window before invoking the native profiler with `--timing-repetitions 24 --cpu 4` or the Wasm workbook runner with `--timing`. The native timing output includes raw per-event samples and paired run means, with output checking outside each timed region. Do not use the incidental single-run timestamps collected during correctness verification as latency evidence.

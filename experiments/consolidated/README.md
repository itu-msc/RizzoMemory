# Consolidated compiler and runtime evaluation

## Decision

Keep scheduler and compiler policies independent. Destination passing has the strongest allocation case; static scan with destination is a useful dense and tiny-graph configuration, and delta with singleton refresh and destination is a useful sparse/mixed configuration. Ready blocks and channel heads remain workload-specific. There is no defensible universal all-on default.

Hybrid preserves useful eager allocation reuse on the dashboard and removes failed reset traffic. Perceus child transfer measurably reduces reference-count mutations on unique ordinary constructors. Immediate RC omission removes generic box RC calls, not actual pointer increments/decrements on these workloads. Store omission reduces field stores at proven sites but gives no consistent native latency benefit. In shared list workloads the guards do work without reducing allocation or RC. Keep hybrid and Perceus as explicit compiler experiments, with store omission independently selectable. The highest priority is proving the underlying representation and ownership relation, not enabling every option.

## Local history and configuration matrix

The new local branch `dot/rizzo-consolidated-evaluation` merges `5c7d40323ec81554a3a45f08fc1755b1621c9302` and `e03ba81b77f95180d3f58a2ba7ea7d5fa29ca87e` at `2ed4ec6ddc75b6022210ab8e73617c0e34e76af3`. The hybrid parent includes the reviewed Perceus `16bcd28` and store `eac2545` ancestors. There were no merge conflicts. Both original histories remain intact. The adaptive findings and candidate remain on the separate local branch ending `924906e`, not in this evaluation. No remote change. The compiler defaults are eager reuse and Perceus off; scheduler 0 remains the default. [Prior combined report](../combined-frame/README.md) · [Perceus](../perceus/README.md) · [Stores](../perceus-stores/README.md) · [Hybrid](../hybrid-reuse/README.md).

The matrix has 37 distinct settings, not every Cartesian combination. The label is `reuse/perceus/runtime`. At the combined runtime (mode 4 + deferral + singleton refresh + destination, heads off) cross eager, drop-guided and hybrid with all six Perceus modes: off, drop, immediate, both, drop-stores, both-stores. Disabled reuse has off and both-stores controls. Compare nine static runtime configurations with eager/off, cross eligible compiler endpoints with scan+destination and delta+singleton+destination, and compare hybrid both-stores with plain scan, ready blocks and combined heads. The exact list is [native-variants.txt](results/native-variants.txt). The 14 representative Wasm configurations are [wasm-variants.txt](results/wasm-variants.txt). Compiler settings are explicit CLI arguments, generated helper sites and hashes recorded. Both counted and plain executables verify actual five-value runtime configurations. This analysis does not assume that a measured individual improvement stacks.

The [driver](driver-extra.inc) retains the prior actual compiled dashboard (256 panels, 1,537 signals), todo, counter/keyed list, and six compiled sparse/dense/mixed/list-heavy models. It adds 1,280-row spreadsheet sparse, dense and mixed cases using the actual production `sheet_start`, `sheet_apply` and `sheet_collect` host code with the duplicate generated model include removed. This is not a simulated spreadsheet or a DOM benchmark. Each sheet event checks the result and every cell against a separate formula oracle; effective nonattachment steps check update flags. The host replay includes local A/B, selector, global, disconnected input and attachment creation; dense is global only. The 128 row indices are distinct in the sparse and mixed traces. Each creates 16 children, never detaches them and never subsequently changes an attached child's selected input. The production workbook correctness suite separately covers attachment detachment and propagation; retirement-heavy spreadsheet timing is not established here. The pure list cases repeatedly reverse a 64-element list of allocated strings using typed compiled stdlib code. The unique case consumes its previous result; the shared case retains the original and checks it unchanged after each reversal. See [case arguments](bench.py). The earlier dashboard histories retain different occupancy at different fanout, and the prior todo oracle checks the row/block snapshot but not the delta field; the real browser suite separately exercises the delta ABI.

## Count-only verification and measurement method

The first full count matrix has 555 checked counted/plain pairs (37 settings × 15 cases). 210 native/Wasm and 72 native/sanitized pairs match digest, compiled configuration, actual pointer/box RC, allocations, staged results, advance counts, transfer hits, omitted stores and comparable block work; requested sizes are target-specific. 110 old combined profiles at common off configurations match the earlier measured digests, flags, advances and all 12 selected allocation/RC/reuse counters exactly. The new compiler's off control therefore reproduces the archived combined counts for those workloads. [Validation](results/analysis.log) · [Native counts](results/native-counts.json.gz) · [Wasm counts](results/wasm-counts.json.gz) · [Sanitized](results/sanitized-counts.json.gz).

The profiler extends the previous aligned-prefix allocator on disposable copies. Peak memory is the maximum **live requested runtime bytes** through setup and the event region. It includes runtime-index allocation requests and language objects, excludes allocator overhead, profiler prefix, C stack, host buffers, RSS and unused Wasm memory pages. Realloc updates the logical live bytes; it is not an allocator-internal transient peak. All measured event regions record zero realloc calls; malloc counts are therefore the allocation objective. Teardown requested live bytes and each allocation-kind balance must be zero. Pointer RC counts are actual increments and decrements, plus a separate zero-write counter for successful unique transfer-drop that stores the parent's refcount as zero. Generic box RC call counts include nonpointer operations. Ordinary constructor payload stores are counted from constructor/reuse arity and successful preserving-mask skips, not hardware store instructions. Separate pure list timing excludes host setup, output checking and shared-result release; the event-region counts include ownership and cleanup around the call. These are not exact instruction counts or end-to-end application time.

Native timing used GCC 14.2.0, -O3 and CPU 4 on AMD Ryzen 5 8600G. Native 12 deterministically shuffled rotations cover all 555 case/settings. Each configuration executes identical per-case input and validates every output. The Wasm/Node timing has eight repetitions of 14 configurations × ten primary cases. Both use fresh processes per run. The measured archives record the C toolchain and compiler source hashes, but not Node, OCaml or Dune versions. The runner now records those versions for future runs; the missing historical version metadata was not retroactively filled. The timed region is `rz_step`, `sheet_apply(1)` or pure list call, excluding the oracle and input preparation; the full-state oracle can warm the next event. The compiler lane explicitly released the quiet window. Native 23:02:34–23:06:20, Wasm 23:06:20–23:08:48 local, 2026-12-02. All 555 native timing profiles and 140 Wasm timing profiles match their count-only references including all recorded counters and generated code hashes. [Window](results/timing-window.log) · [Native samples](results/native-timing.json.gz) · [Wasm samples](results/wasm-timing.json.gz).

## Compiler interactions at fixed runtime

Event-region malloc requests and actual RC mutations at combined mode 4, heads off. H is hybrid, E eager, G drop-guided. Each RC count includes parent zero writes as well as pointer inc/dec.

| Workload | Malloc E/off | G/off | H/off | RC E/off | H/off | H/both | H/both-stores omitted stores |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Dashboard sparse | 145,408 | 146,432 | 145,408 | 695,168 | 691,072 | 660,352 | 3,584 |
| Dashboard dense | 2,037,120 | 2,038,656 | 2,037,120 | 10,040,832 | 9,909,760 | 8,866,304 | 256,768 |
| Todo | 12,203 | 12,203 | 12,203 | 78,362 | 77,850 | 61,986 | 0 |
| Counter/list FRP | 9,696 | 9,600 | 9,696 | 45,504 | 43,456 | 42,944 | 0 |
| Sheet sparse | 1,760 | 1,760 | 1,760 | 7,344 | 7,120 | 6,928 | 0 |
| Sheet dense | 409,856 | 409,856 | 409,856 | 1,721,344 | 1,557,504 | 1,557,504 | 0 |
| Sheet mixed | 103,760 | 103,760 | 103,760 | 435,584 | 394,464 | 394,336 | 0 |
| Unique list | 256 | 256 | 256 | 99,072 | 99,072 | 33,536 | 16,384 |
| Shared list | 16,640 | 16,640 | 16,640 | 115,968 | 115,968 | 115,968 | 0 |
| Map dense | 1,032,192 | 1,032,192 | 1,032,192 | 4,243,456 | 4,014,080 | 4,014,080 | 0 |

Hybrid preserves the 1,024/1,536 dashboard allocations that guided loses, but does not gain guided's 96-allocation advantage on FRP. Hybrid alone removes 131,072 RC mutations on the dense dashboard. Child transfer removes another 1,043,456. Immediate-only removes 453,376 generic box RC calls there, zero pointer mutations. Both reduces dense dashboard generic box calls from 11,564,256 (hybrid/off) to 9,015,776. On unique list, child transfer reduces actual RC mutations by 65,536 and store omission skips 16,384 fields. On shared list, neither reduces actual RC or stores: the guard falls back. H/both-stores has nonzero omissions on only three of the 15 cases. All 90 directly matched store-only pairs preserve allocation and RC counts and peak requested bytes. The payload store difference equals the actual successful omission count. Store omission does not allocate fewer objects.

Native paired percent change in mean time when switching from E/off to H/both-stores at exactly the same combined mode: sparse dashboard +2.3%, dense +3.2%, sheet sparse -0.5%, dense -1.8%, mixed -3.3%, todo -1.6%, FRP -2.6%, map sparse -1.7%, map dense -1.3%, list-heavy +2.4%, unique list +0.6%, shared list **+32.3%**. Negative is faster. No consistent additive time claim follows from the RC reductions. For matched hybrid/both versus hybrid/both-stores in dense dashboard, median mean is 177.983 versus 184.553 µs. The omission removes 256,768 field stores but the measured latency rises. Unique list combined H/both is 1.034 µs vs H/both-stores 0.976; eager/both is 0.934 vs eager/both-stores 0.979. Do not turn either single comparison into a general claim.

## Pareto analysis and shortlist

The exact [Pareto CSV](results/pareto.csv) contains all five minimized objectives: median of run-mean time, pooled nearest-rank event p95, malloc requests, RC mutations, peak requested live bytes. It also includes generic RC calls, allocation bytes, omitted/actual ordinary payload stores, index bytes, paired ratio vs default, median per-run p95, and tail concentration diagnostics. Strict dominance requires no larger objective and at least one smaller. The separate descriptive 3% tolerance admits timing within 3% but requires exact resource non-regression and either a strict resource improvement or greater than 3% latency improvement. It is not a confidence interval, and tolerant pairwise dominance need not be transitive. 58/555 native and 52/140 Wasm rows are strict nondominated; 51 and 38 respectively under this tolerance. The front is per workload and target, not a single ranking across incomparable applications. H/both-stores/0-dest is in 11 of 15 native tolerance fronts, often because it avoids index memory. This does not make it the latency winner on a sparse graph.

Native measured shortlist. Each pair is prior combined E/off mode 4 versus a **tested** alternative. Mean and p95 are µs, memory is bytes. Raw default and all other configurations remain in the CSV. These are useful candidates for an application-specific decision, not a claim that every alternative dominates the prior mode at every objective.

| Workload | Tested alternative | Mean / p95 prior | Mean / p95 alternative | Malloc prior / alternative | RC prior / alternative | Peak bytes prior / alternative |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| dashboard-sparse | `hybrid/off/3-single-dest` | 13.650 / 73.300 | 13.149 / 74.540 | 145,408 / 145,413 | 695,168 / 691,072 | 707,600 / 688,656 |
| dashboard-dense | `hybrid/off/0-dest` | 178.500 / 351.013 | 157.413 / 290.132 | 2,037,120 / 2,020,736 | 10,040,832 / 9,909,760 | 769,088 / 633,360 |
| sheet-sparse | `hybrid/off/3-single-dest` | 0.723 / 1.701 | 0.610 / 1.559 | 1,760 / 1,761 | 7,344 / 7,120 | 3,060,288 / 2,937,744 |
| sheet-dense | `hybrid/both-stores/0-dest` | 163.274 / 192.821 | 144.149 / 157.711 | 409,856 / 409,856 | 1,721,344 / 1,557,504 | 3,055,968 / 2,314,752 |
| sheet-mixed | `hybrid/off/3-single-dest` | 22.997 / 184.322 | 18.609 / 146.061 | 103,760 / 103,768 | 435,584 / 394,464 | 3,060,288 / 2,957,840 |
| todo | `eager/both-stores/0-dest` | 1.537 / 3.570 | 1.435 / 3.321 | 12,203 / 12,203 | 78,362 / 62,498 | 21,318 / 20,766 |
| web-frp | `hybrid/off/0-dest` | 0.400 / 0.669 | 0.356 / 0.439 | 9,696 / 9,696 | 45,504 / 43,456 | 3,384 / 2,544 |
| map-sparse | `hybrid/both-stores/4-heads-defer-single-dest` | 5.377 / 8.459 | 5.149 / 6.040 | 32,256 / 32,256 | 132,608 / 125,440 | 2,504,216 / 2,438,856 |
| map-dense | `hybrid/both-stores/0-dest` | 156.924 / 191.661 | 128.475 / 156.092 | 1,032,192 / 1,032,192 | 4,243,456 / 4,014,080 | 626,200 / 483,632 |
| list-heavy | `eager/off/0-dest` | 184.938 / 224.152 | 169.493 / 214.891 | 1,290,240 / 1,290,240 | 5,074,944 / 5,074,944 | 512,072 / 444,720 |

Sparse spreadsheet delta is 0.610 µs/event versus 52.524 for default scan and 0.723 for previous combined ready blocks. Indexed memory costs 619,440 bytes beyond static scan for this candidate. Mixed sheet delta is 18.609 vs 64.964 default and 22.997 prior combined. Dense sheet delta/hybrid/off is 140.208 µs mean but 186.982 p95 and 2,957,840 peak bytes; scan hybrid/both-stores is 144.149 / 157.711 and 2,314,752 bytes. There is a real time/tail/memory tradeoff, even before considering compiler proof obligations. Dense dashboard scan hybrid/off beats prior combined and has 135,728 fewer peak bytes. The pure list cases have no reactive scheduling, so small differences among their scheduler flags are code placement or measurement effects, not evidence that the scheduler improved list evaluation. Rather than shortlist a dominated scheduler combination, compare the independent compiler controls at the same mode 4 runtime. Child transfer alone is the resource-saving candidate for unique lists. On shared inputs it saves nothing.

| List workload | Compiler policy | Mean / p95 µs | Malloc | RC mutations | Peak bytes | Omitted stores |
| --- | --- | ---: | ---: | ---: | ---: | ---: |
| Unique | eager/off | 0.970 / 1.040 | 256 | 99,072 | 4,374 | 0 |
| Unique | eager/drop | 0.951 / 0.940 | 256 | 33,536 | 4,374 | 0 |
| Unique | hybrid/both-stores | 0.976 / 1.051 | 256 | 33,536 | 4,374 | 16,384 |
| Shared | eager/off | 0.841 / 1.099 | 16,640 | 115,968 | 6,934 | 0 |
| Shared | eager/drop | 0.908 / 0.910 | 16,640 | 115,968 | 6,934 | 0 |
| Shared | hybrid/both-stores | 1.114 / 1.169 | 16,640 | 115,968 | 6,934 | 0 |

The measured unique-list H/both-stores/0-dest row (0.987 / 0.960 µs) is strictly dominated by H/both-stores/3-single-dest (0.918 / 0.911) at identical resource counts. That is not a scheduler effect. Do not select a scheduler for pure list evaluation using those differences.

Channel heads are useful on sparse map at combined settings, but remain isolated. Deferral overlaps destination's elimination of temporary signal allocations; prior mixed boxed signals benefited from it. The adaptive study found no general per-event threshold that beats the best static selection; it retains its own branch. Do not merge that candidate or unconditional shared-Later memoization. Static mode must be chosen using measured application behavior, not density alone.

## Wasm and tail limits

The same compiled application and production spreadsheet host run in Node/Wasm with exact native-comparable counts. The timing uses a fresh Node process each trial, no separate preconditioning. Large early events and isolated spikes disproportionately affect the mean. P95 can be smaller than the run-mean median when rare events are very slow. The diagnostics in the CSV compute the final 75% of each run and tail counts by run/event position, *not* a claimed steady-state rerun. The Node results are not browser bridge/DOM latency. Browser test builds are correctness evidence only.

| Wasm case | E/off/0 mean / p95 µs | E/off/combined | H/both-stores/combined | Last 75% mean E/off/combined vs H/both-stores |
| --- | ---: | ---: | ---: | ---: |
| Dashboard sparse | 69.232 / 135.241 | 90.016 / 152.172 | 83.285 / 156.761 | 74.389 / 71.553 |
| Dashboard dense | 368.156 / 829.266 | 402.648 / 868.977 | 378.071 / 704.755 | 336.458 / 299.647 |
| Sheet sparse | 68.023 / 76.271 | 4.282 / 6.529 | 4.692 / 6.080 | 2.195 / 2.502 |
| Sheet dense | 401.634 / 868.576 | 449.034 / 703.126 | 424.915 / 433.393 | 283.088 / 314.579 |
| Sheet mixed | 123.515 / 345.043 | 97.453 / 346.402 | 138.206 / 368.883 | 66.688 / 109.800 |
| Unique list | 6.309 / 4.460 | 6.632 / 4.820 | 5.214 / 3.740 | 7.399 / 5.895 |
| Shared list | 16.563 / 4.900 | 16.728 / 4.570 | 4.196 / 4.780 | 5.785 / 4.151 |
| Todo | 16.023 / 11.590 | 17.857 / 11.611 | 9.758 / 10.941 | 6.324 / 4.288 |
| Counter/list FRP | 11.258 / 3.181 | 12.396 / 3.181 | 14.704 / 3.321 | 5.957 / 8.409 |

Dense sheet H/both-stores appears better on the full-run mean but worse in the suffix diagnostic. On eager/off/combined dense sheet, 19 of 26 observations at or above pooled p95 are in the first quarter. On shared list the large Wasm mean difference has no allocation, RC or payload-store difference, and the native store-enabled shared list regresses. Do not select a compiler policy on these cold Node ratios. Static indexed sheet sparse remains much faster than scan; mixed and dense rankings need warmed per-application replication. The prior warmed actual workbook favored delta+singleton+destination; this experiment does not replace that result.

Native tail concentration also persists. Map-dense E/off/combined pooled p95 is 191.661 µs; E/both/combined is 282.742, with all 77 tail observations in one of twelve runs. H/both-stores/combined is 252.301, with 74 of 78 tail observations in one run. Median per-run p95 is 189.571, 187.562 and 184.787 respectively. Neither removing the slow run nor claiming the cause is justified. There is no proven explanation of the earlier scattered or dense p95 regressions. Report both pooled and per-run values, and retest on another machine before selecting for tails.

## Verification and proof scope

- Seven ordinary compiler test invocations (186 passes each): defaults, hybrid/off and hybrid/both-stores with default runtime; eager, guided, hybrid and disabled with both-stores and all runtime opt-ins. The temporary GCC wrapper recorded 120 invocations across the four all-on runs. An initial isolated Dune build lacked the expected repository-relative stdlib/runtime and failed 81 tests; the same normal entry point passed using the repository build directory. The initial failure is a setup failure, not a product claim.
- Each of eager/both-stores and hybrid/both-stores passed 27 native ASan/UBSan and 22 Wasm scheduler configurations, exact flags, deterministic traces, three 20,000-event seeds, effects, equality, retirement, nested updates/rejection and allocation failure checks. [Hybrid native](results/native-hybrid-both-stores.log) · [Hybrid Wasm](results/wasm-hybrid-both-stores.log).
- The prior store regression runner now accepts hybrid explicitly. Four generated-C modes and 32 ASan/UBSan configurations passed with five/six-field layouts, scan/ready, destination off/on; synthetic RC escape/rebind probes and actual field-store assertions run. [Log](results/hybrid-store-regression.log).
- Actual production browser entry points with eager/both-stores scan and hybrid/both-stores heads+defer+singleton+destination: 35 Playwright tests each, production Wasm smoke and spreadsheet core checks. The manifests identify requested flags and artifact hashes, not independent compiled flags for every browser module. The native/Wasm driver and scheduler differential independently assert them. [Hybrid](results/browser-hybrid-all-on.log) · [Eager](results/browser-eager-scan.log).
- Initial count runners erroneously treated the reactive `list-heavy` case as a pure list when checking destination attempts. The assertion failed even though actual attempts equaled advances. Fixed exact case classification in `37d581c`, reran full count matrices with added box RC instrumentation, and confirmed all profiles. No failed runtime differential or observed value divergence.

[Refinement mapping](refinement.md) maps the actual transformations, allocation order, lifetime/retirement and store omission to Bahr's pinned rules and the existing Lean overlay. The local check rebuilt all 26 overlay modules and matched 280 axiom reports. It does **not** prove generated C or solve arbitrary allocation-order commutation. In particular destination passing needs an unpaired temporary-result-elimination theorem rather than the existing paired fresh stream; the guarded dead-owner erasure excludes observable channel effects. Compiler ownership, dynamic retirement and unchanged owned field identity remain open representation obligations. Tests are empirical evidence only.

## Council review

Sol (9.3/10) and Astra (9.2/10) independently approved `aaa259dd6683f103de8661f8ef83cc583b0e1842`. Both recomputed all 695 timing rows and the Pareto classifications and verified the archive comparisons and Lean scope. Neither found a material correctness issue. Their minor findings are included above: the unique-list shortlist was dominated and should isolate child transfer; the timed spreadsheet trace has no attachment retirement or subsequent child propagation; archived compiler dependency versions and the prebuilt Lean dependency artifacts have provenance limitations. The historical comparator now rejects any selected counter difference, rather than printing and continuing. These are report, verification and future metadata changes only. The measured sources, production compiler and runtime remain unchanged. Neither reviewer reran tests, timed workloads or Lean builds.

## Reproduction

Use the same opam/Emscripten/browser dependency setup as the parent reports. Run timing only in a coordinated quiet window.

```sh
res=experiments/consolidated/results
python3 experiments/consolidated/bench.py --output /tmp/consolidated-native.json
args=(); while IFS= read -r v; do args+=(--variant "$v"); done < "$res/wasm-variants.txt"
python3 experiments/consolidated/bench.py --wasm "${args[@]}" --output /tmp/consolidated-wasm.json
# The saved sanitized-args file contains only shell-escaped variant/case arguments.
read -ra args < "$res/sanitized-args.txt"
python3 experiments/consolidated/bench.py --sanitize "${args[@]}" --output /tmp/consolidated-sanitized.json

python3 experiments/consolidated/bench.py --repetitions 12 --cpu 4 --output /tmp/consolidated-native-timing.json
args=(); while IFS= read -r v; do args+=(--variant "$v"); done < "$res/wasm-variants.txt"
for c in dashboard-sparse dashboard-dense sheet-sparse sheet-dense sheet-mixed todo web-frp list-unique list-shared map-sparse; do args+=(--case "$c"); done
python3 experiments/consolidated/bench.py --wasm "${args[@]}" --repetitions 8 --cpu 4 --output /tmp/consolidated-wasm-timing.json
python3 experiments/consolidated/analyze.py /tmp/consolidated-native.json \
  --wasm /tmp/consolidated-wasm.json --sanitized /tmp/consolidated-sanitized.json \
  --native-timing /tmp/consolidated-native-timing.json --wasm-timing /tmp/consolidated-wasm-timing.json > /tmp/pareto.csv

for reuse in eager hybrid; do
  RIZZO_REUSE_MODE="$reuse" RIZZO_PERCEUS=both-stores opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
  RIZZO_REUSE_MODE="$reuse" RIZZO_PERCEUS=both-stores bash experiments/stable-tail-council/run-wasm-differential.sh
done
python3 experiments/perceus-stores/regression.py --reuse hybrid
for pair in eager/off hybrid/off hybrid/both-stores; do
  RIZZO_REUSE_MODE="${pair%/*}" RIZZO_PERCEUS="${pair#*/}" opam exec -- dune runtest --force
done
# All-on normal suite: parent report's GCC wrapper with all four reuse policies, RIZZO_PERCEUS=both-stores.
# Browser: run npm --prefix web test with RIZZO_PERCEUS=both-stores,
# flags as recorded in browser-hybrid-all-on.build.txt and browser-eager-scan.build.txt.
bash experiments/consolidated/check-lean-local.sh /path/to/proof-repo /path/to/pinned-upstream /path/to/lean-4.30.0-linux/bin
```

All data and exact source/compiler/runtime hashes are preserved in [results](results/). No remote merge, PR, push or deployment.

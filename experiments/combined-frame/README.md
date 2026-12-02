# Combined frame-limited reuse and application workloads

## Scope

This local experiment merges the reviewed combined runtime branch `d5a0e09` and the reviewed drop-guided compiler branch `9d09006649dfcd826b3632d89c5f1d6b64fd32c8` at `d84dd9e`. Neither parent branch was moved by the merge. The compiler still defaults to eager reuse; scheduler 0 and all runtime opt-ins remain off. No remote branch changed. [Combined parent report](../combined/README.md) · [Frame-limited parent report](../frame-limited/README.md) · [Frame-limited Council](../frame-limited/council-review.md).

The runtime options remain independently selectable: destination passing, deferred blocks, singleton descriptor refresh (stable-tail level 2), original guard (level 1), and distinct channel heads. Compile-time reuse is eager, drop-guided, or disabled. The primary factorial holds channel heads off in mode 4 and crosses destination, deferral, singleton and compiler policy. Controls vary scan/delta schedulers, original guard, heads alone and all-on with heads. The disabled compiler control does not disable builtin runtime sync recycling.

The merge needed no compiler or runtime conflict resolution. The additional changes are experimental harnesses and test expectations. In disabled mode a terminal constructor previously using a nonnull reset token creates a fresh signal, so destination passing can stage it. The disabled mode also cannot assert compiler reuse identity. The test continues to check heads, ownership, ordering, equality and heap cleanup; it does not assume that a fresh allocation has a different address.

## Does the browser benchmark stress the engine?

The existing workbook is a useful scheduler benchmark. The 1,280-row production browser measurement in [the stable-tail report](../stable-tail-council/results/browser/ready-blocks.json) has a median dense core replay of 3.995 ms versus 4.100 ms outer replay. The core accounts for nearly all of that dense replay. Sparse core is only 0.090 ms versus 0.165 ms outer; switch is 0.095 versus 0.150 ms; churn is 0.075 versus 0.120 ms. Small runtime effects can be obscured by bridge and synchronous DOM work, timer quantization and process conditions. The browser benchmark's nine warm samples make its nearest-rank p95 a maximum, not a reliable estimate of a tail distribution. The Node workbook replay has 21 warm samples and separates core and bridge.

The Rizzo spreadsheet formulas operate on scalar integers. They exercise fanout, diamond propagation, selector rewiring and attachment churn, but do not build and transform large immutable values. The actual todo app uses lists, blocks and strings but only two live signals in the measured state graph. A single benchmark cannot isolate the compiler's allocation and RC behavior across both shapes. See [spreadsheet source](../../web/spreadsheet.rizz), [todo source](../../web/todo.rizz), and [clock-delta workloads](../../web/bench/clock-delta-workloads.mjs).

## New compiled workload

[Dashboard source](dashboard.rizz) uses the actual spreadsheet selected-cell continuation. Every panel retains two input signals, switches its subscribed input through a selector channel, and maintains an immutable bounded history of eight readings using ordinary list operations. A mapped history doubles each reading; a score combines the history sum with a shared global signal. This exercises dynamic dependency replacement, ordinary immutable list reconstruction and two levels of dependent propagation in the same graph.

The [host](app-driver.c) constructs 256 panels, 1,537 live signals including the shared global. The sparse case puts eight panels in each of 32 groups. A local input or selector event reaches one group; a global event reaches all scores; an absent-channel event reaches none. The dense control puts all panels in a single group. The 256-event deterministic replay cycles local A/B inputs, toggles selectors twice per eight inputs, sends one global adjustment and one miss. An independent C oracle checks every panel's source heads, selected value, complete history, doubled history, score and updated flags after every event. The driver uses the normal compiled models and `rz_step`; it does not implement the reactive update logic in C.

The same compiler invocation retains the actual [todo](../../web/todo.rizz) and [FRP counter/keyed list](../../web/model.rizz) factories, with duplicate entry/retention definitions removed for linking. The todo replay starts with 128 rows and exercises 256 adds, edits, toggles, deletes and filters, including missing IDs. It checks the immutable block/list snapshot, title text, filter, counts, order and update flag. It does not check the TodoDelta change record in state field 4. The production browser tests separately exercise that record. The host uses synthetic event inputs, including allocated title strings even for operations that do not read them; this is not a measurement of the browser's input bridge. The FRP replay alternates 512 counter and keyed-list operations, checking the sum/diamond and exact list snapshot. The existing six compiled mk_sig/map/mixed/list-heavy cases provide controls.

The dashboard is an engine workload compiled to native and Wasm/Node, not a new DOM application. Its history construction uses list_append with a singleton, which creates extra allocation pressure compared with direct list construction. The oracle traverses every panel outside the timer and can warm the graph before the next sparse event. These results do not represent every immutable FRP application. It exposes more RC and allocation work than the scalar workbook and allows varying fanout at the same panel count. History occupancy differs: sparse histories reach five entries and dense histories reach eight. Browser entry-point tests still exercise the actual spreadsheet, todo, keyed list and nested applications. No UI benchmark timings are inferred from the engine counts.

## Count-only results

The [native matrix](results/native-counts.json.gz) has 60 variants (three compiler policies × 20 runtime combinations), ten workloads, and 600 checked pairs of counted and plain executables. [Wasm counts](results/wasm-counts.json.gz) has 33 variants (three policies × 11 runtime combinations), 330 pairs. [Sanitized app counts](results/app-sanitized.json.gz) cover 12 variants and four application workloads, 48 pairs. All checked outputs, digests and heap counts match across compiler policies and scheduler modes. Across native/Wasm, the generated C is identical for each compiler policy; all common malloc call totals, pointer RC operations, stage hits, advances and block moves match. Native/sanitizer counts match all event counters. [Cross-check](results/count-comparison.txt). Requested byte totals are target-specific. Counted builds use the earlier frame and destination profilers, aligned-prefix metadata excluded, and distinguish compiler-generated resets/reuses from builtin sync recycling. Output checking of the plain binary uses the same independent oracle.

The count artifacts identify clean Git revisions and actual compiled five-value runtime configuration; generated C is built with explicit `--reuse-mode`, with emitted reset/reuse sites recorded. The [comparison script](compare-counts.py) verifies recorded source and runtime hashes against the measured Git revisions. The native and Wasm count runs identify `f540a81`; the subsequent sanitized subset identifies its own exact code revision.

Event-region malloc requests / executed pointer increments plus decrements:

| Workload | Eager 4 | Guided 4 | Disabled 4 | Eager combined | Guided combined |
| --- | ---: | ---: | ---: | ---: | ---: |
| Sparse dashboard | 158,752 / 739,296 | 159,776 / 736,224 | 165,920 / 742,368 | 145,408 / 695,168 | 146,432 / 692,096 |
| Dense dashboard | 2,209,184 / 10,688,096 | 2,210,720 / 10,558,560 | 2,691,488 / 11,039,328 | 2,037,120 / 10,040,832 | 2,038,656 / 9,911,296 |
| Todo | 12,715 / 80,922 | 12,715 / 80,410 | 12,715 / 80,410 | 12,203 / 78,362 | 12,203 / 77,850 |
| Actual counter/list FRP | 11,360 / 52,288 | 11,264 / 50,144 | 11,552 / 50,432 | 9,696 / 45,504 | 9,600 / 43,360 |

Combined here means 4-defer-single-dest, with channel heads off. Guided reuse eliminates failed signal resets and reduces pointer RC traffic. Failed object resets remain (3,584 sparse and 256,768 dense), and but **it raises malloc counts relative to eager on both dashboard workloads** (1,024 extra on sparse and 1,536 extra on dense). It also loses some successful reuse opportunities: eager dense dashboard successfully resets 482,304 times versus 480,768 for guided. Disabling reuse costs 482,304 extra malloc calls on dense dashboard; guided preserves the vast majority. Actual FRP avoids 96 allocations and removes 2,144 pointer RC operations compared with eager. Todo keeps malloc counts equal and removes 512 RC operations. The existing controls reproduce the earlier frame-limited findings; map-dense removes 229,376 RC operations without reducing malloc requests.

Scheduler work in the dashboard:

| Workload | Advances | Plain block moves | Defer-only moves | Destination-only moves | Collector nodes (plain / singleton) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Sparse dashboard | 13,344 | 263,072 | 0 | 0 | 47,168 / 40,960 |
| Dense dashboard | 172,064 | 3,791,616 | 0 | 0 | 491,584 / 294,912 |

Every advance in both dashboard cases stages with destination enabled. Deferral has no further block moves to remove in these cases. The mixed control still has residual boxed signals and benefits from deferral. The singleton path reduces collector work, but not all clock traversal; its guard visits 6,208 and 196,672 nodes respectively. Channel heads reduce requested setup index bytes from 135,728 to 123,720 on sparse dashboard and to 119,568 on dense dashboard. The two-signal todo graph instead grows from 552 to 576 bytes. Keep the channel-head decision separate.

The 27 actual compiled Wasm workbook configurations (nine runtime modes × three compiler policies) match production and counted digests over 1,804 batches/36 lifetimes per build. The build manifests record the compiler policy, generated C and Wasm hashes; both Wasm exports check actual flags. Disabled compilation is checked for absence of generated reset/reuse calls. [Eager](results/workbook-eager.log) · [Drop-guided](results/workbook-drop-guided.log) · [Disabled](results/workbook-disabled.log).

The count-only evidence supports retaining independent opt-ins. Destination passing removes temporary signal allocations and most block moves; frame-limited reuse is a separate compiler policy, not an automatic additive allocation win. The prior dense p95 and scattered tail questions remain open.

## Verification

- All 186 Dune tests passed in each of the three compiler policies with runtime defaults, and again in each policy with all runtime opt-ins enabled. A temporary GCC wrapper was invoked 30 times per policy with explicit flags; [wrapper log](results/all-on-gcc.log).
- Each policy passed all 27 native scheduler configurations with three 20,000-event ASan/UBSan seeds and exact compiled configuration assertions. The disabled test initially failed on eager-only destination-hit and constructor-identity expectations; those were corrected in `ee9f378` and `f4605d8`. The final disabled run passed. [Eager](results/sanitize-eager.log) · [Guided](results/sanitize-drop-guided.log) · [Disabled](results/sanitize-disabled.log).
- All 48 frame-limited native regression configurations passed ASan/UBSan, including the normal/five-slot and debug/six-slot layouts with all runtime opt-ins. Their traces compare to the eager scan trace. The generated RC still erases exactly to the disabled policy, verifies the token-name collision regression, and checks list/signal reuse, source retirement, allocation sizes and PAP/global aliases. [Regression](results/frame-regression.log).
- All 22 Wasm configurations passed three 20,000-event seeds per policy, with exact flags and the compiled effect probe. [Eager](results/wasm-differential-eager.log) · [Guided](results/wasm-differential-drop-guided.log) · [Disabled](results/wasm-differential-disabled.log).
- The actual production web entry point passed six builds, each with 35 Playwright tests plus Wasm smoke and worksheet core suites. The six combinations are the three compiler policies with scan/default runtime and with all runtime opt-ins. Browser manifests record requested flags and binary hashes, but do not assert the compiled flags in every production module. The workbook and differential binaries independently assert their actual configurations. The initial disabled browser build failed because two Dune invocations shared a build directory; the isolated retry passed both. This was a setup failure, not a product failure. [Browser logs](results/browser/).

## Native application timing

After the Perceus lane released its quiet window, the application matrix ran serially between 21:37:11 and 21:39:13 local time on 2026-12-02. The lane confirmed it would do no heavy builds, tests or timing during this window. The runner used CPU 4, GCC 14.2.0, and the clean revision `255a8f0992f4a0eec75edd4b5d42afbfac9a1dea`. The earlier complete count matrix preceded all timing. The timing invocation checked 33 counted/plain pairs before taking 12 runs per variant for each workload, then repeated that process for the next workload (132 pairs total). Each timed plain executable checked its output against the independent oracle after every event. The timed region is `rz_step`, excluding host input construction and oracle checks. Generated C hashes, digest, configuration, event and scheduler counters all match the earlier native count matrix. [Raw samples and provenance](results/app-timing.json.gz) · [Run log](results/app-timing.log) · [Quiet window](results/timing-window.log).

Median paired percent change in mean event time against eager mode 4. Negative is faster. Each pair compares the means of runs in the same rotation. The rotations reverse direction on alternate repetitions but do not cover every possible order position (12 repetitions for 33 variants). This is a single machine and a single timing window.

| Configuration | Sparse dashboard | Dense dashboard | Todo | Counter/list FRP |
| --- | ---: | ---: | ---: | ---: |
| Eager scan (defaults) | +29.7% | -15.9% | -6.3% | -19.1% |
| Eager 4 destination | -7.7% | -7.9% | -3.2% | -16.5% |
| Eager 4 defer | -4.4% | -5.1% | -4.0% | -10.5% |
| Eager 4 singleton | +2.3% | -0.4% | -3.7% | -8.8% |
| Eager 4 heads | -0.6% | -1.2% | -2.6% | -6.3% |
| Guided 4 | -0.1% | -1.7% | -1.9% | -6.0% |
| Disabled 4 | +1.7% | +2.3% | -2.0% | -8.6% |
| Eager combined | -9.2% | -9.9% | -4.5% | -17.0% |
| Guided combined | -6.6% | -9.9% | -4.1% | -17.5% |
| Guided all-on (with heads) | -5.0% | -10.2% | -4.9% | -19.1% |

The eager mode 4 median run means are 14.618, 194.771, 1.600 and 0.466 µs respectively. Guided combined medians are 13.690, 173.418, 1.537 and 0.384 µs. The paired comparison of guided combined against eager combined is +2.1%, -0.4%, +0.6%, and -1.9%. There is no consistent incremental latency win from switching the compiler policy on top of the runtime combination. Sparse gains primarily come from the indexed scheduler and destination passing; eager scan remains faster on dense dashboard and is competitive with the tested indexed modes on the tiny todo/FRP graphs. The todo/FRP event times are particularly short, so timer and process noise matter.

The pooled event p95 values in µs for eager mode 4 versus guided combined are 78.031/73.661 (sparse), 374.252/344.233 (dense), 3.690/3.669 (todo), and 0.670/0.520 (FRP). These are mixed event distributions, not hit-only quantiles. They include global events and selector rewires alongside local inputs. This is a different workload from the original stable-tail dense tail experiment and cannot resolve its original outlier or the scattered-deferral regression. No new Wasm/browser timing was performed; those runs establish count and semantic evidence only.

## Recommendation

Keep the compiler policy and each runtime option independent, with defaults unchanged. The dashboard shows why a scalar workbook alone is insufficient for evaluating compiler reuse, and why stage and block deferral gains overlap. Test the scheduler's dense scan crossover and a matched-history-occupancy comparison before selecting an adaptive policy. More machines, longer rotations, and event-type-specific tails are needed before treating small policy latency differences as repeatable. The next compiler optimization should preserve the eager successes that guided drops while reducing failed object reset and RC traffic. Do not infer that the reduction in RC necessarily reduces latency.

## Council review

Astra (9.4/10) and Sol (9.2/10) independently approved `b13b66a61d229c1a10b3f83b7099949c6b634222`. Both reproduced the published paired timing results and all comparable native/Wasm and native/sanitizer counts from the archives. Neither found a material compiler, ownership or runtime defect. Their first count-only review identified corrections to the failed-reset counts, history occupancy and todo delta coverage. Those corrections are included above. The final reviews identified the narrower measurement, oracle and browser configuration limitations documented here. The reviewers did not rerun heavy tests or timings.

## Reproduction

Use the same activated opam, Emscripten and web dependencies as the parent reports. Run timing only in an agreed quiet window. The native and Wasm count matrices use the same application source and C driver.

```sh
python3 experiments/combined-frame/bench.py --output /tmp/frame-combined-native.json
modes=(0 4 4-dest 4-defer 4-single 4-defer-single 4-defer-dest 4-single-dest
       4-defer-single-dest 4-heads 4-heads-defer-single-dest)
args=(); for mode in "${modes[@]}"; do args+=(--mode "$mode"); done
python3 experiments/combined-frame/bench.py --wasm "${args[@]}" --output /tmp/frame-combined-wasm.json
# Separate quiet timing window, native only:
python3 experiments/combined-frame/bench.py "${args[@]}" --case dashboard-sparse \
    --case dashboard-dense --case todo --case web-frp --repetitions 12 --cpu 4 \
    --output /tmp/frame-combined-timing.json
python3 experiments/combined-frame/bench.py --sanitize --mode 0 --mode 4 \
    --mode 4-defer-single-dest --mode 4-heads-defer-single-dest \
    --case dashboard-sparse --case dashboard-dense --case todo --case web-frp \
    --output /tmp/frame-combined-sanitized.json
python3 experiments/combined-frame/compare-counts.py /tmp/frame-combined-native.json \
    /tmp/frame-combined-wasm.json /tmp/frame-combined-sanitized.json
for reuse in eager drop-guided disabled; do
    RIZZO_REUSE_MODE="$reuse" opam exec -- dune runtest --force
    RIZZO_REUSE_MODE="$reuse" opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
    RIZZO_REUSE_MODE="$reuse" bash experiments/stable-tail-council/run-wasm-differential.sh
done
bash experiments/frame-limited/run-native-regression.sh
npm --prefix web ci
bash experiments/combined-frame/run-web.sh /tmp/frame-combined-browser
workbook_modes=(scan delta ready-blocks ready-dest singleton deferred-blocks
                deferred-single deferred-single-dest heads-deferred-single-dest)
workbook_args=(); for mode in "${workbook_modes[@]}"; do workbook_args+=(--mode "$mode"); done
for reuse in eager drop-guided disabled; do
    RIZZO_REUSE_MODE="$reuse" bash experiments/combined/run-wasm.sh         "/tmp/frame-workbook-$reuse.json" "${workbook_args[@]}"
done
```

For the all-on ordinary compiler tests, use the temporary GCC wrapper from the [combined parent reproduction](../combined/README.md#reproduction), then repeat its `PATH="$wrapper:$PATH" opam exec -- dune runtest --force` command with each `RIZZO_REUSE_MODE`.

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

The same compiler invocation retains the actual [todo](../../web/todo.rizz) and [FRP counter/keyed list](../../web/model.rizz) factories, with duplicate entry/retention definitions removed for linking. The todo replay starts with 128 rows and exercises 256 adds, edits, toggles, deletes and filters, including missing IDs. It checks the whole immutable block/list snapshot, title text, filter, counts, order and update flag. The host uses synthetic event inputs, including allocated title strings even for operations that do not read them; this is not a measurement of the browser's input bridge. The FRP replay alternates 512 counter and keyed-list operations, checking the sum/diamond and exact list snapshot. The existing six compiled mk_sig/map/mixed/list-heavy cases provide controls.

The dashboard is an engine workload compiled to native and Wasm/Node, not a new DOM application. It exposes more RC and allocation work than the scalar workbook and allows varying fanout at the same data size. Browser entry-point tests still exercise the actual spreadsheet, todo, keyed list and nested applications. No UI benchmark timings are inferred from the engine counts.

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

Combined here means 4-defer-single-dest, with channel heads off. Guided reuse eliminates failed compiler resets and reduces pointer RC traffic, but **it raises malloc counts relative to eager on both dashboard workloads** (1,024 extra on sparse and 1,536 extra on dense). It also loses some successful reuse opportunities: eager dense dashboard successfully resets 482,304 times versus 480,768 for guided. Disabling reuse costs 482,304 extra malloc calls on dense dashboard; guided preserves the vast majority. Actual FRP gains 96 allocations and removes 2,144 pointer RC operations compared with eager. Todo keeps malloc counts equal and removes 512 RC operations. The existing controls reproduce the earlier frame-limited findings; map-dense removes 229,376 RC operations without reducing malloc requests.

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
- The actual production web entry point passed six builds, each with 35 Playwright tests plus Wasm smoke and worksheet core suites. The six combinations are the three compiler policies with scan/default runtime and with all runtime opt-ins. The initial disabled browser build failed because two Dune invocations shared a build directory; the isolated retry passed both. This was a setup failure, not a product failure. [Browser logs](results/browser/).

No new timing runs had started as of the count evaluation. The Perceus lane has the first quiet window. If that window cannot be followed by a separate one, timing will be deferred rather than report contaminated measurements.

## Reproduction

Use the same activated opam, Emscripten and web dependencies as the parent reports. Run timing only in an agreed quiet window. The native and Wasm count matrices use the same application source and C driver.

```sh
python3 experiments/combined-frame/bench.py --output /tmp/frame-combined-native.json
modes=(0 4 4-dest 4-defer 4-single 4-defer-single 4-defer-dest 4-single-dest
       4-defer-single-dest 4-heads 4-heads-defer-single-dest)
args=(); for mode in "${modes[@]}"; do args+=(--mode "$mode"); done
python3 experiments/combined-frame/bench.py --wasm "${args[@]}" --output /tmp/frame-combined-wasm.json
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

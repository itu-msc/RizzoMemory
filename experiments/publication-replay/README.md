# Replay the research workloads

These commands rebuild the current checkout and run representative workloads. They do not download historical compiler binaries, apply archived patches, require unpublished Git objects, or reproduce the exact historical timing environment. Earlier full matrices, raw samples, generated C, Wasm binaries and proof-development archives remain local. No third-party metatheory source is included here.

## Toolchain

Use an active opam switch with the [repository dependencies](../../README.md#development), GCC, Bash and Python 3.10 or later. Spreadsheet replay also needs Node.js 24 and Emscripten. The archived measurements used OCaml 5.3.0 and Emscripten 4.0.10. Activate the toolchain before running the commands; set `EMCC` to an executable if it is not on `PATH`.

For the browser replay, install the pinned JavaScript dependencies and Playwright Chromium:

```sh
npm --prefix web ci
(cd web && npx playwright install chromium)
```

Use `PLAYWRIGHT_CHROMIUM_EXECUTABLE` for an existing compatible Chromium. The browser replay starts a temporary loopback production preview, then closes it. It does not deploy a demo.

## Matched profile comparison

The runner uses the [opt-in profile wrapper](../research-candidate/profile-run.sh) with explicit environment overrides. All four configurations use hybrid reuse, Perceus off, list performance both, typed backend off, destination on and channel heads off. In all four, higher-order destination is explicitly **on**, including scan. This controls for the difference in the wrapper's automatic HO policy.

| Configuration | Scheduler | Deferral | Stable tail | HO | Scalar | Delay fusion | Tail replacement |
| --- | ---: | ---: | ---: | ---: | --- | ---: | ---: |
| scan-ho | 0 | 0 | 0 | 1 | off | 0 | 0 |
| ready-ho | 4 | 1 | 2 | 1 | off | 0 | 0 |
| dense-ready | 4 | 1 | 2 | 1 | int | 1 | 1 |
| dense-scan | 0 | 0 | 0 | 1 | int | 1 | 1 |

Compare scan-ho with ready-ho, or dense-scan with dense-ready, for the scheduler bundle comparison. Compare ready-ho with dense-ready for the continuation optimization bundle. Dense-scan is the dense compiler and continuation settings with the scan scheduler, not the ordinary scan profile. Deferral and stable-tail refresh are part of the indexed scheduler bundle. None of these comparisons represents the raw compiler defaults.

To select other profiles independently, use the wrapper's environment override directly. For example, `RZ_HEAP_DESTINATION_HO=0` disables HO with the other ready settings unchanged.

## Run and verify

From the repository root:

```sh
results=$(mktemp -d)
python3 experiments/publication-replay/run.py "$results/verified" --browser
python3 experiments/publication-replay/run.py "$results/measured" --browser --measure
```

Omit `--browser` for native and Node only. Use `--section sheet` for the actual spreadsheet or `--section controls` for the compiled reactive and pure-list controls. Each invocation requires a new output directory outside the repository and builds a fresh compiler in an isolated Dune directory. It copies the web source into each output directory, then uses that compiler and the current runtime for all builds. It records source hashes, compiler and tool versions, effective C macros, fixture and spreadsheet artifact hashes. The output directories can be large; keep them outside Git.

Without `--measure`, the runner performs the verification passes only and writes no elapsed-time sample reports. With `--measure`, it verifies first, then collects 21 warm spreadsheet samples per case by default. Use `--samples N` to change this count, between 1 and 101. The native driver excludes counted builds from timing. Node and browser timing use the production engine. Both timing orders run serially; compare the forward and reverse results separately.

### Spreadsheet

The runner uses the actual compiled `web/spreadsheet.rizz`, C host and JavaScript engine, not a second C implementation. The independent [workbook oracle](../../web/src/spreadsheet/workbook.js) produces all expected cells and the reset edits for 128 and 1,280 rows across sparse, dense, switch, churn and diamond traces. Native verification checks effective writes, every cell after each batch and reset, and disposal, in production and counted builds.

Node verification checks batch and individual edits, all cells, the visible projection, publication multiplicity, reset and disposal in both builds and JavaScript. The replay checks the retained expected trace digest. Counted Node results record formula calls, scan visits and index lifecycle statistics. Browser verification checks the real DOM cells and controls after every batch against the independent oracle, compares JS with Wasm and verifies the loaded Wasm hash. These are finite correctness checks, not a compiler or runtime refinement proof.

The native results measure the sum of host apply-call intervals per prepared replay, excluding packing and correctness checks. Node measures the store's core, bridge, total and outer replay intervals. Browser uses paired JS and Wasm pages in each bundle, includes synchronous grid updates in the bridge, and does not measure paint completion. All spreadsheet summaries use medians and nearest-rank p95s in milliseconds. Native has no JS comparator.

Read `native-verification.json`, `verification.json` and each mode's `browser-verification.json`. Timing outputs are `native-forward.json`, `node-forward.json` and each mode's `browser-forward.json`, plus their reverse-order equivalents.

### Pure lists and compiled reactive controls

`controls/results.json` contains the compiled map with 32 active and 4,064 dormant roots, dense map and list-heavy controls with 1,024 active roots, and a 64-root mixed scheduler control. The C driver checks each expected head and update flag and verifies an empty heap at teardown. It compares digests across the four profiles.

The pure-list control reverses a 64-element list of allocated strings 256 times, either with unique ownership or with an independently retained original list. It checks the order and checks that the shared original remains unchanged. An extra ready-eager-off build holds the ready runtime settings fixed while selecting eager reuse and list optimization off, with Perceus and scalar continuations off. It provides a compiler-policy control, not the original release baseline.

These controls are native only. Timing collects one event or call distribution per configuration in each serial order, in nanoseconds, outside the oracle work. They do not recreate the old instrumented RC/allocation-count matrix or all archived application workloads.

## Scheduler topology

The existing [native scheduler benchmark](../ready-blocks/bench.py) isolates hand-built wait graphs from the compiler policy. Run the original sparse, dense and same-gap workloads against scan, delta, ready blocks and the combined indexed runtime:

```sh
results=$(mktemp -d)
python3 experiments/ready-blocks/bench.py --modes 0 3 4 4-defer-single-dest \
  --case fixed-100000 --case dense --case same-gap --output "$results/topology.json"
python3 experiments/ready-blocks/bench.py --modes 0 3 4 4-defer-single-dest \
  --case fixed-100000 --case dense --case same-gap --counted-only \
  --output "$results/topology-counts.json"
```

This intentionally uses the benchmark's own mode definitions, not the HO-matched spreadsheet profiles. The timed run uses 24 rotations plus a separate counted verification pass. The second command runs only the counted pass and checks traces and survivor counts. Add `--quick` for a smaller preflight. The compiled reactive controls above cover source-compiled models; the topology command does not require the historical stable-tail fixture.

## Workload provenance and limits

The lightweight source files in this directory came from the local reviewed experiment history at `8919591`. The revision is a provenance reference, not a dependency of these commands.

| Replay file | Original experiment path |
| --- | --- |
| sheet-native.c | research-publication/benchmark/native.c |
| sheet-fixtures.mjs | continuation-allocation/measurement/oracle.mjs |
| sheet-replay.mjs, sheet-browser.mjs | spreadsheet-dense-followup/baseline/replay.mjs, browser.mjs |
| reactive.rizz, reactive.c | destination-passing/model.rizz, driver.c |
| pure.rizz | consolidated/extra.rizz |
| pure.c | adapted from consolidated/driver-extra.inc |

The spreadsheet files retain the historical workload and oracle. The runner replaces the old archive preparation with checkout builds. The reactive driver has a verification-only compile switch to omit elapsed intervals. The pure driver adapts the original reverse and shared-value checks to a standalone executable. The current scheduler model is used rather than copying an old revision. These sources and commands support new representative runs on an installed toolchain. Exact historical cross-revision comparisons, allocation-instrumentation patches, sanitizer matrices and the original machine-specific timings are not reproduced by this runner.

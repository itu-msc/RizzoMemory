# Browser phase and startup measurements

The phase runner builds a separate instrumented frontend from each prepared archive. It reuses the generated production Wasm binary and loader byte for byte. The production bundle, source and existing browser runner stay unchanged. The only frontend source changes in the copy are timing probes in the common app and store, listed in `phase-instrumentation.patch`. The engine adapters, graph, projection, actual grid renderer, row controls and action traces are unchanged.

Run at the repository root:

```sh
scripts=experiments/web-research-evaluation/spreadsheet
scratch=/tmp/rizzo-sheet-web-research.h3f5rt
"$scripts/phases.sh" "$scratch" prepare-verify
# Run only during the coordinated quiet period, after verification:
"$scripts/phases.sh" "$scratch" time 21 7
```

The prepare and verify command builds the three variants under `$scratch/phase-{published-scan,published-ready,lean-ready}/web`. It checks the generated loader and Wasm against the prepared production artifacts and runs the existing independent browser oracle on every batch. The full DOM verification report must match the original production report byte for byte. The phase verifier checks both sizes and engines at startup, all five replay scenarios, initial/final projections, publication counts against the oracle and timing field identities. Verification discards all durations and records no performance samples.

For a full fresh replay, rebuild and verify in a new scratch directory. The time command refuses existing output reports and writes one raw report per mode to `$scratch/{published-scan,published-ready,lean-ready}.phase-timings.json`. Each case pairs the same two engine pages, alternates engine order and primes the workload with three unrecorded replays. It uses the same reset edits, seed, trace counts, page size and independent workbook oracle as the original browser runner. Startup uses both sizes and both engines, with seven fresh browser contexts per combination by default. Startup and warm replays are separate serial runs.

## Synchronous transaction phases

Each replay reports the sum of per-batch durations in milliseconds.

| Field | Measurement |
| --- | --- |
| preparation | Start of store measurement through the engine preparation boundary. Includes the Wasm packing operation; JS has no separate preparation method. |
| core | Engine application, with the same boundary as the production runner. |
| projection | Collection of the visible projection and comparison/update of the reused snapshot. |
| publication | Publish guard, subscriber-loop dispatch and probe overhead, minus the time within subscriber calls. |
| subscriber | Time inside the production renderCells subscriber when the projection changes. Includes value comparison, string conversion and DOM checks/writes. Zero when no projection is published. |
| controls | Global input check/update and row-control rendering if required. Includes the condition checks even when nothing needs updating. |
| dom | Subscriber plus controls. |
| other | Transaction total minus preparation, core, projection, publication and dom. Includes action bookkeeping, dispatch, return overhead and probe overhead outside the designated phases. |
| bridge | Total minus core, as in the original browser runner. |
| total | Full synchronous app transaction. |
| outer | Single span around the replay loop and creation of timing records. |
| published | Number of changed projections, not a time. |

These are disjoint elapsed intervals within the instrumented transaction, except for derived sums. Floating-point negative zero-scale remainders are clamped to zero and the runner checks the additive identities. The inserted clock reads, bookkeeping and changed optimization of the JS bundle can perturb execution. Small intervals can round to zero. Treat this as a separate attribution experiment, not a replacement for the uninstrumented production latency report. Do not subtract medians across reports or assume the phase medians sum to the total median. The DOM phase includes synchronous rendering code and property operations, not a measurement of browser style calculation, layout, paint, GPU work or displayed pixels. The original trusted-input double-rAF metric remains a frame-opportunity proxy.

## Startup and memory

Each startup sample navigates a fresh Playwright context in an existing Chromium process. The page captures `initialReady` on its own navigation clock immediately after the initial reset has settled, populated the projection and controls, and enabled the workbook. This excludes browser launch, context creation and paint. The resource timings use that same clock. It is not a guarantee of cold OS caches or a fresh renderer process.

`loadStart` is before the initial call to the Wasm module factory (or the equivalent JS branch). `loadEnd` follows its resolution. `wasmLoad` is their difference for Wasm, and zero for JS. It includes the Wasm loader's fetch, compilation, instantiation, initialization and async wait. Streaming compilation can overlap transfer, and browser scheduling can contribute to the interval. The measurement does not isolate Wasm compilation. `initialSetup` is the elapsed time after the load boundary through initial readiness. It includes engine creation, initial projection, subscription, DOM updates and reset completion.

Each sample records the navigation and Wasm resource's request/response timestamps, transfer size, encoded and decoded body sizes, protocol and delivery type where available. The Wasm decoded body size must equal the local artifact size. JS must fetch no Wasm resource. The source artifact size and SHA-256 are recorded in the report. The transfer size is the browser Resource Timing entry, not the size of a compressed disk file.

`linearMemoryBytes` records the Wasm linear memory capacity at initial readiness. It is not live allocation size, JavaScript heap, or total browser process memory. JS has no corresponding linear memory value. This experiment does not measure retained JS heap, allocation churn or total memory for either engine. The previous Node capacity and index observations remain separate metrics.

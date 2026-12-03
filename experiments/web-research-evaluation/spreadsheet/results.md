# Spreadsheet results

JS had a lower median warm replay time than all three Wasm builds in every scenario and size, in Node and in the paired production browser grid. The ready scheduler removed most of the published scan cost for local updates, especially at 1,280 rows. The candidate had lower median core times than the published ready control. Dense fanout remained expensive. The trusted-input median through two animation frames stayed near 30 ms for both engines, despite differences in synchronous work.

## Matched workload and evidence

All builds run the same fixed workbook, integer inputs, diamond, selected branch, global formula and optional child. The JS engine and the Wasm adapter use the same production app, store, renderer, formulas and 96-cell projection (12 rows by eight columns). The graph has 897 or 8,961 live nodes at baseline. This is a comparison of the two implementations of this workbook, not a general spreadsheet parser, arbitrary graph or equivalent-language microbenchmark.

The trace seed is `0x9b3472a1`. Each replay has the following batch and action counts at both workbook sizes.

| Scenario | Batches | Actions | Meaning |
| --- | --- | --- | --- |
| Sparse | 64 | 68 | Local input edits |
| Dense | 12 | 13 | Global-input fanout |
| Switch | 32 | 96 | Selected source changes |
| Churn | 32 | 72 | Child attach/detach |
| Diamond | 32 | 64 | Diamond inputs |

The build matrix and probes are in [README.md](README.md) and [PHASES.md](PHASES.md). Scan and ready use published compiler/source c299016. Ready changes the scheduler to mode 4. Lean uses candidate source 7f8980f and compiler 966f97f, with hybrid reuse, Perceus off, list both, typed off and the specified ready scheduler options. The ready control separates the scheduler switch from the candidate configuration as a whole. It does not isolate each candidate optimization.

The retained seven timing reports began at 02:29:22 to 02:30:37 UTC on December 3, 2026. Node v24.21.0, V8 13.6.233.17-node.53 and headless Chromium 159.0.8154.6 ran on Linux x64, AMD Ryzen 5 8600G, six logical CPUs. Each browser used a cross-origin-isolated 1440 by 900 viewport. Reported minimum clock step in the production browser was about 0.005 ms.

The Node samples rotate four engines each round, including cold samples, with seven cold samples and 21 warm samples per engine, size and scenario. The browser samples pair JS and Wasm within each mode, alternate first engine across cases and samples, and prime with three unrecorded replays. Node does the same priming. Each production browser has 21 warm samples per case and 21 trusted Enter samples per edit type and size. Each instrumented browser has 21 warm samples per case and seven fresh-context startup samples per size and engine. The mode run order was scan, ready, lean for each browser experiment. No reverse-order reports are retained, so changes between Wasm builds can include drift. The JS column in each browser pair comes from that same run, not an average across builds.

Verification records show:

- The production and counted Node verifier each checked 970 events across 20 lifetimes per engine, including batched and individual actions. It checked effective actions, whole workbook values, visible projection, publication, resets and disposal. All eight records share SHA-256 `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
- Each production and instrumented browser engine checked the visible DOM, projection and controls after all 344 batches, with digest `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`. The phase DOM verification records match the production ones. The production Playwright logs have eight passing tests per build. The fetched Wasm hash matches the manifest for each build; JS fetches no Wasm. The phase verifier records four startup cases and 20 replay cases per build.
- Timed replay runners check initial/final projections, not every intermediate state. Phase timing also checks publication counts per batch. The separate full oracle records are the stronger correctness evidence.

All medians below are recomputed per sample field, in milliseconds unless stated. The analysis checks the reported medians and nearest-rank p95 values against raw samples and verifies sample counts, trace order, timing identities, resource sizes and oracle records. Medians of different fields need not add to the median total. No timing was rerun.

## Production browser warm replays

Each cell is **core / bridge / total / outer** for the entire replay. Core includes Wasm host validation and dispatch. Bridge is total minus core and includes input packing, projection collection/comparison, synchronous DOM callbacks, controls and overhead. Total sums batch durations; outer measures the replay loop, including timing record creation, with resets, checks and paint excluded.

| Rows / scenario | JS (scan bundle) | Scan Wasm | JS (ready bundle) | Ready Wasm | JS (lean bundle) | Lean Wasm |
| --- | --- | --- | --- | --- | --- | --- |
| 128/sparse | 0.020 / 0.070 / 0.090 / 0.090 | 0.465 / 0.080 / 0.545 / 0.560 | 0.025 / 0.070 / 0.095 / 0.100 | 0.120 / 0.080 / 0.200 / 0.215 | 0.020 / 0.065 / 0.085 / 0.095 | 0.105 / 0.075 / 0.185 / 0.200 |
| 128/dense | 0.025 / 0.075 / 0.095 / 0.095 | 0.355 / 0.095 / 0.435 / 0.435 | 0.025 / 0.075 / 0.100 / 0.105 | 0.365 / 0.080 / 0.445 / 0.450 | 0.030 / 0.075 / 0.100 / 0.105 | 0.305 / 0.085 / 0.390 / 0.390 |
| 128/switch | 0.010 / 0.065 / 0.085 / 0.090 | 0.605 / 0.080 / 0.680 / 0.685 | 0.015 / 0.070 / 0.090 / 0.090 | 0.105 / 0.080 / 0.190 / 0.195 | 0.015 / 0.065 / 0.080 / 0.085 | 0.070 / 0.080 / 0.155 / 0.155 |
| 128/churn | 0.015 / 0.120 / 0.135 / 0.140 | 0.265 / 0.145 / 0.405 / 0.410 | 0.015 / 0.125 / 0.145 / 0.145 | 0.075 / 0.130 / 0.195 / 0.200 | 0.015 / 0.120 / 0.135 / 0.145 | 0.070 / 0.115 / 0.195 / 0.205 |
| 128/diamond | 0.015 / 0.040 / 0.050 / 0.055 | 0.635 / 0.055 / 0.680 / 0.690 | 0.015 / 0.040 / 0.050 / 0.055 | 0.110 / 0.040 / 0.160 / 0.165 | 0.010 / 0.040 / 0.055 / 0.060 | 0.090 / 0.040 / 0.130 / 0.145 |
| 1280/sparse | 0.020 / 0.050 / 0.070 / 0.085 | 3.785 / 0.080 / 3.865 / 3.875 | 0.015 / 0.060 / 0.075 / 0.085 | 0.115 / 0.065 / 0.185 / 0.185 | 0.015 / 0.055 / 0.070 / 0.080 | 0.095 / 0.060 / 0.155 / 0.165 |
| 1280/dense | 0.135 / 0.070 / 0.205 / 0.205 | 3.490 / 0.100 / 3.595 / 3.600 | 0.145 / 0.075 / 0.215 / 0.220 | 4.040 / 0.100 / 4.135 / 4.135 | 0.145 / 0.075 / 0.220 / 0.220 | 3.455 / 0.105 / 3.540 / 3.550 |
| 1280/switch | 0.010 / 0.045 / 0.060 / 0.065 | 6.025 / 0.090 / 6.095 / 6.105 | 0.010 / 0.050 / 0.060 / 0.065 | 0.090 / 0.055 / 0.150 / 0.160 | 0.010 / 0.050 / 0.060 / 0.065 | 0.080 / 0.060 / 0.140 / 0.150 |
| 1280/churn | 0.010 / 0.045 / 0.050 / 0.055 | 2.100 / 0.060 / 2.160 / 2.170 | 0.005 / 0.045 / 0.045 / 0.050 | 0.085 / 0.040 / 0.130 / 0.135 | 0.010 / 0.040 / 0.050 / 0.060 | 0.065 / 0.050 / 0.110 / 0.120 |
| 1280/diamond | 0.015 / 0.020 / 0.040 / 0.040 | 4.005 / 0.030 / 4.040 / 4.045 | 0.005 / 0.025 / 0.035 / 0.040 | 0.115 / 0.030 / 0.140 / 0.155 | 0.010 / 0.025 / 0.035 / 0.040 | 0.100 / 0.025 / 0.130 / 0.135 |

At 1,280 rows, scan to lean reduces sparse core from 3.785 to 0.095 ms (40 times), switch from 6.025 to 0.080 ms (75 times), churn from 2.100 to 0.065 ms (32 times) and diamond from 4.005 to 0.100 ms (40 times). The corresponding lean outer spans are 0.165, 0.150, 0.120 and 0.135 ms, compared with paired JS at 0.080, 0.065, 0.060 and 0.040 ms. The ready control already accounts for most of the improvement. Lean core is about 11 to 24% lower than ready in these four cases. Separate-run comparisons are descriptive, not estimates of individual compiler effects.

Dense global fanout differs. At 1,280 rows published scan, published ready and lean core medians are 3.490, 4.040 and 3.455 ms respectively. Lean total is 3.540 ms, compared with 0.220 ms for its paired JS. At 128 rows, lean outer spans are 1.4 to 3.7 times those of paired JS across the five scenarios. At 1,280 rows the non-dense lean outer spans are 2.0 to 3.4 times those of JS, and dense is 16.1 times. Small browser core intervals round to zero or a few clock steps, so use outer spans rather than ratios of tiny core values for these comparisons. JS remains faster on this workload. No frame-rate improvement follows from the replay times alone.

## Node warm and cold replays

Warm data uses production engines without DOM and with a no-op subscriber. Each cell is **core / bridge / total / outer**. Node bridge includes packing, projection and callback overhead, not browser rendering.

| Rows / scenario | js | published-scan | published-ready | lean-ready |
| --- | --- | --- | --- | --- |
| 128/sparse | 0.011 / 0.015 / 0.027 / 0.037 | 0.418 / 0.026 / 0.443 / 0.459 | 0.092 / 0.024 / 0.116 / 0.132 | 0.073 / 0.025 / 0.098 / 0.115 |
| 128/dense | 0.016 / 0.003 / 0.019 / 0.021 | 0.344 / 0.005 / 0.349 / 0.352 | 0.346 / 0.006 / 0.351 / 0.355 | 0.269 / 0.006 / 0.276 / 0.279 |
| 128/switch | 0.014 / 0.008 / 0.022 / 0.028 | 0.592 / 0.017 / 0.610 / 0.617 | 0.075 / 0.016 / 0.090 / 0.099 | 0.061 / 0.016 / 0.076 / 0.084 |
| 128/churn | 0.011 / 0.008 / 0.020 / 0.025 | 0.230 / 0.016 / 0.248 / 0.258 | 0.062 / 0.015 / 0.077 / 0.085 | 0.050 / 0.015 / 0.065 / 0.073 |
| 128/diamond | 0.008 / 0.006 / 0.015 / 0.018 | 0.431 / 0.013 / 0.444 / 0.448 | 0.090 / 0.012 / 0.102 / 0.107 | 0.073 / 0.012 / 0.085 / 0.090 |
| 1280/sparse | 0.010 / 0.013 / 0.022 / 0.029 | 3.693 / 0.040 / 3.738 / 3.757 | 0.086 / 0.020 / 0.107 / 0.116 | 0.071 / 0.019 / 0.090 / 0.099 |
| 1280/dense | 0.256 / 0.003 / 0.259 / 0.261 | 3.343 / 0.009 / 3.352 / 3.355 | 3.775 / 0.008 / 3.783 / 3.787 | 3.019 / 0.008 / 3.029 / 3.032 |
| 1280/switch | 0.007 / 0.006 / 0.014 / 0.018 | 5.951 / 0.035 / 5.992 / 6.006 | 0.077 / 0.015 / 0.093 / 0.099 | 0.063 / 0.014 / 0.078 / 0.083 |
| 1280/churn | 0.006 / 0.006 / 0.012 / 0.016 | 1.973 / 0.021 / 1.993 / 2.002 | 0.063 / 0.012 / 0.076 / 0.082 | 0.049 / 0.012 / 0.061 / 0.066 |
| 1280/diamond | 0.008 / 0.006 / 0.014 / 0.017 | 3.921 / 0.022 / 3.943 / 3.953 | 0.092 / 0.011 / 0.104 / 0.109 | 0.075 / 0.011 / 0.086 / 0.091 |

The Node results confirm the direction of the browser results without the DOM: lean reduces large sparse core from 3.693 to 0.071 ms, switch from 5.951 to 0.063 ms, churn from 1.973 to 0.049 ms, and diamond from 3.921 to 0.075 ms. Dense lean core at 3.019 ms is still about 12 times the JS core of 0.256 ms. Differences between Node and browser are not isolated DOM costs.

Cold Node measures a fresh process for each trial, excluding process launch, common imports, trace preparation and disposal. Load includes engine import and, for Wasm, module import, file read and instantiation. Setup creates the graph, initial projection and subscriber. First is the first transaction only, not a full replay. Each cell below is the range of per-scenario medians for the five scenarios at that size, not a raw sample range. Through-first is measured per sample.

| Rows | Engine | Load | Setup | First total | Through-first |
| --- | --- | --- | --- | --- | --- |
| 128 | js | 0.454 to 0.519 | 0.391 to 0.428 | 0.172 to 0.228 | 1.066 to 1.107 |
| 128 | published-scan | 5.173 to 5.413 | 0.725 to 0.822 | 0.261 to 0.293 | 6.238 to 6.507 |
| 128 | published-ready | 5.318 to 5.375 | 0.916 to 1.020 | 0.326 to 0.366 | 6.542 to 6.764 |
| 128 | lean-ready | 5.159 to 5.351 | 1.056 to 1.094 | 0.326 to 0.380 | 6.574 to 6.780 |
| 1280 | js | 0.459 to 0.472 | 0.957 to 1.160 | 0.169 to 0.465 | 1.669 to 2.049 |
| 1280 | published-scan | 5.199 to 5.472 | 1.753 to 2.009 | 0.375 to 0.801 | 7.459 to 7.890 |
| 1280 | published-ready | 5.173 to 5.590 | 2.669 to 3.287 | 0.360 to 0.928 | 8.590 to 9.455 |
| 1280 | lean-ready | 5.110 to 5.383 | 2.724 to 3.459 | 0.371 to 0.950 | 8.714 to 9.118 |

## Instrumented browser transaction phases

This is a separate frontend build with probes in the common store/app. The Wasm binary and loader are unchanged. It checks the same workbook, DOM and controls as production. This attribution experiment changes frontend timing overhead and possibly JS optimization, so do not subtract durations between these reports.

Each cell is **core / DOM / bridge / outer**. DOM is the sum of time inside the production changed-projection subscriber and the synchronous control update code. It includes comparisons, checks and DOM writes, not browser style calculation, layout, paint or GPU work. DOM is part of bridge. The script also reports preparation, projection, publication, subscriber, controls, other and total separately. The publication column is an exact count per replay, identical across every recorded sample and engine.

| Rows / scenario | Publications | JS (scan bundle) | Scan Wasm | JS (ready bundle) | Ready Wasm | JS (lean bundle) | Lean Wasm |
| --- | --- | --- | --- | --- | --- | --- | --- |
| 128/sparse | 3 | 0.020 / 0.025 / 0.100 / 0.140 | 0.445 / 0.025 / 0.110 / 0.555 | 0.020 / 0.025 / 0.120 / 0.155 | 0.130 / 0.025 / 0.120 / 0.260 | 0.020 / 0.020 / 0.100 / 0.135 | 0.105 / 0.025 / 0.130 / 0.235 |
| 128/dense | 11 | 0.025 / 0.055 / 0.075 / 0.115 | 0.360 / 0.060 / 0.090 / 0.445 | 0.030 / 0.055 / 0.075 / 0.115 | 0.385 / 0.065 / 0.085 / 0.505 | 0.030 / 0.060 / 0.075 / 0.115 | 0.330 / 0.055 / 0.080 / 0.420 |
| 128/switch | 4 | 0.015 / 0.045 / 0.085 / 0.120 | 0.625 / 0.045 / 0.090 / 0.720 | 0.015 / 0.050 / 0.085 / 0.115 | 0.090 / 0.045 / 0.100 / 0.205 | 0.015 / 0.045 / 0.080 / 0.105 | 0.080 / 0.045 / 0.095 / 0.185 |
| 128/churn | 20 | 0.015 / 0.105 / 0.145 / 0.165 | 0.280 / 0.105 / 0.150 / 0.470 | 0.020 / 0.105 / 0.145 / 0.175 | 0.080 / 0.100 / 0.165 / 0.250 | 0.020 / 0.100 / 0.150 / 0.175 | 0.075 / 0.110 / 0.165 / 0.240 |
| 128/diamond | 3 | 0.010 / 0.015 / 0.055 / 0.075 | 0.490 / 0.020 / 0.065 / 0.560 | 0.010 / 0.020 / 0.050 / 0.075 | 0.130 / 0.020 / 0.065 / 0.205 | 0.010 / 0.020 / 0.060 / 0.075 | 0.095 / 0.015 / 0.050 / 0.150 |
| 1280/sparse | 2 | 0.020 / 0.020 / 0.090 / 0.120 | 3.785 / 0.020 / 0.120 / 3.915 | 0.015 / 0.015 / 0.090 / 0.120 | 0.110 / 0.015 / 0.095 / 0.235 | 0.015 / 0.020 / 0.090 / 0.110 | 0.090 / 0.020 / 0.100 / 0.195 |
| 1280/dense | 11 | 0.150 / 0.060 / 0.080 / 0.225 | 3.565 / 0.080 / 0.110 / 3.660 | 0.170 / 0.070 / 0.085 / 0.250 | 4.085 / 0.080 / 0.105 / 4.200 | 0.155 / 0.070 / 0.090 / 0.250 | 3.360 / 0.085 / 0.105 / 3.460 |
| 1280/switch | 1 | 0.010 / 0.025 / 0.070 / 0.085 | 6.050 / 0.045 / 0.100 / 6.190 | 0.010 / 0.020 / 0.060 / 0.075 | 0.095 / 0.025 / 0.080 / 0.160 | 0.010 / 0.025 / 0.060 / 0.080 | 0.075 / 0.035 / 0.070 / 0.155 |
| 1280/churn | 0 | 0.010 / 0.020 / 0.060 / 0.080 | 2.040 / 0.030 / 0.085 / 2.135 | 0.010 / 0.020 / 0.060 / 0.075 | 0.090 / 0.020 / 0.070 / 0.170 | 0.015 / 0.020 / 0.060 / 0.080 | 0.070 / 0.020 / 0.060 / 0.140 |
| 1280/diamond | 0 | 0.010 / 0.005 / 0.045 / 0.060 | 3.990 / 0.005 / 0.055 / 4.050 | 0.010 / 0.005 / 0.045 / 0.060 | 0.120 / 0.005 / 0.045 / 0.180 | 0.010 / 0.005 / 0.040 / 0.055 | 0.095 / 0.005 / 0.045 / 0.155 |

Small churn has 20 changed projections; large churn has none because its child changes miss the visible projection. Large diamond likewise publishes none, though core still executes. Both dense cases publish 11 projections. The fixed visible grid therefore does not grow with workbook size.

For large lean Wasm sparse, the instrumented median core is 0.090 ms, bridge 0.100 ms, DOM 0.020 ms and outer 0.195 ms. For small lean churn, DOM is 0.110 ms compared with core 0.075 ms. This contrasts with dense lean at 1,280 rows, where core is 3.360 ms and DOM is 0.085 ms. The probe data supports a lower core cost for local updates and a higher share of synchronous frontend overhead after that improvement. It does not isolate paint or imply all bridge cost is DOM.

## Trusted input

Each cell is **core / synchronous total / double rAF** for a real Playwright Enter edit. A1 is a local edit; global is the global input. The clock starts in the trusted handler after filling the field and ends in the second animation frame callback. It excludes OS input dispatch and does not confirm paint or display completion.

| Rows / edit | JS (scan bundle) | Scan Wasm | JS (ready bundle) | Ready Wasm | JS (lean bundle) | Lean Wasm |
| --- | --- | --- | --- | --- | --- | --- |
| 128/A1 | 0.000 / 0.030 / 30.335 | 0.020 / 0.050 / 30.350 | 0.005 / 0.030 / 30.380 | 0.015 / 0.045 / 30.440 | 0.005 / 0.030 / 30.420 | 0.015 / 0.045 / 30.330 |
| 128/global | 0.005 / 0.045 / 30.245 | 0.035 / 0.075 / 30.450 | 0.010 / 0.055 / 30.340 | 0.070 / 0.110 / 30.320 | 0.005 / 0.050 / 30.305 | 0.050 / 0.095 / 30.335 |
| 1280/A1 | 0.005 / 0.040 / 30.235 | 0.110 / 0.140 / 30.140 | 0.005 / 0.045 / 30.295 | 0.015 / 0.045 / 30.385 | 0.005 / 0.035 / 30.525 | 0.015 / 0.045 / 30.445 |
| 1280/global | 0.015 / 0.075 / 30.445 | 0.270 / 0.315 / 30.460 | 0.020 / 0.075 / 30.390 | 0.565 / 0.605 / 30.520 | 0.015 / 0.075 / 30.400 | 0.505 / 0.545 / 30.370 |

The large A1 edit falls from 0.140 ms synchronous total for scan to 0.045 ms for lean (paired JS 0.035 ms). The large global edit rises from 0.315 ms for scan to 0.605 ms for ready and 0.545 ms for lean (paired JS 0.075 ms). Across all pairs the double-rAF medians range from 30.140 to 30.525 ms. This proxy has little resolution for differences of this size in synchronous handling.

## Startup

The following measurements use the instrumented frontend only. Seven fresh Playwright contexts per engine/size navigate the local Vite preview server in an existing browser process. Startup is not a browser launch, fresh OS cache, production-navigation measurement or first paint. Navigation readiness is immediately after the initial settled projection and controls are enabled. Loader time for Wasm includes fetch, compilation, instantiation, initialization and async scheduling. It does not isolate compilation. JS fetches no Wasm.

| Rows | Build | Engine | Load start | Wasm load | Initial setup | Navigation ready |
| --- | --- | --- | --- | --- | --- | --- |
| 128 | published-scan | js | 33.635 | 0.000 | 7.380 | 42.335 |
| 128 | published-scan | wasm | 34.710 | 10.620 | 8.375 | 53.155 |
| 128 | published-ready | js | 33.590 | 0.000 | 7.270 | 40.725 |
| 128 | published-ready | wasm | 33.235 | 11.630 | 8.580 | 52.430 |
| 128 | lean-ready | js | 32.990 | 0.000 | 7.245 | 41.180 |
| 128 | lean-ready | wasm | 32.470 | 10.355 | 8.890 | 52.100 |
| 1280 | published-scan | js | 32.015 | 0.000 | 7.690 | 39.640 |
| 1280 | published-scan | wasm | 33.440 | 9.360 | 9.275 | 53.455 |
| 1280 | published-ready | js | 34.500 | 0.000 | 7.915 | 42.245 |
| 1280 | published-ready | wasm | 32.130 | 8.660 | 10.820 | 52.170 |
| 1280 | lean-ready | js | 32.605 | 0.000 | 7.790 | 40.510 |
| 1280 | lean-ready | wasm | 33.245 | 8.775 | 10.415 | 52.050 |

JS readiness medians are 39.640 to 42.335 ms; Wasm medians are 52.050 to 53.455 ms. Loader waits are 8.660 to 11.630 ms. There is no clear startup advantage for one Wasm build at this sample size. The scan 128-row Wasm readiness p95 is 83.860 ms, compared with median 53.155 ms; with seven samples p95 is the maximum. The larger candidate binary does not translate into an observed increase in median readiness, but the reports cannot separate the effects of transfer, compilation or scheduling.

## Resource sizes and memory observations

| Mode | Raw Wasm bytes | Generated loader bytes | Production grid JS bytes | Production grid CSS bytes | Wasm encoded body bytes | Wasm transfer bytes |
| --- | --- | --- | --- | --- | --- | --- |
| published-scan | 37125 | 67795 | 55637 | 2736 | 15135 | 15435 |
| published-ready | 47808 | 67907 | 55684 | 2736 | 19810 | 20110 |
| lean-ready | 54465 | 68027 | 55735 | 2736 | 21388 | 21688 |

Raw Wasm and generated loader sizes are on-disk uncompressed artifacts. Do not add the generated loader to the bundled grid JS size as an independent browser resource. Production HTML is 4,009 bytes for each build. Encoded and transfer sizes are the actual browser Resource Timing entry for the Wasm fetch in the instrumented frontend, constant across both sizes and all seven Wasm startup samples per size. JS fetches none. These are not total page network bytes. The Wasm resource duration medians for 128 / 1,280 rows are 2.545 / 2.250 ms for scan, 2.675 / 2.700 ms for ready and 2.960 / 2.930 ms for lean. Transfer and compilation can overlap. Lean raw Wasm is 46.7% larger than scan; lean transfer is 40.5% larger.

All 42 Wasm startup samples report 16,908,288 bytes of linear memory capacity. All 30 production Node capacity records report this same capacity at start, end and disposal. It is reserved capacity rather than used heap or allocation volume. Counted ready and lean report identical scheduler-index metrics:

| Rows | Initial live edges | Initial index bytes | Post-churn live edges | Post-churn index bytes | Disposed live edges | Disposed index bytes |
| --- | --- | --- | --- | --- | --- | --- |
| 128 | 1153 | 47376 | 1159 | 47568 | 0 | 4096 |
| 1280 | 11521 | 464272 | 11529 | 464528 | 0 | 32768 |

The index metrics are from counted runs, not production timing. They measure runtime-reported index storage, not all allocations. The other scenarios leave index bytes and live edge counts unchanged through replay. Scan has no counted index record. No comparable JS heap, browser RSS, retained memory or allocation-traffic result was collected.

## Separate CPU profiles

The production browser also records a separate CDP renderer profile for 1,280-row sparse replays with resets, requested workload 500 ms and 1 ms sampling interval. The profiles are not elapsed replay samples.

| Mode | Engine | Replays | Leaf samples | Wasm leaf samples | Page JS leaf samples | GC leaf samples | Idle | Other |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| published-scan | js | 7376 | 477 | 0 | 343 | 3 | 1 | 130 |
| published-scan | wasm | 67 | 477 | 456 | 13 | 0 | 1 | 7 |
| published-ready | js | 5559 | 477 | 0 | 377 | 1 | 2 | 97 |
| published-ready | wasm | 2220 | 475 | 324 | 116 | 0 | 1 | 34 |
| lean-ready | js | 5471 | 477 | 0 | 394 | 0 | 1 | 82 |
| lean-ready | wasm | 2540 | 472 | 296 | 121 | 1 | 2 | 52 |

Wasm leaf samples drop from 456 of 477 for scan to 324 of 475 for ready and 296 of 472 for lean. The workload includes resets and the profile includes profiler and timing overhead. These counts are not an estimate of isolated Wasm core, bridge, DOM or paint time. More replays fit inside the fixed profile window as the workload changes.

## Reproduce the analysis

Run `python3 experiments/web-research-evaluation/spreadsheet/analyze-results.py` at the repository root. The script reads retained JSON and verification manifests only and prints recomputed medians, p95, resource summaries and SHA-256 hashes. It exits if a checked record differs. The raw files and previous setup documents are unchanged. Timing evidence hashes:

| Raw timing report | SHA-256 |
| --- | --- |
| results/lean-ready.browser-first.json | bc7bf239b19352c83475a23074bf247e76d1381676fe62fa4742f587474dc789 |
| results/lean-ready.phase-timings.json | eb87f500c0a6a0405899ab755921aa4f66ced0cf4d5d36487ab6113e65e670c5 |
| results/node-timings.json | 5f23c62eb43894f52fdaa9c2dea3346158952acf0c205af6fd71a720d89acc07 |
| results/published-ready.browser-first.json | 06b73211ebcc780194863f2f1f2d9a7cf60888e698e75786083b4102beaaf041 |
| results/published-ready.phase-timings.json | 0fb14bea503d719cf7c4fefffc037eee35cc278b8a26c2c2ad172fa2d0d7519f |
| results/published-scan.browser-first.json | 1670f91d4252d013ae0a191d4c5e51e4bbdcb0ab5ce4036a6c985aeafc6cf22b |
| results/published-scan.phase-timings.json | 593eeab99009f89e7935c3bf5ce707ee2ffde97a02312b272317b68618ec7c0a |

Verification evidence is pinned in the same script output. Artifact SHA-256 for the production Wasm shared by each pair of frontends:

| Mode | Wasm SHA-256 |
| --- | --- |
| published-scan | c30434fa98596d6c93feedf1c8e01dfaffe1a0beb94fbec8f01be5a70c1639d6 |
| published-ready | e2a13103f02838601cf6fe98473afbb309aa3dbfa835b6c9d220be2e16ee089e |
| lean-ready | 102fd56a647c8b593def026051d0266218fa948cc8530005f19a3a656e649b03 |


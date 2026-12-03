# Dense core phase attribution

The exact original ready4 B Wasm core took 1.139 ms per large dense replay versus 0.201 ms for JS, a 5.66x median ratio. Native marker samples concentrate in dispatch/representation and queue/order. The Node Wasm samples concentrate in the dispatch stack category, but the inspector fails to separate queue/order and notifications. The data does not establish an exclusive Wasm phase cost breakdown or the cost of a scalar addition.

## Evidence and scope

The archived fixture has 1,280 rows, 12 batches, 13 effective writes and one reset batch. Both engines perform 16,640 formula evaluations per trace. The native count variant records 66,625 queue/order scope entries, 16,653 notification entries, 16,653 dispatch entries, 16,640 formula entries and 16,653 refresh entries. Queue entries include nested calls. The JS count variant records 16,653 calls to enqueueDependents, 16,640 edge visits, 16,640 enqueues and 16,640 each of recompute and storeValue. The phase timings use uncounted variants.

The core boundary is the existing workbook engine application, with Wasm input preparation, store projection publication, reset and oracle checks outside the interval. The JS engine performs its batch validation inside its application. Native times include sheet_apply but exclude action copying. Native baseline is a rebuilt probe with markers compiled away, not the original production native executable.

The analyzer checked all 78 phase archive members, the 76 build-manifest file pins, all 578 feasibility archive members, all ten fixture hashes, the phase verification report and the original production JS/Wasm oracle reports. It checked the exact marker insertion and noinline source changes against the unmodified source hashes. All 80 phase fixture/variant verification rows passed, including effective action counts, full-cell and reset checks and disposal. The independent oracle digest is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. The original Wasm binary and loader match the feasibility archive byte for byte. The matching production JS and Wasm verification reports each record 970 events and 20 workbook lifetimes.

| Artifact | SHA-256 |
| --- | --- |
| Raw timing | `539a831f4f91eb7664adbe40d3078811be022c4f45d16ec24063d05458efe564` |
| Window log | `19524c47e33f7e878e37802973bb68a8a60ad9ced41c36349902bea37e545643` |
| Phase build manifest | `d3c12b5988a1b1191b9ca822fe4415cd46c89ac30c34f2f40f072ab053feeeef` |
| Dense fixture | `63b5fcdb0f3573bc24d5a7d12c26afc54a85405ad161642aab82598d50fdc85e` |
| Original Wasm | `110d37494a65a3983563ed6053e1632892c167deb9e67c700fb1a529626ac513` |
| Original JS | `4395016d5e7732aeeb9b9d419634266e8d0ddae51e62db37960a477184dd611a` |
| Optimized named Wasm | `48f2396a53d80db40015c39e768b56cf3b1823539e333e1c0cc91e4f16fa068d` |
| Noinline named Wasm | `467fa576972aa8ff9b88824f522a299d84bdd4dd2a22adc235d6cdcb0cacea33` |

The quiet-window log records two core passes at 06:29:08 and 06:29:12, core completion at 06:29:15, DOM verification and timing stages at 06:29:15 and 06:29:35, then the dense phase stage from 06:29:53 to 06:30:08, all local time on 2026-12-03. Each core pass lists all ten cases in the same case order. The DOM verification lines each report matching oracles and six bundles. The phase report's 17 variants follow the fixed run.py order. Only the stage times are independently logged. There are no per-variant timestamps or randomized phase orders.

## Core controls and perturbation

All 85 elapsed records passed arithmetic and shape checks. Each row has five samples. Milliseconds per replay divide raw coreNs by 200 replays, the prescribed runner default. The raw JSON and window log omit the actual PHASE_REPS setting, so the absolute normalization assumes that default. Ratios do not depend on it.

| Variant | Median ms | Min to max ms | Median change vs reference |
| --- | ---: | ---: | ---: |
| Native baseline | 0.7525 | 0.7308 to 0.7758 | |
| Native markers only | 0.7809 | 0.7728 to 0.7838 | +3.77% vs baseline |
| Native 100 us | 0.7823 | 0.7810 to 0.7830 | +0.17% vs markers |
| Native 257 us | 0.7811 | 0.7729 to 0.8101 | +0.02% vs markers |
| JS original control | 0.2013 | 0.1487 to 0.2095 | |
| JS profile 100 us | 0.1747 | 0.1583 to 0.2449 | -13.19% vs JS control |
| JS profile 257 us | 0.1506 | 0.1499 to 0.1564 | -25.17% vs JS control |
| JS noinline control | 0.3416 | 0.3409 to 0.3450 | +69.75% vs JS control |
| JS noinline profile 100 us | 0.3604 | 0.3499 to 0.3739 | +5.49% vs noinline control |
| JS noinline profile 257 us | 0.3527 | 0.3440 to 0.3528 | +3.24% vs noinline control |
| Exact original Wasm control | 1.1393 | 1.1346 to 1.1819 | +466.07% vs JS control |
| Named noinline Wasm control | 1.1421 | 1.1108 to 1.1526 | +0.25% vs original |
| Named noinline Wasm profile 100 us | 1.2433 | 1.2041 to 1.2765 | +8.86% vs named noinline control |
| Named noinline Wasm profile 257 us | 1.1432 | 1.1356 to 1.1603 | +0.09% vs named noinline control |
| Named optimized Wasm control | 1.1318 | 1.1239 to 1.1460 | -0.65% vs original |
| Named optimized Wasm profile 100 us | 1.2090 | 1.1909 to 1.3376 | +6.82% vs named optimized control |
| Named optimized Wasm profile 257 us | 1.2084 | 1.1850 to 1.2420 | +6.77% vs named optimized control |

The difference of original control medians is 0.9380 ms per replay. This is a residual gap, not a sum of phase costs. JS control samples in acquisition order are 0.1566, 0.1487, 0.2013, 0.2084 and 0.2095 ms. The later three samples are slower. The 257 us profile stays near the faster JS regime. The ratio across the extrema of the two separate control sets is 5.42x to 7.95x, not a confidence interval or a pairing of observations. Neither JS profiling result measures a stable profiler overhead. There are no JIT event traces to identify tier changes or other causes of the variation. Disabling TurboFan inlining changes performance materially. C noinline affects compilation but cannot guarantee that Node preserves every Wasm call frame.

## Native thread CPU samples

Each cell shows hits and percent of that interval's core hits. These are exclusive marker categories for the instrumented native program. Nested queue operations replace the marker of the enclosing function, so notification excludes these queue hits.

| Category | 100 us requested, n=191 | 257 us requested, n=195 |
| --- | ---: | ---: |
| Queue/order | 72 (37.7%) | 66 (33.8%) |
| Notification remainder | 5 (2.6%) | 6 (3.1%) |
| Dispatch/representation | 98 (51.3%) | 111 (56.9%) |
| Formula body | 0 (0.0%) | 0 (0.0%) |
| Refresh | 11 (5.8%) | 8 (4.1%) |
| Other | 5 (2.6%) | 4 (2.1%) |

Dispatch and queue combined account for 170/191 (89.0%) and 177/195 (90.8%) of the observed hits. Native markers add about 3.8% to the unmarked median; the sampling runs are close to the marker-only median. The individual sample hit counts are 39, 39, 38, 38, 37 and 41, 38, 39, 38, 39, respectively. Aggregate core wall time per delivered in-core hit is 4.10 ms and 4.03 ms. This is not the CPU timer's actual delivery interval, but the sparse hit rate is important. The requested timer intervals did not produce the expected density of in-core hits, and the nearly identical hit counts do not establish independent sampling resolutions.

As an indication of finite sample uncertainty, nominal 95% Wilson intervals under independent binomial sampling are 31.1% to 44.7% and 27.6% to 40.7% for queue, 44.3% to 58.3% and 49.9% to 63.7% for dispatch, and 0% to 2.0% and 0% to 1.9% for formula. Individual sample queue shares range from 23.7% to 43.6% and 20.5% to 44.7%; dispatch shares range from 39.5% to 60.5% and 39.5% to 71.8%. Delayed signal delivery, periodic aliasing and marker/compiler effects mean the nominal intervals are not calibrated error bounds. In particular, zero formula hits does not establish zero formula cost or a valid upper bound on it. CPU marker shares cannot be multiplied by the baseline wall time to recover an exact phase duration.

## Node Wasm stack samples

Each cell is a hit count and share of core samples. The classifier chooses the deepest recognized function on each stack. It excludes hits that lack coreApply. The noinline variant uses the same cumulative B source with C noinline annotations at phase boundaries; the optimized named variant uses unmodified B source and -g2 names. Neither sampled variant is the exact original binary.

| Profile | Core hits | Outside hits | Queue/order | Notification | Dispatch/representation | Formula | Refresh | Other |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Optimized 100 us | 7,546 | 775 | 0 (0.0%) | 0 (0.0%) | 5,114 (67.8%) | 473 (6.3%) | 536 (7.1%) | 1,423 (18.9%) |
| Optimized 257 us | 3,747 | 365 | 0 (0.0%) | 0 (0.0%) | 2,555 (68.2%) | 273 (7.3%) | 292 (7.8%) | 627 (16.7%) |
| Noinline 100 us | 7,551 | 746 | 5 (0.1%) | 0 (0.0%) | 5,417 (71.7%) | 455 (6.0%) | 451 (6.0%) | 1,223 (16.2%) |
| Noinline 257 us | 3,544 | 371 | 6 (0.2%) | 0 (0.0%) | 2,443 (68.9%) | 203 (5.7%) | 234 (6.6%) | 658 (18.6%) |

Dispatch comprises 67.8% to 71.7% of core stack hits. The nominal iid 95% intervals for the four dispatch shares are 66.7% to 68.8%, 66.7% to 69.7%, 70.7% to 72.7% and 67.4% to 70.4%, respectively. Formula body shares range from 5.7% to 7.3%. The recognized formula leaf is rizz_sheet_dependent_value, whose generated C takes two boxed arguments and calls the add builtin. These are not ALU-only samples. Refresh accounts for 6.0% to 7.8% of stack hits.

The strongest leaf counts are rz_heap_advance_current (3,800, 1,887, 3,665, 1,671), rz_ticked (1,132, 496, 1,062, 613) and sheet_apply (1,346, 575, 1,091, 620), in the profile order above. The queue and notification categories are unresolved, not negligible. The verified call counts are nonzero and native marker sampling observes substantial queue work. Inlined or absent frames can assign that work to dispatch or other. No raw inspector ancestry survives in the timing report, so one cannot independently recover the hidden queue/notification shares. Counts and proportions from these stacks cannot be substituted for the exclusive native marker categories.

## Node JS stack samples

The JS classifier has four labels, not the six exclusive native labels. enqueueDependents visits edges, tests queue membership and appends to rank queues. propagate clears queued bits, iterates rank queues and invokes recompute. Queue/order is therefore mixed into notification and bookkeeping, and dispatch/representation and refresh are not separately identified by this classifier.

| Profile | Core hits | Outside hits | Notification/queue | Formula | Bookkeeping | Other |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Optimized 100 us | 1,119 | 165 | 0 (0.0%) | 0 (0.0%) | 1,083 (96.8%) | 36 (3.2%) |
| Optimized 257 us | 472 | 64 | 0 (0.0%) | 0 (0.0%) | 460 (97.5%) | 12 (2.5%) |
| Noinline 100 us | 2,177 | 255 | 650 (29.9%) | 310 (14.2%) | 1,195 (54.9%) | 22 (1.0%) |
| Noinline 257 us | 1,068 | 118 | 307 (28.7%) | 164 (15.4%) | 588 (55.1%) | 9 (0.8%) |

propagate accounts for 1,082 and 460 leaf hits in optimized JS. The optimized profiles do not resolve scalar evaluation and notifications. With inlining disabled, the nominal 95% intervals for formula are 12.8% to 15.8% and 13.3% to 17.6%; notification/queue intervals are 28.0% to 31.8% and 26.1% to 31.5%. The noinline control's 69.7% slowdown precludes extrapolating those shares to optimized JS.

## Arithmetic and reproduction

For every native sample, the analyzer checks the six hit counts against totalHits. For every Node profile sample it checks both the category sum and leaf-name sum against totalHits, validates outsideHits and checks that each directly recognized leaf count fits within its category count. The runner retains only aggregate leaves and categories, not the stacks, so the exclusive assignment of unrecognized leaves by ancestry cannot be independently reproduced. The JSON output includes all 85 checked samples, raw elapsed times, hit sums, aggregate phase shares, per-sample phase share ranges, nominal Wilson intervals and all control ratios.

Run only the offline analyzer, with a fresh output filename:

```sh
cd experiments/stable-dispatch-research/results/phases
python3 analyze.py /tmp/rizzo-phase-analysis-new.json
```

The analyzer reads only the archived report, log, scripts, exact phase artifacts and feasibility evidence. It does not execute a benchmark, rebuild or edit product code. The scripts directory preserves the measurement and preparation source for inspection. The original phase archive pins node.mjs and run.py. It does not independently pin native.c, phase.h or prepare.py; the current copies are hashed here, and the exact built binaries and instrumented source copies remain pinned by the original manifest.

The result prioritizes dispatch/representation and queue/order in native investigation. For Wasm the stack observations implicate the dispatch scope, but cannot establish the actual relative contribution of scheduler work, representation or arithmetic to the gap. Do not convert these observations into a per-formula latency or predicted optimized speedup.

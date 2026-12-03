# Held-out timing results

The frozen 50% rule beats always off in every case where it enables retention, on every target, in both run orders, for core median and p95. It performs about the same as always on across the case set. The rule misses a reproducible improvement at 73 rows with 5% global writes. It does not close the gap to the matched JS engine. This is evidence for a coarse application profile, not a calibrated crossover or a reason to enable retention by default.

Chromium 159.0.8154.6 measured the held-out engine and store bridge, **not the product DOM, layout or paint**. The product DOM reset API only accepts the training sizes. Node was v24.21.0. No new builds or timings were performed for this analysis.

## Evidence and method

- The exact four timing reports are in [raw](raw/). Gzip preserves their original JSON bytes. [source-hashes.json](source-hashes.json) records the SHA-256 of the uncompressed original files and their original scratch paths.
- The 15 exact binary oracle fixtures and manifest are in [fixtures](fixtures/). [frozen](frozen/) contains the pre-timing rule, runner sources, artifact manifest, independent JS oracle, and count profiler and metadata. The original count, native/Node verification and Chromium verification reports are in [raw](raw/). Their hashes match the pre-timing documentation. All 290 pinned artifact file hashes matched the original scratch tree at archive time. The binaries for the timed modes remain referenced by that manifest rather than duplicated here.
- The analyzer independently recomputed 4,983,320 cell values across all initial, trace, and reset snapshots. The exact effective counts, global writes, transaction counts, reset actions, and final state matched. The frozen counts and profile choices match the separate count report, with hits equal to rows times effective global writes in every case.
- The retained correctness reports cover 240 native, 270 Node, and 270 Chromium production/counted checks. All report disposal and all expected 80 trace and two reset batches. The timed reports cover the same number of production series across the two orders and retain 5,040 native, 5,670 Node, and 5,670 Chromium complete-trace samples. Each has 21 warm samples with 80 batch records. All 1,310,400 batch records passed the length and sum checks. The runner executes three precondition replays per series before sampling. [validation.json](validation.json) and [oracle.csv](oracle.csv) record the evidence counts.
- The two orders remain separate. Native core is the sum of monotonic nanoseconds around apply, converted to milliseconds. Node and Chromium core, bridge and total sum the store's per-batch measures in milliseconds. Outer measures the full trace loop. Setup, reset and disposal are outside the measured replay. Median is sorted sample 11; nearest-rank p95 is sorted sample 20. No samples were excluded. JS runs first for each case in both orders, followed by the rotated eight-mode order. [orders.csv](orders.csv) records the exact rotations.

Recompute all tables from the archive without executing any timed artifact:

```sh
python3 experiments/tail-retention-overhead/results/heldout/analyze.py --output-dir "$(mktemp -d)/analysis"
```

[stats.csv](stats.csv) has all 2,400 per-case median and p95 pairs, in milliseconds. [ratios.csv](ratios.csv) has 7,590 comparison pairs. [policy.csv](policy.csv) has all 540 per-statistic policy comparisons, including the two offline optima. [order-differences.csv](order-differences.csv) has all 1,200 reverse/forward pairs.

## Frozen policy versus fixed and offline choices

The policy uses ready4, scalar specialization and fusion. The archived choice file selects retention on for 11 cases and off for four. The local-striped profiles have 37.48%, 78.08% and 89.18% eligible advances for 73, 431 and 997 rows, respectively. None of the choices were changed after timing.

Each ratio below is selected time divided by the indicated reference. Each cell is the geometric mean of 30 case/order ratios, followed by the maximum in brackets. Each case/order has equal weight. This does not estimate aggregate application wall time. Offline best tail is the faster of ready-f1-t0 and ready-f1-t1 for that case, order, metric and statistic. Offline best mode includes all eight measured native or Wasm modes, excluding JS. Both offline minima use timing information unavailable to the frozen rule. A separate offline minimum for p95 is not an attainable per-replay oracle.

| Target | Metric | Statistic | Always off | Always on | Offline best tail | Offline best mode |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| Native | Core | Median | 0.624 [1.000] | 1.002 [1.159] | 1.010 [1.159] | 1.018 [1.159] |
| Native | Core | p95 | 0.633 [1.000] | 1.002 [1.253] | 1.013 [1.253] | 1.071 [1.484] |
| Node | Core | Median | 0.714 [1.000] | 0.997 [1.092] | 1.006 [1.092] | 1.021 [1.127] |
| Node | Core | p95 | 0.719 [1.000] | 0.998 [1.132] | 1.007 [1.132] | 1.048 [1.587] |
| Node | Total | Median | 0.722 [1.000] | 1.008 [1.133] | 1.011 [1.133] | 1.030 [1.170] |
| Node | Total | p95 | 0.727 [1.000] | 1.011 [1.378] | 1.017 [1.378] | 1.064 [1.577] |
| Chromium engine/store | Core | Median | 0.696 [1.000] | 0.999 [1.100] | 1.005 [1.100] | 1.022 [1.178] |
| Chromium engine/store | Core | p95 | 0.710 [1.000] | 0.975 [1.121] | 1.007 [1.121] | 1.058 [1.441] |
| Chromium engine/store | Total | Median | 0.709 [1.000] | 0.999 [1.111] | 1.008 [1.111] | 1.028 [1.266] |
| Chromium engine/store | Total | p95 | 0.720 [1.000] | 0.972 [1.057] | 1.005 [1.057] | 1.067 [1.459] |

The 22 enabled case/order pairs improve on always off for each target, and the eight disabled pairs equal always off by construction. Against always on, the eight disabled core medians are faster/slower/exactly equal in 5/3/0 native, 4/4/0 Node and 2/3/3 Chromium comparisons. The other 22 comparisons are identical by construction. Small Chromium differences at the timer resolution are not evidence of genuine changes.

The frozen rule's largest core median regret against the two-mode offline best is 15.9% native, 9.2% Node and 10.0% Chromium. All three maxima occur at 73-local-striped in reverse order. Retention on wins that case in both orders on all three targets for core median and p95, although its eligible fraction is only 37.48%. Core p95 regret peaks at 25.3% native and 13.2% Node on 431-local-only reverse, and 12.1% Chromium on 73-local-striped forward. Node total p95 regret peaks at 37.8% on 431-local-only reverse.

Expanding the offline reference to all eight modes raises the largest core p95 regret to 48.4% native, 58.7% Node and 44.1% Chromium. This includes fusion and scheduler choices as well as retention. The fixed policy is not a general optimum.

## Original product and matched JS

The following ratios use the same selected mode and separate case/order summaries. Each cell gives the geometric mean and observed range. All native/Node/Chromium comparisons use the original product scan from the same held-out run, not the training timings.

| Target | Metric | Statistic | Selected / product-scan | Selected / product-ready | Selected / matched JS |
| --- | --- | --- | ---: | ---: | ---: |
| Native | Core | Median | 0.103 [0.012, 0.222] | 0.478 [0.323, 0.923] | n/a |
| Native | Core | p95 | 0.111 [0.012, 0.314] | 0.491 [0.312, 1.112] | n/a |
| Node | Core | Median | 0.128 [0.016, 0.259] | 0.573 [0.411, 1.006] | 8.506 [5.627, 11.204] |
| Node | Core | p95 | 0.139 [0.017, 0.291] | 0.587 [0.397, 1.171] | 7.815 [3.319, 11.856] |
| Node | Total | Median | 0.139 [0.019, 0.273] | 0.589 [0.416, 1.129] | 6.167 [2.141, 8.758] |
| Node | Total | p95 | 0.150 [0.020, 0.329] | 0.602 [0.400, 1.368] | 5.775 [2.341, 8.580] |
| Chromium engine/store | Core | Median | 0.128 [0.016, 0.309] | 0.570 [0.409, 1.000] | 6.695 [3.000, 8.900] |
| Chromium engine/store | Core | p95 | 0.140 [0.017, 0.372] | 0.583 [0.319, 1.000] | 5.829 [2.857, 11.167] |
| Chromium engine/store | Total | Median | 0.141 [0.021, 0.351] | 0.587 [0.410, 1.086] | 4.716 [2.000, 7.266] |
| Chromium engine/store | Total | p95 | 0.152 [0.023, 0.469] | 0.597 [0.321, 1.056] | 4.496 [1.808, 7.944] |

The selected profile beats the original scan in every core median and p95 and every measured store total median and p95. The original ready comparison includes scalar specialization, fusion and retention. It is not an isolated retention estimate. All eight Wasm modes are slower than matched JS for every core and total median and p95 in both Node and Chromium. Even the most favorable Wasm/JS total median ratios among all modes are 2.120 in Node and 1.800 in Chromium.

## Mode effects

Each cell is the geometric mean of the 30 matched core ratios for median / p95. Ratios are candidate divided by reference. The per-case results, including bridge, total and outer, are in the CSVs.

| Comparison | Native | Node | Chromium engine/store |
| --- | ---: | ---: | ---: |
| Ready fused tail on/off | 0.623 / 0.632 | 0.716 / 0.720 | 0.697 / 0.728 |
| Ready unfused tail on/off | 0.543 / 0.540 | 0.610 / 0.607 | 0.626 / 0.621 |
| Scan fused tail on/off | 0.905 / 0.912 | 0.895 / 0.924 | 0.880 / 0.876 |
| Ready fused/unfused, tail off | 0.845 / 0.862 | 0.847 / 0.838 | 0.895 / 0.886 |
| Ready fused/unfused, tail on | 0.970 / 1.008 | 0.993 / 0.995 | 0.997 / 1.039 |
| Ready/scan, fused tail off | 0.186 / 0.201 | 0.196 / 0.207 | 0.204 / 0.219 |
| Ready/scan, fused tail on | 0.128 / 0.139 | 0.157 / 0.162 | 0.162 / 0.182 |

Scan gains less from retention than ready4. Both ready/scan pairings favor ready on all core medians and p95 values. Fusion consistently helps tail-off medians on native and usually helps on Wasm. With retention on, it is mixed. Zero-hit local-only fused ready tail on/off core median ratios range from 0.989 to 1.112 native, 0.978 to 1.123 Node and 1.000 to 1.231 Chromium. No timing ratio alone establishes the cause of these differences.

## Order and burst controls

The equal-count broadcast burst and stripe plans select the same mode. For the selected ready-f1-t1 mode, burst/stripe core median ratios across the six size/order pairs range from 0.941 to 1.022 native, 0.964 to 1.027 Node and 0.981 to 1.040 Chromium. Core p95 ranges are 0.647 to 0.989 native, 0.926 to 1.089 Node and 0.940 to 1.018 Chromium. Equal eligible fractions do not imply identical latency distributions.

Across all modes and cases, reverse/forward core median ratios range from 0.896 to 3.404 native, 0.911 to 1.136 Node and 0.875 to 2.200 Chromium. The core p95 ranges are 0.622 to 4.362 native, 0.715 to 2.238 Node and 0.727 to 1.579 Chromium. Native product-scan at 997-broadcast-heavy moves from 10.736/10.900 ms median/p95 forward to 36.542/47.545 ms reverse. Retain both observations. Chromium JS at 73-local-striped has the largest Chromium core median ratio across orders. The roughly 0.005 ms browser timer step matters for short traces. There is no basis to discard a block or assign all variation to mode order.

Both order blocks support the benefit where the frozen profile selects retention. The missed 73-local-striped improvement also replicates across both blocks. The measurements do not support retuning the threshold on held-out data, nor do they establish a universal default or DOM performance claim.

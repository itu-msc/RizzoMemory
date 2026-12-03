# Dense spreadsheet follow-up results

Delta has the lowest 1,280-row dense Node median and the lowest Node control core medians among indexed modes at both sizes. Retained-ready has a lower 128-row sparse total median (0.089369 ms versus delta 0.091470 ms). Lean-ready-retained-capture has the lowest 128-row dense median. Browser dense rankings vary with run order. The first-node shortcut reduces dense median core time in Node and both browser runs. Retained capture reduces dense reference-count mutations but does not yield a consistent elapsed-time gain across modes. At 1,280 rows, the lowest production dense median still takes about 11 times the JS core time in Node and 18 to 19 times its matched JS core time in Chromium.

## Method

The raw reports hold 21 warm replay samples per case after three preconditioning replays, seed `0x9b3472a1`, on the Ryzen 5 8600G, Node 24.21.0 and Chromium 159.0.8154.6. Node rotates all engine positions, covers both sizes and all five scenarios, and has no DOM subscriber work. Browser runs are serial by bundle, with JS and Wasm alternating first within each round. The fixed run covers all five scenarios at 1,280 rows; the reverse-labelled repeat measures dense for seven modes in a changed bundle order, not an exact reversal. These are separate distributions, not paired samples across Wasm modes. No cold, paint or layout measurements are present.

Offline reproduction (no builds or timings):

```sh
cd experiments/spreadsheet-dense-followup/results
sha256sum -c evidence.sha256
python3 analyze.py > summary.json
```

[Summary JSON](summary.json) contains raw-sample medians, nearest-rank p95 (20th of 21), all ordered pairwise ratios of medians within each report set, and ratios to the matched JS per report. The script checks the original aggregates, sums of batch metrics, seeded traces, artifact hashes and combined workbook verification. Ratios below use unrounded medians before display rounding; values less than one mean lower candidate time. Medians of individual fields need not add to the median total.

## Production dense measurements

Times are ms per entire 12-batch replay. Cells contain median / p95. The JS column is Wasm core / matched JS core and Wasm total / matched JS total, both ratios of medians.

### Node, 128 rows

| Mode | Core | Total | vs JS core / total |
|---|---:|---:|---:|
| js | 0.0300 / 0.0479 | 0.0378 / 0.0555 | reference |
| published-scan | 0.3368 / 0.3817 | 0.3473 / 0.4114 | 11.215 / 9.192 |
| published-ready | 0.3631 / 0.3789 | 0.3731 / 0.3963 | 12.089 / 9.877 |
| candidate-default-scan | 0.3387 / 0.3731 | 0.3467 / 0.3833 | 11.278 / 9.176 |
| lean-scan | 0.3068 / 0.3572 | 0.3190 / 0.3820 | 10.217 / 8.445 |
| lean-ready | 0.2827 / 0.3067 | 0.2928 / 0.3187 | 9.413 / 7.751 |
| lean-delta | 0.2935 / 0.3437 | 0.3063 / 0.3606 | 9.773 / 8.107 |
| lean-ready-no-dest | 0.3189 / 0.3472 | 0.3307 / 0.3638 | 10.618 / 8.752 |
| lean-ready-front-order | 0.2760 / 0.2942 | 0.2861 / 0.3057 | 9.191 / 7.573 |
| lean-scan-retained-capture | 0.2917 / 0.3193 | 0.3000 / 0.3324 | 9.714 / 7.940 |
| lean-ready-retained-capture | 0.2493 / 0.2665 | 0.2593 / 0.2779 | 8.300 / 6.863 |
| lean-ready-no-dest-retained-capture | 0.2939 / 0.3444 | 0.3039 / 0.3784 | 9.786 / 8.043 |

### Node, 1,280 rows

| Mode | Core | Total | vs JS core / total |
|---|---:|---:|---:|
| js | 0.2518 / 0.2612 | 0.2548 / 0.2643 | reference |
| published-scan | 3.3963 / 3.5275 | 3.4049 / 3.5430 | 13.490 / 13.366 |
| published-ready | 3.8948 / 4.1643 | 3.9037 / 4.1778 | 15.470 / 15.323 |
| candidate-default-scan | 3.3421 / 3.5164 | 3.3521 / 3.5285 | 13.275 / 13.158 |
| lean-scan | 3.1134 / 3.1769 | 3.1233 / 3.1888 | 12.366 / 12.260 |
| lean-ready | 3.1292 / 3.2326 | 3.1371 / 3.2420 | 12.429 / 12.314 |
| lean-delta | 2.7894 / 2.8292 | 2.7963 / 2.8369 | 11.079 / 10.977 |
| lean-ready-no-dest | 3.5688 / 3.6560 | 3.5786 / 3.6646 | 14.175 / 14.047 |
| lean-ready-front-order | 2.8977 / 2.9596 | 2.9059 / 2.9698 | 11.510 / 11.407 |
| lean-scan-retained-capture | 3.0016 / 3.0468 | 3.0098 / 3.0549 | 11.922 / 11.815 |
| lean-ready-retained-capture | 3.1117 / 3.1854 | 3.1205 / 3.1948 | 12.360 / 12.249 |
| lean-ready-no-dest-retained-capture | 3.5602 / 3.7866 | 3.5688 / 3.8001 | 14.141 / 14.009 |

### Browser fixed order, 1,280 rows

| Mode | Core | Total | vs JS core / total |
|---|---:|---:|---:|
| published-scan | 3.4250 / 3.7050 | 3.5350 / 3.8450 | 21.406 / 14.140 |
| published-ready | 4.0700 / 4.4600 | 4.1550 / 4.6350 | 25.438 / 17.312 |
| candidate-default-scan | 3.5100 / 3.6800 | 3.6300 / 3.8050 | 22.645 / 15.783 |
| lean-scan | 3.2000 / 3.4850 | 3.3100 / 3.6150 | 20.645 / 14.085 |
| lean-ready | 3.1900 / 3.6750 | 3.2950 / 3.8000 | 21.267 / 14.326 |
| lean-delta | 3.0600 / 3.2100 | 3.1600 / 3.3350 | 19.125 / 13.447 |
| lean-ready-no-dest | 3.6850 / 4.1200 | 3.7750 / 4.2750 | 24.567 / 16.778 |
| lean-ready-front-order | 3.0800 / 4.1450 | 3.1850 / 4.3450 | 18.667 / 12.740 |
| lean-scan-retained-capture | 2.8850 / 4.2100 | 2.9900 / 4.3700 | 18.031 / 13.289 |
| lean-ready-retained-capture | 3.4350 / 3.8850 | 3.5400 / 4.0250 | 21.469 / 14.449 |
| lean-ready-no-dest-retained-capture | 3.6200 / 3.8550 | 3.7100 / 4.0150 | 22.625 / 15.458 |

### Browser reverse order, 1,280 rows

| Mode | Core | Total | vs JS core / total |
|---|---:|---:|---:|
| published-scan | 3.4050 / 3.7350 | 3.5000 / 3.8600 | 23.483 / 16.279 |
| lean-scan | 2.9550 / 3.4950 | 3.0700 / 3.6250 | 18.469 / 12.792 |
| lean-ready | 3.2600 / 3.5450 | 3.3500 / 3.6600 | 19.758 / 13.400 |
| lean-delta | 3.0550 / 3.1450 | 3.1450 / 3.2500 | 19.710 / 12.580 |
| lean-ready-front-order | 3.0200 / 3.3400 | 3.1150 / 3.4850 | 18.875 / 12.714 |
| lean-scan-retained-capture | 2.9400 / 3.0500 | 3.0450 / 3.1550 | 18.968 / 12.429 |
| lean-ready-retained-capture | 3.1800 / 3.4850 | 3.2750 / 3.6100 | 19.875 / 13.367 |

## Dense comparisons

Core / total median ratios relative to the named baseline:

| Candidate / baseline | Node 128 | Node 1280 | Browser fixed | Browser reverse |
|---|---:|---:|---:|---:|
| candidate-default-scan / published-scan | 1.0056 / 0.9983 | 0.9840 / 0.9845 | 1.0248 / 1.0269 | n/a |
| lean-scan / candidate-default-scan | 0.9059 / 0.9203 | 0.9316 / 0.9317 | 0.9117 / 0.9118 | n/a |
| lean-ready / published-ready | 0.7787 / 0.7848 | 0.8034 / 0.8036 | 0.7838 / 0.7930 | n/a |
| lean-ready / lean-scan | 0.9214 / 0.9178 | 1.0051 / 1.0044 | 0.9969 / 0.9955 | 1.1032 / 1.0912 |
| lean-delta / lean-ready | 1.0382 / 1.0460 | 0.8914 / 0.8914 | 0.9592 / 0.9590 | 0.9371 / 0.9388 |
| lean-delta / lean-scan | 0.9566 / 0.9600 | 0.8959 / 0.8953 | 0.9562 / 0.9547 | 1.0338 / 1.0244 |
| lean-delta / published-scan | 0.8714 / 0.8820 | 0.8213 / 0.8212 | 0.8934 / 0.8939 | 0.8972 / 0.8986 |
| lean-ready-no-dest / lean-ready | 1.1280 / 1.1292 | 1.1405 / 1.1407 | 1.1552 / 1.1457 | n/a |
| lean-ready-front-order / lean-ready | 0.9764 / 0.9770 | 0.9260 / 0.9263 | 0.9655 / 0.9666 | 0.9264 / 0.9299 |
| lean-scan-retained-capture / lean-scan | 0.9508 / 0.9402 | 0.9641 / 0.9637 | 0.9016 / 0.9033 | 0.9949 / 0.9919 |
| lean-ready-retained-capture / lean-ready | 0.8818 / 0.8854 | 0.9944 / 0.9947 | 1.0768 / 1.0744 | 0.9755 / 0.9776 |
| lean-ready-no-dest-retained-capture / lean-ready-no-dest | 0.9216 / 0.9189 | 0.9976 / 0.9973 | 0.9824 / 0.9828 | n/a |

- Delta beats lean-ready by 10.9% in large Node core and 4.1% and 6.3% in fixed and reverse browser core. Delta is 3.8% slower at 128 rows in Node. Against lean-scan, delta wins large Node by 10.4% and fixed browser by 4.4%, but loses reverse browser by 3.4%. The ready-versus-scan difference reverses between the 128-row and 1,280-row Node cases.
- Front-order cuts large Node core by 7.4%, fixed browser by 3.4%, reverse by 7.4%. Fixed browser p95 total worsens from 3.800 to 4.345 ms, despite improvement in the median. At 128 rows the median core saving is 2.4%.
- Retained scan cuts large Node core by 3.6% and fixed browser by 9.8%, but only 0.5% in reverse. Fixed browser p95 total rises from 3.615 to 4.370 ms. Retained ready reduces large Node core by 0.6%, increases fixed browser core by 7.7%, then reduces reverse browser core by 2.5%. Its 11.8% small Node core saving is not reproduced at the larger size. Retained no-dest gains 7.8% at 128 rows but 0.2% at 1,280 in Node and 1.8% in fixed browser.
- Removing destinations costs 12.8% and 14.0% in small and large Node dense core, and 15.5% in fixed browser. The byte-identical no-HO opt-out is not a separate timed mode.

## Controls

The core median ratios below compare indexed modes, the two patches and destination removal with their respective lean baselines. The full JSON has total ratios, absolute medians, p95 and matched JS for each of these cases.

| Run / scenario | Ready / scan | Delta / ready | No-dest / ready | Front / ready | Ret. scan / scan | Ret. ready / ready | Ret. no-dest / no-dest |
|---|---:|---:|---:|---:|---:|---:|---:|
| Node 128 sparse | 0.176 | 0.955 | 1.170 | 1.020 | 1.000 | 1.006 | 0.942 |
| Node 128 switch | 0.105 | 0.860 | 1.105 | 0.998 | 1.004 | 1.023 | 0.989 |
| Node 128 churn | 0.225 | 0.895 | 1.077 | 1.006 | 1.013 | 0.994 | 1.023 |
| Node 128 diamond | 0.167 | 0.911 | 1.156 | 1.011 | 1.008 | 0.966 | 0.982 |
| Node 1280 sparse | 0.019 | 0.934 | 1.113 | 0.999 | 0.995 | 1.014 | 0.997 |
| Node 1280 switch | 0.010 | 0.870 | 1.131 | 1.015 | 0.997 | 1.008 | 0.990 |
| Node 1280 churn | 0.026 | 0.903 | 1.141 | 1.013 | 1.007 | 0.994 | 0.984 |
| Node 1280 diamond | 0.021 | 0.888 | 1.086 | 0.991 | 1.001 | 0.997 | 1.026 |
| Browser sparse | 0.025 | 1.000 | 1.105 | 1.158 | 1.003 | 0.947 | 1.000 |
| Browser switch | 0.013 | 0.938 | 1.125 | 1.063 | 1.009 | 1.062 | 0.944 |
| Browser churn | 0.034 | 0.929 | 1.143 | 1.071 | 0.998 | 0.929 | 0.938 |
| Browser diamond | 0.023 | 1.053 | 1.158 | 0.947 | 0.965 | 1.053 | 0.909 |

- Scan retained-capture does not solve the adverse sparse workload. Large Node lean-scan core is 3.794 ms sparse, 6.003 switch, 2.001 churn and 3.981 diamond. Lean-ready reduces these to 0.073, 0.063, 0.053 and 0.083 ms. Delta lowers them to 0.068, 0.055, 0.048 and 0.073 ms. Delta total remains 3.88 to 5.54 times JS in these large Node controls. At 128 rows delta total is 3.35 to 5.22 times JS.
- Delta improves all Node control core medians relative to lean-ready at both sizes, but fixed browser diamond core is 5.3% worse and sparse total p95 is 0.375 vs 0.255 ms. Fixed browser front-order sparse core is 15.8% worse (0.110 vs 0.095 ms); switch total p95 is 0.245 vs 0.175. Node front-order control medians differ at most 2.1% in core, with a churn p95 increase from 0.056 to 0.073 ms at 1,280 rows.
- Retained-ready fixed browser sparse total median falls from 0.175 to 0.145 ms, while p95 rises to 0.435 ms. Its diamond total rises from 0.125 to 0.135 ms. Retained scan sparse p95 core rises from 4.055 to 5.200 ms in fixed browser. Retained no-dest fixed browser switch total rises from 0.155 to 0.160 ms. Controls have small indexed times and the browser clock is quantized at around 0.005 ms, so few-tick differences and single-run tails should not be treated as precise effect estimates.
- Candidate default scan controls at 1,280 rows take 1.47 to 1.49 times published scan core in Node; lean scan returns approximately to published scan times. Browser default scan controls are close to published scan. The discrepancy is a measurement result, not a decomposition of individual compiler optimizations.

## Phase measurements

Separate frontend instrumentation, 1,280-row dense replay. Each cell is median / p95 in ms. JS is matched within the mode bundle.

| Mode / engine | Core | Bridge | DOM | Total |
|---|---:|---:|---:|---:|
| lean-scan | 3.150 / 3.540 | 0.150 / 0.420 | 0.095 / 0.330 | 3.365 / 3.930 |
| js@lean-scan | 0.165 / 0.245 | 0.090 / 0.125 | 0.070 / 0.100 | 0.260 / 0.355 |
| lean-delta | 2.965 / 3.215 | 0.105 / 0.145 | 0.070 / 0.095 | 3.065 / 3.350 |
| js@lean-delta | 0.170 / 0.215 | 0.090 / 0.125 | 0.055 / 0.105 | 0.265 / 0.305 |
| lean-ready | 3.420 / 3.880 | 0.135 / 0.180 | 0.090 / 0.120 | 3.575 / 4.045 |
| js@lean-ready | 0.160 / 0.235 | 0.085 / 0.120 | 0.065 / 0.095 | 0.255 / 0.310 |
| lean-ready-front-order | 3.225 / 3.465 | 0.110 / 0.140 | 0.070 / 0.095 | 3.335 / 3.595 |
| js@lean-ready-front-order | 0.170 / 0.235 | 0.085 / 0.115 | 0.065 / 0.090 | 0.240 / 0.325 |
| lean-ready-retained-capture | 3.245 / 3.485 | 0.120 / 0.150 | 0.075 / 0.105 | 3.390 / 3.625 |
| js@lean-ready-retained-capture | 0.170 / 0.290 | 0.085 / 0.130 | 0.065 / 0.085 | 0.250 / 0.415 |

The phase core medians dominate the dense Wasm interval. Delta, front-order and retained-ready have core ratios of 0.867, 0.943 and 0.949 against lean-ready. DOM medians are 0.070, 0.070 and 0.075 ms vs 0.090 ms for lean-ready, compared with core differences of 0.455, 0.195 and 0.175 ms. The dense gap is mainly in core rather than DOM or bridge. Phase sparse and switch remain fast with indexed modes, but phase sparse delta total p95 is 0.545 vs 0.305 ms for lean-ready. Phase probes change execution; do not subtract these values from production timings to derive costs.

## Work and verification evidence

- [Baseline verification](../baseline/README.md) and [combined verification](../baseline/verification-combined.json.gz): same seeded actions, effective counts, workbook outputs, formula counts and publication counts. All timed modes have matching artifact hashes and pass 970 operations and 20 lifetimes per production and counted engine. Browser production DOM reports check 344 batches; the phase variants have the same verified DOM digest. Dense has 1,664 and 16,640 formula calls at 128 and 1,280 rows, with 11 publications including no publication for the write/restore batch.
- [Scheduler counts](../scheduler/README.md): large dense scan visits 116,493 signals against 16,653 for ready and delta, with the same 16,640 D formula calls. Delta counts 296,517 queue moves; lean-ready counts 242,827 order steps and 74,672 ready-tree steps. The first-node shortcut removes all 242,827 dense order steps while preserving the other counted work, including sparse and switch order steps. [Front-order validation](../front-order/README.md) includes 17 ready configurations and sanitizers. No instruction-level time share follows from these counts.
- [Allocation counts](../allocations/README.md): large dense destination-enabled scan and ready both request 83,252 allocations and 2,530,944 bytes, including 33,306 PAP allocations. They have 316,368 actual reference-count mutations, 16,653 destination hits and no transient signal allocations. [Retained-capture validation](../retained-capture/README.md) removes 33,280 RC mutations (10.52%, to 283,088), with no allocation, formula or scheduler count changes. Sparse and switch counts are unchanged. The callback and spreadsheet ownership tests pass native sanitizers and Wasm checks. None of these count probes measure machine instructions or elapsed time.
- The retained experiments isolate order and callback changes separately. There is no timing for a combined patch or for the proposed temporary-PAP elimination. Do not add the separately measured gains or infer remaining instruction-level costs.

No new timings, builds or product modifications were made for this analysis.

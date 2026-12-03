# Direct publication timing

**Recommendation.** Keep direct publication as an isolated research result. Do not change the product runtime or scheduler defaults. The indexed direct path removes verified descriptor and survivor operations, and the ready4 Node dense improvement repeats. Ready4 also slows 15 of 16 zero-hit Node controls. Delta3 has a native zero-hit penalty. Browser core results do not establish a consistent gain relative to their paired JS controls. The candidate leaves most of the dense JS gap intact.

## Evidence and replay

[raw.tar.gz](raw.tar.gz) contains the exact 16 JSON reports, both browser mode lists and the timing-window log from `/tmp/rizzo-stable-dispatch-timing.hL27zW`. [raw.sha256](raw.sha256) pins the 19 original files. [archive.sha256](archive.sha256) pins the compressed archive. The distinct phase-dense report is outside this timing archive. No benchmark, browser run or build was performed during analysis.

Run this offline from this directory:

```sh
python3 analyze.py --output-dir "$(mktemp -d)/analysis"
```

[analyze.py](analyze.py) refuses an existing output directory. [ratios.csv](ratios.csv) contains 6,800 ratios with both absolute values in milliseconds. [analysis.log](analysis.log) records validation. A fresh analysis produced identical CSV bytes.

The analyzer checks all 578 members of the feasibility archive and all 729 members of the browser verification archive. The native driver and higher-order policy hashes match the repository inputs. Native fixtures, per-mode verification report hashes, build manifests and both binary hashes match the feasibility evidence. Node production and counted artifacts, loaders, exact JS engine identity and oracle reports match both archives. Browser Wasm, loader and HTML hashes match the registered bundles. The untimed DOM oracle has the same SHA-256 per engine and mode, with 344 batches per engine. The timing runner verifies the fetched Wasm hash and absence of any JS Wasm fetch before it emits its report.

The exact native and Node verification JSON files match the decompressed verification archives. The full workbook oracle digest is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Each Node artifact passed 970 events in 20 lifetimes. Native production and counted verification checks the expected effective actions and all cell values after each trace and reset batch, plus disposal. The analyzer decodes the archived binary fixtures and compares their trace and reset arrays with every Node and browser case. All sample lengths, recorded batch sums, median and nearest-rank p95 match.

| Target | Timed warm replays | Cases per mode and order |
|---|---:|---:|
| Native | 2,520 | 10 |
| Node | 2,940 | 10 |
| Browser | 5,040 | 10 |

Each result contains 21 warm samples after three unreported preconditions. The median is the 11th sample and p95 is the 20th sorted sample. There are no cold samples. Native checks full initial and final cells per replay and effective action counts, with cleanup checks. Node and browser check visible initial and final cells per replay, with full-cell correctness established separately in untimed verification. The raw timing reports omit the actual snapshots and discarded preconditions. They do not independently prove each per-sample assertion.

The forward and reverse blocks use the six modes in opposite base orders. Native rotates that list once per case. Node inserts JS at the beginning of each base list and rotates by case and replay. Browser runs one bundle per process, alternating JS and Wasm order by case and replay. The analyzer checks recorded native rotations, Node base orders, browser run order and serial start timestamps. Actual Node and browser per-replay engine orders are defined in the runners, not recorded individually. Both blocks keep the case order fixed: 128 rows, then 1,280 rows, each with dense, sparse, switch, churn and diamond.

The clock log covers 06:29:08 to 06:30:08 CET, including the later phase run. The core measurements end at 06:29:15 and the browser runs end at 06:29:53. Log load averages are 0.66/0.57/0.46 at the beginning and 1.23/0.77/0.54 at the end. This does not establish CPU isolation.

The ready and scan B runtime and generated C hashes match the prior cumulative B archive. Their production and counted Wasm and loader hashes also match. Their freshly rebuilt native production and counted binary hashes differ. The full old and new hashes are in analysis.log. Do not treat historical native timings as measurements of the same native binary. Delta B is the fresh scheduler-3 build with the B runtime. The valid comparisons here use the fresh B and direct artifacts within this window, not earlier B timings.

## Dense core

Each cell below gives B median, direct median, and direct/B median and p95 ratios. Times are milliseconds per complete replay. Ratios below one favor direct. The CSV preserves full floating-point values and absolute p95 values.

| Target | Order | Rows | Ready4 B / direct; ratios | Scan0 B / direct; ratios | Delta3 B / direct; ratios |
|---|---|---:|---:|---:|---:|
| native | forward | 128 | 0.0459 / 0.0432; 0.9416 / 0.8675 | 0.0609 / 0.0586; 0.9620 / 1.0542 | 0.0450 / 0.0426; 0.9464 / 0.9080 |
| native | forward | 1280 | 0.7415 / 0.7214; 0.9729 / 1.4324 | 0.6397 / 0.6726; 1.0514 / 1.0523 | 0.5632 / 0.5378; 0.9549 / 0.7208 |
| native | reverse | 128 | 0.0455 / 0.0470; 1.0334 / 1.1896 | 0.0608 / 0.0586; 0.9633 / 0.9113 | 0.0462 / 0.0406; 0.8787 / 1.2453 |
| native | reverse | 1280 | 0.7445 / 0.6783; 0.9111 / 0.9227 | 0.6443 / 0.6262; 0.9719 / 0.9771 | 0.5619 / 0.5343; 0.9510 / 0.9509 |
| node | forward | 128 | 0.0964 / 0.0905; 0.9391 / 0.9901 | 0.1156 / 0.1152; 0.9969 / 0.9282 | 0.1261 / 0.1069; 0.8476 / 0.7897 |
| node | forward | 1280 | 1.2401 / 1.1706; 0.9439 / 0.8952 | 1.1722 / 1.1445; 0.9764 / 0.9601 | 1.3238 / 1.2109; 0.9148 / 0.9161 |
| node | reverse | 128 | 0.1032 / 0.0968; 0.9374 / 0.9593 | 0.1175 / 0.1135; 0.9655 / 0.7937 | 0.1198 / 0.1217; 1.0155 / 0.8691 |
| node | reverse | 1280 | 1.2327 / 1.1739; 0.9523 / 0.9403 | 1.1699 / 1.1414; 0.9757 / 0.9951 | 1.2494 / 1.1992; 0.9598 / 0.9678 |
| browser | forward | 128 | 0.1100 / 0.1100; 1.0000 / 1.1154 | 0.1400 / 0.1250; 0.8929 / 0.8333 | 0.1300 / 0.1300; 1.0000 / 0.9375 |
| browser | forward | 1280 | 1.4100 / 1.3750; 0.9752 / 0.9124 | 1.4000 / 1.2350; 0.8821 / 0.9704 | 1.4550 / 1.2850; 0.8832 / 0.8847 |
| browser | reverse | 128 | 0.1300 / 0.1150; 0.8846 / 0.9063 | 0.1450 / 0.1350; 0.9310 / 0.9722 | 0.1300 / 0.1100; 0.8462 / 1.0000 |
| browser | reverse | 1280 | 1.6200 / 1.3750; 0.8488 / 0.8450 | 1.2200 / 1.2800; 1.0492 / 1.0393 | 1.3250 / 1.3250; 1.0000 / 1.1158 |

Node ready4 direct improves all four dense medians and p95 values. At 1,280 rows its median drops by 5.6% and 4.8%. Delta3 direct has the largest forward Node improvement, but its reverse 128-row median rises 1.6%. Scan0 direct is the fastest large dense Node mode in both orders. Native delta3 direct is fastest there, while scan0 direct has the lowest large dense browser core among the direct modes in both orders. On 1,280-row sparse replays, scan0 direct takes 2.524/2.531 ms native, 3.825/3.835 ms Node and 3.910/3.925 ms browser. Ready4 direct takes 0.037/0.037, 0.071/0.072 and 0.095/0.095 ms. Delta3 direct takes 0.033/0.032, 0.065/0.066 and 0.090/0.095 ms. Scan is not a general replacement for indexed scheduling.

## Dense relative to JS

Each cell is Wasm/JS median and p95 core ratio. Node has one JS reference per block; browser has a separate paired JS reference for each bundle. These are ratios of summary statistics, not medians of per-replay ratios.

| Target | Order | Rows | Ready B | Ready direct | Scan B | Scan direct | Delta B | Delta direct |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| node | forward | 128 | 3.2711 / 2.3732 | 3.0718 / 2.3498 | 3.9222 / 2.7792 | 3.9101 / 2.5798 | 4.2787 / 3.0487 | 3.6264 / 2.4075 |
| node | forward | 1280 | 4.9341 / 5.1776 | 4.6575 / 4.6351 | 4.6636 / 4.5936 | 4.5536 / 4.4102 | 5.2669 / 5.0857 | 4.8179 / 4.6593 |
| node | reverse | 128 | 2.9469 / 2.3401 | 2.7626 / 2.2449 | 3.3560 / 3.1784 | 3.2401 / 2.5228 | 3.4215 / 3.0669 | 3.4746 / 2.6653 |
| node | reverse | 1280 | 4.9228 / 5.3680 | 4.6882 / 5.0475 | 4.6719 / 4.6722 | 4.5584 / 4.6494 | 4.9896 / 4.9742 | 4.7891 / 4.8138 |
| browser | forward | 128 | 3.1429 / 1.7333 | 3.1429 / 2.0714 | 4.0000 / 3.2727 | 3.5714 / 2.7273 | 3.7143 / 2.9091 | 3.7143 / 2.3077 |
| browser | forward | 1280 | 9.4000 / 8.0732 | 9.4828 / 8.8824 | 9.6552 / 8.6857 | 8.2333 / 7.7632 | 9.0938 / 8.6757 | 9.1786 / 7.6757 |
| browser | reverse | 128 | 3.7143 / 2.4615 | 3.8333 / 1.6111 | 3.6250 / 2.5714 | 3.8571 / 1.7500 | 4.3333 / 2.0667 | 3.1429 / 2.0667 |
| browser | reverse | 1280 | 10.4516 / 9.3023 | 10.5769 / 9.9412 | 7.8710 / 7.5676 | 8.5333 / 8.5588 | 8.2813 / 8.1842 | 7.7941 / 7.7111 |

Large dense ready4 direct remains 4.658x and 4.688x matched JS in Node. Browser paired JS varies: ready B has JS medians 0.1500/0.1550 ms; ready direct has 0.1450/0.1300 ms. The large dense browser ready direct/B median ratio, normalized to each bundle's JS median, is 1.0088/1.0120. The corresponding scan ratio is 0.8527/1.0842 and delta ratio is 1.0093/0.9412. This normalization is a descriptive sensitivity check, not an estimate of a causal effect. Browser ready B itself varies from 1.410 to 1.620 ms while ready direct is 1.375 ms in both blocks. Scan B varies from 1.400 to 1.220 ms. Run order and JS timer quantization prevent a firm browser improvement claim.

## Zero-hit adverse controls

Each cell is the median of four individual direct/B ratios for each workload and statistic, two row counts and two orders. All four workloads have zero direct retention hits. The last column counts the 16 adverse median ratios above one. No replay samples are pooled.

| Target | Scheduler | Sparse median / p95 | Switch median / p95 | Churn median / p95 | Diamond median / p95 | All adverse median / p95 | Median > 1 |
|---|---|---:|---:|---:|---:|---:|---:|
| native | ready | 1.0171 / 1.0282 | 1.0085 / 0.9638 | 1.0249 / 1.1109 | 1.0247 / 1.0370 | 1.0171 / 1.0433 | 15/16 |
| native | scan | 0.9934 / 1.0126 | 1.0159 / 1.0643 | 1.0021 / 1.0314 | 0.9941 / 0.9816 | 0.9968 / 1.0223 | 6/16 |
| native | delta | 1.0449 / 1.1366 | 1.0892 / 1.1013 | 1.0225 / 1.0232 | 1.0417 / 1.0991 | 1.0465 / 1.0604 | 14/16 |
| node | ready | 1.0390 / 1.0230 | 1.0383 / 0.9636 | 1.0247 / 1.0018 | 1.0292 / 1.0787 | 1.0312 / 1.0057 | 15/16 |
| node | scan | 1.0015 / 1.0015 | 1.0002 / 1.0037 | 0.9969 / 1.0000 | 0.9958 / 0.9947 | 0.9985 / 1.0013 | 6/16 |
| node | delta | 0.9819 / 1.0298 | 0.9811 / 0.9740 | 0.9863 / 0.9653 | 0.9937 / 0.9535 | 0.9924 / 0.9702 | 4/16 |
| browser | ready | 0.9512 / 0.8756 | 0.9310 / 0.9283 | 1.1250 / 1.0607 | 0.9750 / 0.9783 | 0.9512 / 0.9565 | 3/16 |
| browser | scan | 0.9977 / 0.9744 | 1.0150 / 1.0387 | 0.9787 / 1.0063 | 1.0116 / 1.0096 | 1.0103 / 1.0055 | 9/16 |
| browser | delta | 1.0294 / 1.0385 | 0.9667 / 1.1176 | 0.9583 / 0.9428 | 1.0263 / 1.0027 | 1.0000 / 1.0000 | 7/16 |

Native ready has 15/16 adverse medians above one; delta has 14/16. The largest native reversal is delta at 128-row switch in reverse order, 1.3475. Node ready has 15/16 adverse medians above one, median ratio 1.0312 and maximum 1.0679 at forward 1,280-row diamond. All four Node ready switch, churn and diamond medians increase. Scan Node adverse changes cluster close to one, but large sparse scan is much slower than either indexed mode irrespective of direct publication. Delta Node adverse medians improve in 12/16 cases, but this does not reproduce in native. Browser ready churn reaches 1.4000 at forward 1,280 rows, an absolute change of a few clock ticks. The extra direct path never runs in these fixtures. Layout and compilation effects are plausible contributors, but the timings cannot isolate them.

## Node bridge and outer

The entries are medians of individual direct/B ratios, with four dense or 16 adverse cases per statistic. Bridge, total and outer are separately measured summaries. Do not subtract their medians to assign exact phase costs.

| Scheduler | Metric | Dense median / p95 | Adverse median / p95 |
|---|---|---:|---:|
| ready | bridge | 1.0129 / 0.9529 | 1.0120 / 1.0571 |
| ready | total | 0.9462 / 0.9600 | 1.0267 / 1.0020 |
| ready | outer | 0.9488 / 0.9476 | 1.0325 / 0.9880 |
| scan | bridge | 0.9997 / 0.8581 | 1.0010 / 1.0263 |
| scan | total | 0.9807 / 0.9448 | 0.9978 / 1.0018 |
| scan | outer | 0.9808 / 0.9238 | 0.9985 / 0.9976 |
| delta | bridge | 1.0494 / 0.9576 | 0.9912 / 1.0140 |
| delta | total | 0.9375 / 0.8817 | 0.9877 / 0.9593 |
| delta | outer | 0.9370 / 0.9535 | 0.9854 / 0.9507 |

Ready4's dense benefit appears in Node total and outer, but its adverse outer median ratio is 1.0325. There is no clear bridge improvement. Browser numbers here are core sums recorded inside the browser, not DOM render speedups. Browser core readings lie on a 0.005 ms grid. 76,294/86,688 JS batch readings and 33,809/86,688 Wasm batch readings are zero. A zero reading means duration below the timer’s observable resolution, not zero computation. Small trace ratios, p95 and ties are sensitive to this quantization. The CSV includes browser bridge/outer for completeness but those are not a decomposition of DOM time.

The count and graph evidence establish the removed operations, not the cycle cost. Direct publication is legal on the tested certified hit and the observed production and counted oracle cases. Malformed installed-edge and unavailable-index fallback states were not forced. The observed dense benefits do not justify the native and ready4 Node zero-hit regression or a default scheduler change. Retain the experiment, and prioritize work on the still-executed generic dispatch, ordering and notification operations rather than declaring the residual gap solved.

# Fresh integrated spreadsheet results

The dense profile reduces the 1,280-row dense replay core median by 62 to 63% in native C and 55 to 58% in Node and Chromium, relative to either ready build. It remains slower than matched JS. The ready profile has no consistent material median regression against the exact fresh lean reference. Some individual medians and p95s are adverse, especially on the shorter traces. This is evidence for retaining ready as the general profile and dense as an explicit opt-in, not proof of timing equivalence or a universal speedup.

## Evidence and reproduction

The [raw reports](raw/) are byte-identical copies of the 13 spreadsheet inputs under `/tmp/rizzo-publication-time.tVwhJC`. The separate Todo JSON reports are not part of this analysis. [SHA256SUMS](raw/SHA256SUMS) records the copies. The [timing log](raw/timing-window.log) records the forward and reverse runs in the same quiet window on December 3, 2026, 07:00:36 to 07:01:45 CET. Native, Node and the three browser bundles started in serial order in both runs. Native rotates the three modes per fixture. Node rotates JS and the three Wasm engines per case and sample. Each browser bundle alternates JS and Wasm. This is supported by the declared orders, timestamps, recorded native rotations and archived runner source; the reports do not contain an independent process-overlap trace.

Run the offline analyzer with Python 3. It opens no browser, starts no compiled program, and does not rebuild or measure anything.

```sh
D=experiments/research-publication/results/spreadsheet
python3 "$D/analyze.py" /tmp/rizzo-spreadsheet-fresh-report
```

Choose a directory that does not exist. For later runs, use
`--benchmark` to point to a separately prepared archive directory and
`--raw` to point to a separately collected raw directory. The raw
manifest must list the 13 spreadsheet inputs (the two mode files,
ten timing reports and window log); Todo and optional browser-suffix
metadata are separate. Use the default 21-sample run for this analyzer.
The archived original is never replaced. The analyzer checks the raw file hashes, both prepared archive/manifest pins and all 699 regular archive members, including the compiler and nested input/artifact manifests. It checks the exact native production/counted executable hashes, native verification report hashes and inputs, Node production and counted oracle bindings, browser DOM oracle and Wasm/loader/HTML hashes, and common frontend files across the three builds. The ten binary fixtures contain the exact Node and browser action batches and resets. All 60 native verification cases agree, the Node oracle records 970 operations over 20 lifetimes per engine and production/counted phase, and each browser oracle records 344 batches. These checks validate the retained reports, not a new execution of the oracle. The native driver and HO header hashes also match the existing repository sources.

The analyzer checks 21 retained warm samples in each of 860 metric distributions, sums the per-batch intervals, verifies the reported median and nearest-rank p95, and writes 2,040 ratios and 860 forward/reverse statistic comparisons. It keeps the two orders separate. The [retained derived results](derived/) reproduce byte for byte in a new output directory:

- [Validation](derived/validation.json)
- [Distributions in milliseconds](derived/distributions.csv)
- [All median and p95 ratios](derived/ratios.csv)
- [Forward/reverse order effects](derived/order-effects.csv)

The ratio numerator is the candidate time. Values below one are faster. The exact reference is the fresh `lean-ready` build at 7f8980f, not a historical timing. Ready and dense denote the two fresh builds at 07cd286. Both use the same frontend and workload as lean. Browser profile ratios compare separate serial bundle runs, while browser JS ratios use the JS engine measured in the same bundle. Node JS is shared within each run, and native has no JS control.

## Core medians by workload

Each cell is forward / reverse. Both orders have 21 samples per engine and case.


### Native

| Rows | Scenario | Ready / lean | Dense / lean | Dense / ready |
| ---: | --- | ---: | ---: | ---: |
| 128 | dense | 0.995 / 0.985 | 0.310 / 0.302 | 0.312 / 0.307 |
| 128 | sparse | 0.987 / 0.993 | 0.894 / 0.916 | 0.907 / 0.922 |
| 128 | switch | 1.012 / 0.976 | 0.918 / 0.910 | 0.907 / 0.932 |
| 128 | churn | 0.952 / 1.013 | 0.859 / 1.150 | 0.902 / 1.136 |
| 128 | diamond | 1.096 / 0.971 | 0.919 / 0.883 | 0.838 / 0.910 |
| 1280 | dense | 1.009 / 0.999 | 0.379 / 0.372 | 0.375 / 0.372 |
| 1280 | sparse | 0.988 / 0.998 | 0.899 / 0.916 | 0.909 / 0.918 |
| 1280 | switch | 1.005 / 0.989 | 1.021 / 0.962 | 1.016 / 0.973 |
| 1280 | churn | 1.006 / 1.009 | 0.929 / 0.941 | 0.923 / 0.932 |
| 1280 | diamond | 1.029 / 1.007 | 0.901 / 0.972 | 0.875 / 0.965 |

### Node

| Rows | Scenario | Ready / lean | Dense / lean | Dense / ready | Dense / JS |
| ---: | --- | ---: | ---: | ---: | ---: |
| 128 | dense | 1.013 / 1.143 | 0.408 / 0.419 | 0.402 / 0.367 | 3.548 / 4.224 |
| 128 | sparse | 1.025 / 0.961 | 1.033 / 0.951 | 1.007 / 0.990 | 6.676 / 6.616 |
| 128 | switch | 1.000 / 1.001 | 1.036 / 0.996 | 1.036 / 0.995 | 4.701 / 5.057 |
| 128 | churn | 1.010 / 0.746 | 1.031 / 0.969 | 1.021 / 1.298 | 4.597 / 3.687 |
| 128 | diamond | 1.008 / 0.982 | 1.047 / 0.953 | 1.039 / 0.970 | 6.998 / 6.301 |
| 1280 | dense | 1.013 / 0.986 | 0.448 / 0.434 | 0.442 / 0.440 | 5.344 / 5.360 |
| 1280 | sparse | 1.010 / 0.987 | 1.038 / 0.969 | 1.028 / 0.981 | 7.282 / 7.082 |
| 1280 | switch | 1.007 / 1.003 | 1.028 / 1.003 | 1.020 / 1.000 | 9.137 / 9.071 |
| 1280 | churn | 0.994 / 0.976 | 1.001 / 0.955 | 1.007 / 0.979 | 8.146 / 8.004 |
| 1280 | diamond | 1.023 / 0.986 | 1.078 / 0.961 | 1.054 / 0.975 | 10.008 / 9.828 |

### Chromium

| Rows | Scenario | Ready / lean | Dense / lean | Dense / ready | Dense / JS |
| ---: | --- | ---: | ---: | ---: | ---: |
| 128 | dense | 0.934 / 1.034 | 0.393 / 0.431 | 0.421 / 0.417 | 3.429 / 4.167 |
| 128 | sparse | 0.850 / 1.158 | 0.950 / 1.105 | 1.118 / 0.955 | 4.750 / 5.250 |
| 128 | switch | 0.941 / 0.941 | 0.882 / 0.882 | 0.938 / 0.938 | 5.000 / 5.000 |
| 128 | churn | 1.000 / 0.733 | 1.000 / 0.867 | 1.000 / 1.182 | 4.333 / 6.500 |
| 128 | diamond | 1.053 / 0.947 | 1.000 / 1.053 | 0.950 / 1.111 | 6.333 / 6.667 |
| 1280 | dense | 0.974 / 0.997 | 0.433 / 0.422 | 0.444 / 0.424 | 8.969 / 9.655 |
| 1280 | sparse | 1.111 / 0.895 | 1.000 / 0.947 | 0.900 / 1.059 | 6.000 / 6.000 |
| 1280 | switch | 1.125 / 0.941 | 1.000 / 0.882 | 0.889 / 0.938 | 8.000 / 7.500 |
| 1280 | churn | 0.786 / 0.923 | 0.929 / 1.077 | 1.182 / 1.167 | 6.500 / 14.000 |
| 1280 | diamond | 0.773 / 0.900 | 0.909 / 0.950 | 1.176 / 1.056 | 10.000 / 9.500 |

## Large dense absolute times and boundaries

All times below are milliseconds per full 12-batch replay. The first number is the median and the second is p95. Browser JS refers to the dense bundle's paired JS page.

| Runtime / order | Lean core | Ready core | Dense core | JS core |
| --- | ---: | ---: | ---: | ---: |
| Native forward | 1.988 / 2.033 | 2.005 / 2.116 | 0.753 / 1.156 | n/a |
| Native reverse | 2.004 / 2.051 | 2.001 / 2.045 | 0.745 / 0.779 | n/a |
| Node forward | 3.058 / 3.324 | 3.099 / 3.333 | 1.371 / 1.627 | 0.257 / 0.273 |
| Node reverse | 3.180 / 3.418 | 3.135 / 3.224 | 1.379 / 1.483 | 0.257 / 0.264 |
| Chromium forward | 3.315 / 3.625 | 3.230 / 3.435 | 1.435 / 1.610 | 0.160 / 0.185 |
| Chromium reverse | 3.315 / 3.570 | 3.305 / 3.765 | 1.400 / 1.830 | 0.145 / 0.170 |

The large dense improvement appears at every core and total boundary in both orders:

| Runtime | Dense / lean core median | Dense / ready core median | Dense / ready core p95 | Dense / JS total median |
| --- | ---: | ---: | ---: | ---: |
| Native | 0.379 / 0.372 | 0.375 / 0.372 | 0.546 / 0.381 | n/a |
| Node | 0.448 / 0.434 | 0.442 / 0.440 | 0.488 / 0.460 | 5.313 / 5.332 |
| Chromium | 0.433 / 0.422 | 0.444 / 0.424 | 0.469 / 0.486 | 6.245 / 6.773 |

Node dense bridge medians are 0.0078 / 0.0075 ms. Chromium's are 0.090 / 0.090 ms, compared with ready 0.085 / 0.090 ms. The gain is in core rather than bridge. Dense total medians are 1.378 / 1.387 ms in Node and 1.530 / 1.490 ms in Chromium. Dense outer medians are 1.383 / 1.390 ms in Node and 1.530 / 1.490 ms in Chromium. The dense/ready total median ratios are 0.444 / 0.441 in Node and 0.461 / 0.438 in Chromium. Dense/ready outer ratios are 0.444 / 0.442 and 0.460 / 0.438.

Native measures the host apply call and excludes packing and correctness checks. Node core excludes packing and bridge covers the rest of synchronous store measurement, including projection and no-op subscription. Browser bridge includes synchronous rendering and control updates. Outer includes the replay loop and recording overhead, not reset, checks, startup, asynchronous layout or paint. Independent medians need not add. These are replay measurements, not end-to-end input latency.

## Default profile and adverse ratios

Ready/lean core median ratios across all ten cases and both orders range from 0.952 to 1.096 in native, 0.746 to 1.143 in Node, and 0.733 to 1.158 in Chromium. At 1,280-row dense, they are 1.009 / 0.999, 1.013 / 0.986 and 0.974 / 0.997. The exact fresh reference and ready produce the same verified results, but different binaries. The performance evidence is approximate default invariance on this matrix, not byte equality or statistical equivalence.

Observed adverse ready medians:

- Native 128-row diamond forward, 1.096, reverses to 0.971. The absolute difference is 0.00364 ms. The only repeat adverse native core medians are 1,280-row churn (1.006 / 1.009) and diamond (1.029 / 1.007).
- Node 128-row dense reverse core, 1.143, and total, 1.138. Forward dense core is 1.013. Forward 128-row dense total p95 is 1.995 (0.699 vs 0.350 ms), and outer p95 is 2.003. The only repeat adverse non-dense Node core median is 1,280-row switch (1.007 / 1.003).
- Browser 128-row sparse reverse core, 1.158, versus 0.850 forward. Browser 1,280-row churn forward bridge is 1.375 (0.055 vs 0.040 ms), despite a faster core. There is no non-dense browser case with an adverse ready/lean core median in both orders above floating-point rounding. Browser 1,280-row sparse forward bridge p95 is 1.471 (0.125 vs 0.085 ms).

Dense is not a general replacement for ready. Across the 16 non-dense core medians per runtime, dense is slower than integrated-ready in 2 native, 9 Node and 8 Chromium comparisons, excluding rounding noise. Relative to lean, those counts are 2, 9 and 4. Native 128-row churn reverse is 1.136 against ready (0.0271 vs 0.0238 ms), while Node 128-row churn reverse is 1.298 (0.0725 vs 0.0558 ms). Browser 1,280-row churn is adverse in both orders versus ready, 1.182 / 1.167, as is 1,280-row diamond, 1.176 / 1.056. Dense/ready non-dense core p95 reaches 1.367 in native 1,280-row switch forward, 1.098 in Node 1,280-row churn forward, and 1.455 in Chromium 1,280-row diamond forward. The last case also has a 1.520 total p95, 0.190 vs 0.125 ms. Node 128-row sparse forward bridge p95 is 1.426 against lean and 1.356 against ready. Report these tails rather than claiming universally non-regressing controls.

## Order effects and matched JS

The large dense core gain survives reversing the serial mode list. The dense core medians themselves change from 0.753 to 0.745 ms native, 1.371 to 1.379 ms Node, and 1.435 to 1.400 ms Chromium. Native dense p95 falls from 1.156 to 0.779 ms, Node from 1.627 to 1.483 ms, and browser rises from 1.610 to 1.830 ms. The p95 is the 20th sorted sample of 21; it is sensitive to individual high replays.

Short workloads show greater order variation. Node 128-row churn reverse/forward core medians are 1.810 JS, 1.545 lean, 1.141 ready and 1.452 dense. Node 128-row dense reverse/forward core is 1.147 lean, 1.293 ready and 1.180 dense while JS is 0.991. Native 128-row churn dense reverse/forward is 1.267. These shifts do not isolate a causal order effect. Two serial passes cannot distinguish order, JIT state, clock frequency or system noise. Chromium's timer records increments of about 0.005 ms; short JS core medians can change appreciably in ratio when a replay crosses a single increment. For example, the 1,280-row churn dense-bundle JS median is 0.010 / 0.005 ms and dense/JS core is 6.5 / 14.0.

For large dense, matched Node dense/JS core ratios are 5.344 / 5.360, and Chromium dense/JS core ratios are 8.969 / 9.655. Browser ratios use the actual paired JS page, which had 0.160 / 0.145 ms core medians in the dense bundles. Do not substitute the lean or ready bundle's JS measurement. Dense remains slower than JS at every core median in the measured matrix. The CSV accounts for each ready/JS and dense/JS bridge, total, outer and p95 comparison as well.

The data support a material dense workload gain, no repeat material ready regression on the large workload, and caution on shorter cases and p95. No new measurements, builds or product changes were made for this analysis.

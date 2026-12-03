# Batched frontier timing results

Do not adopt interval activation as a general ready default. The interval reduces large dense tree-maintenance visits by 42.2% relative to the first-source shortcut, but the isolated elapsed gain is only 2.0 to 2.7% in native core and 2.9 to 3.5% in Node core. Chromium reverses direction across the two orders, including after normalization by the matched JS engine. Sparse controls have small repeat adverse native and Node medians and several adverse p95s. The strong shortcut explains most of the dense-profile improvement. The combined change merits no promotion on this evidence.

## Evidence and reproduction

The [raw directory](raw/) contains byte-identical copies of all 19 files from `/tmp/rizzo-frontier-timing.tEhdTN`. The [raw hashes](raw/SHA256SUMS) bind each report, order, browser suffix and log. All ten browser reports also match their corresponding scratch originals byte for byte.

The [prepared archive](prepared.tar.gz) retains exact production and counted native binaries, Wasm modules and Emscripten loaders, bundled browser assets, native and Wasm build manifests, generated C, runtime headers, frontend sources, the original compiler binaries, binary fixtures and all oracle reports used for timing. The [member manifest](prepared-members.sha256) binds 449 regular files; the [archive hash](prepared.tar.gz.sha256) and [manifest hash](prepared-members.sha256.sha256) bind the archive and manifest. It includes all 195 entries of the original prepared manifest and each of its nested artifact and compiler manifests. The compiler executable and ordinary production Wasm and loader agree with the accepted publication.

Run the analyzer offline with Python 3, without executing any retained executable, starting a browser, building or timing:

```sh
d=experiments/batched-frontier-research/results
python3 "$d/analyze.py" /tmp/rizzo-frontier-report
diff -r "$d/derived" /tmp/rizzo-frontier-report
```

The output directory must not exist. The analyzer validates archive/member and raw hashes, source and build bindings, command defines, instrumentation exclusions, native oracle bindings and counts, Node oracle digests and counted per-batch semantic deltas, browser oracle digests and module/loader/HTML hashes. It decodes all ten binary fixtures and checks that the resets return to the initial cells, the Node/browser traces and resets match those fixtures, and the native oracle records the matching trace and reset batch counts. It checks replay sums and recomputes all reported medians and p95s. The 100 native oracle cases, 970 operations across 20 lifetimes per Node engine and phase, and 344 DOM batches per browser engine and bundle agree. This validates the retained evidence, not a new execution of the oracles.

- [Validation](derived/validation.json)
- [1,380 distributions](derived/distributions.csv), in milliseconds, with minimum, nearest-rank quartiles, median, p95 and maximum
- [3,040 direct ratios](derived/ratios.csv)
- [1,380 order effects](derived/order-effects.csv)
- [640 browser JS-normalized ratios](derived/browser-normalized.csv)
- [400 browser paired-sample distributions](derived/browser-paired-samples.csv)

The archive is sufficient for byte-level inspection and recovery of the measured spreadsheet executables and browser bundles. It is not a self-contained build environment. It does not vendor the OS, C compiler, Emscripten SDK, Node dependencies, Chromium, or full compiler and web source trees. Absolute scratch paths in the original manifests are provenance, not portable commands. The [preparation procedure](../measurement/README.md) and associated scripts describe the original build and runner; restoring exact tooling and paths is necessary to reproduce execution. Timing repeatability is not guaranteed by artifact identity.

The [window log](raw/window.log) records a quiet window on December 3, 2026, 07:51:19 to 07:51:48 CET. Both orders used the same five builds and ten fixtures. Native rotated the mode list per fixture; Node rotated JS and Wasm by case and sample; Chromium ran the bundles serially in the declared order and alternated JS/Wasm within each bundle. Recorded start timestamps agree with both orders. The reports do not contain an independent process-overlap trace. Each case has three warm-up replays and 21 retained warm samples; no cold samples enter the analysis. Resets and verification checks are outside timed replay intervals.

## Dense workload ratios

The numerator is the candidate time. Below one is faster. Every cell is forward / reverse, not a pooled statistic. `D` denotes the accepted dense profile, `R` the general ready profile. Shortcut enables only first-source order; interval enables shortcut plus interval activation in both profiles. Dense interval / dense shortcut isolates activation, since both use the same source and flags except activation. Ready interval / ready ordinary measures the combined change, not activation alone. Native reports core only. Node and browser total include the synchronous application/store bridge; neither includes reset, startup or asynchronous paint.

### 1280 rows

| Runtime | Comparison | Core median | Core p95 | Total median | Total p95 |
| --- | --- | ---: | ---: | ---: | ---: |
| native | D interval / shortcut | 0.973 / 0.980 | 0.999 / 1.081 | n/a | n/a |
| native | D shortcut / ordinary | 0.901 / 0.897 | 0.922 / 0.887 | n/a | n/a |
| native | D interval / ordinary | 0.877 / 0.879 | 0.921 / 0.959 | n/a | n/a |
| native | R interval / ordinary | 0.958 / 0.971 | 0.831 / 0.965 | n/a | n/a |
| node | D interval / shortcut | 0.971 / 0.965 | 0.978 / 0.963 | 0.976 / 0.965 | 0.974 / 0.960 |
| node | D shortcut / ordinary | 0.845 / 0.853 | 0.824 / 0.840 | 0.843 / 0.856 | 0.826 / 0.842 |
| node | D interval / ordinary | 0.821 / 0.823 | 0.806 / 0.809 | 0.823 / 0.826 | 0.804 / 0.808 |
| node | R interval / ordinary | 0.908 / 0.929 | 0.889 / 0.919 | 0.907 / 0.929 | 0.888 / 0.920 |
| browser | D interval / shortcut | 0.900 / 1.038 | 0.917 / 0.978 | 0.914 / 1.039 | 0.917 / 0.986 |
| browser | D shortcut / ordinary | 0.938 / 0.789 | 0.920 / 0.715 | 0.951 / 0.799 | 0.916 / 0.711 |
| browser | D interval / ordinary | 0.844 / 0.819 | 0.844 / 0.699 | 0.869 / 0.831 | 0.839 / 0.701 |
| browser | R interval / ordinary | 0.927 / 0.831 | 0.919 / 0.776 | 0.930 / 0.843 | 0.928 / 0.781 |

### 128 rows

| Runtime | Comparison | Core median | Core p95 | Total median | Total p95 |
| --- | --- | ---: | ---: | ---: | ---: |
| native | D interval / shortcut | 0.991 / 0.996 | 0.976 / 1.005 | n/a | n/a |
| native | D shortcut / ordinary | 0.641 / 0.891 | 0.705 / 0.903 | n/a | n/a |
| native | D interval / ordinary | 0.636 / 0.888 | 0.689 / 0.907 | n/a | n/a |
| native | R interval / ordinary | 0.924 / 0.957 | 0.719 / 0.789 | n/a | n/a |
| node | D interval / shortcut | 0.976 / 1.020 | 0.961 / 0.903 | 1.060 / 1.004 | 0.965 / 0.922 |
| node | D shortcut / ordinary | 0.924 / 0.931 | 0.963 / 1.111 | 0.911 / 0.933 | 0.980 / 1.101 |
| node | D interval / ordinary | 0.901 / 0.950 | 0.925 / 1.003 | 0.965 / 0.937 | 0.945 / 1.015 |
| node | R interval / ordinary | 0.907 / 0.962 | 0.935 / 0.763 | 0.915 / 0.967 | 0.891 / 0.763 |
| browser | D interval / shortcut | 1.000 / 0.957 | 1.077 / 0.788 | 1.083 / 0.923 | 1.045 / 0.863 |
| browser | D shortcut / ordinary | 0.885 / 0.885 | 0.788 / 0.971 | 0.837 / 0.907 | 0.815 / 0.879 |
| browser | D interval / ordinary | 0.885 / 0.846 | 0.848 / 0.765 | 0.907 / 0.837 | 0.852 / 0.759 |
| browser | R interval / ordinary | 1.071 / 1.036 | 0.972 / 0.859 | 1.000 / 1.014 | 0.893 / 0.878 |

For 1,280 rows, shortcut alone improves median core by 10% native, 15% Node and 6 to 21% browser. Combining both changes improves core by 12% native, 18% Node and 16 to 18% browser against ordinary dense. The isolated interval gain is much smaller. Native interval core medians are 0.659 / 0.662 ms against shortcut 0.677 / 0.675. Node medians are 1.103 / 1.076 ms against 1.136 / 1.115. Browser medians are 1.220 / 1.225 ms against 1.355 / 1.180. Browser interval is nearly constant; the shortcut measurement varies by 0.175 ms between orders. The interval does not establish a consistent browser median improvement, despite favorable interval/shortcut p95s in those runs. The 128-row isolation results are smaller and mixed.

The combined general-ready candidate reduces 1,280-row dense medians, but this comparison cannot assign the gain to interval activation separately. The small browser dense core regresses in both orders.

## Matched JS and browser normalization

The following are 1,280-row dense ratios. Node uses JS from the same timing run. Browser uses the JS measured in each individual bundle, never another bundle's JS.

| Runtime | Mode / matched JS | Core median | Core p95 | Total median | Total p95 |
| --- | --- | ---: | ---: | ---: | ---: |
| node | dense-ordinary | 5.393 / 5.141 | 5.586 / 5.245 | 5.390 / 5.113 | 5.577 / 5.222 |
| node | dense-shortcut | 4.559 / 4.384 | 4.603 / 4.407 | 4.543 / 4.375 | 4.604 / 4.396 |
| node | dense-interval | 4.429 / 4.232 | 4.501 / 4.242 | 4.436 / 4.224 | 4.485 / 4.222 |
| node | ready-ordinary | 12.208 / 12.123 | 12.570 / 12.092 | 12.131 / 12.024 | 12.477 / 11.993 |
| node | ready-interval | 11.089 / 11.257 | 11.178 / 11.113 | 10.998 / 11.175 | 11.075 / 11.028 |
| browser | dense-ordinary | 9.966 / 9.967 | 9.686 / 10.243 | 7.093 / 7.250 | 6.796 / 7.642 |
| browser | dense-shortcut | 8.742 / 7.152 | 7.800 / 7.324 | 6.042 / 5.204 | 5.793 / 5.538 |
| browser | dense-interval | 8.414 / 8.448 | 6.976 / 7.162 | 5.638 / 6.463 | 4.968 / 5.569 |
| browser | ready-ordinary | 20.500 / 24.517 | 19.103 / 22.444 | 14.340 / 17.756 | 14.472 / 15.315 |
| browser | ready-interval | 20.966 / 21.107 | 18.026 / 17.914 | 13.933 / 14.976 | 13.185 / 12.423 |

Browser normalization divides each Wasm statistic by its own bundle's JS statistic before taking the candidate/reference ratio. It is a sensitivity check, not a correction for all runtime variation.

| Comparison | Normalized core median | Normalized core p95 | Normalized total median | Normalized total p95 |
| --- | ---: | ---: | ---: | ---: |
| dense-interval / dense-shortcut | 0.962 / 1.181 | 0.894 / 0.978 | 0.933 / 1.242 | 0.858 / 1.005 |
| dense-shortcut / dense-ordinary | 0.877 / 0.718 | 0.805 / 0.715 | 0.852 / 0.718 | 0.852 / 0.725 |
| dense-interval / dense-ordinary | 0.844 / 0.848 | 0.720 / 0.699 | 0.795 / 0.892 | 0.731 / 0.729 |
| ready-interval / ready-ordinary | 1.023 / 0.861 | 0.944 / 0.798 | 0.972 / 0.843 | 0.911 / 0.811 |

The isolated browser median effect is inconsistent even after normalization. Medians of the actual index-matched JS/Wasm replay ratios give the same direction change: interval core Wasm/JS is 8.519 / 7.967 against shortcut 8.931 / 7.455. The p95 of paired ratios is not the ratio of p95s. Both are retained separately. The dense interval remains 4.2 to 4.4 times slower than JS in Node core and 8.4 times slower in Chromium core.

## Adverse controls

The table gives the isolated dense interval / shortcut core results for all non-dense cases. Short measurements are particularly noisy; repeated adverse results matter more than a single ratio.

| Rows | Scenario | Native median; p95 | Node median; p95 | Browser median; p95 |
| ---: | --- | ---: | ---: | ---: |
| 128 | sparse | 1.053 / 1.013; 0.945 / 1.091 | 1.005 / 1.000; 1.004 / 0.965 | 1.000 / 1.105; 0.727 / 1.037 |
| 128 | switch | 1.318 / 0.946; 1.419 / 0.773 | 1.007 / 0.988; 0.966 / 1.128 | 0.875 / 1.000; 1.000 / 1.158 |
| 128 | churn | 0.988 / 1.019; 0.996 / 1.508 | 0.993 / 0.991; 1.039 / 1.004 | 1.077 / 1.000; 1.059 / 1.125 |
| 128 | diamond | 1.045 / 1.018; 1.049 / 0.787 | 1.037 / 1.005; 0.775 / 0.996 | 1.000 / 0.895; 0.808 / 1.091 |
| 1280 | sparse | 1.024 / 1.007; 1.142 / 1.139 | 1.033 / 1.011; 1.169 / 0.965 | 0.950 / 1.000; 1.250 / 1.043 |
| 1280 | switch | 0.994 / 1.091; 1.105 / 1.230 | 1.011 / 1.018; 0.997 / 1.025 | 0.938 / 0.941; 0.690 / 1.105 |
| 1280 | churn | 1.024 / 0.969; 1.255 / 0.784 | 1.007 / 0.997; 1.103 / 1.056 | 0.929 / 0.733; 1.059 / 0.889 |
| 1280 | diamond | 1.001 / 0.967; 0.872 / 0.990 | 1.018 / 0.996; 1.043 / 0.939 | 0.900 / 1.000; 0.920 / 0.885 |

Ranges across the 16 non-dense comparisons per runtime and boundary (both sizes and orders):

| Comparison | Runtime | Core median range | Core p95 range | Total median range | Total p95 range |
| --- | --- | ---: | ---: | ---: | ---: |
| dense-interval / dense-shortcut | native | 0.946 to 1.318 | 0.773 to 1.508 | n/a | n/a |
| dense-interval / dense-shortcut | node | 0.988 to 1.037 | 0.775 to 1.169 | 0.945 to 1.027 | 0.918 to 1.134 |
| dense-interval / dense-shortcut | browser | 0.733 to 1.105 | 0.690 to 1.250 | 0.875 to 1.065 | 0.745 to 1.371 |
| dense-shortcut / dense-ordinary | native | 0.788 to 1.033 | 0.668 to 1.294 | n/a | n/a |
| dense-shortcut / dense-ordinary | node | 0.977 to 1.021 | 0.836 to 1.422 | 0.911 to 1.022 | 0.868 to 1.205 |
| dense-shortcut / dense-ordinary | browser | 0.857 to 1.231 | 0.793 to 1.318 | 0.867 to 1.250 | 0.722 to 1.469 |
| dense-interval / dense-ordinary | native | 0.779 to 1.353 | 0.665 to 1.388 | n/a | n/a |
| dense-interval / dense-ordinary | node | 0.982 to 1.034 | 0.874 to 1.428 | 0.861 to 1.035 | 0.851 to 1.285 |
| dense-interval / dense-ordinary | browser | 0.846 to 1.231 | 0.750 to 1.364 | 0.900 to 1.167 | 0.736 to 1.227 |
| ready-interval / ready-ordinary | native | 0.961 to 1.292 | 0.682 to 1.468 | n/a | n/a |
| ready-interval / ready-ordinary | node | 0.977 to 1.018 | 0.849 to 1.203 | 0.968 to 1.016 | 0.893 to 1.149 |
| ready-interval / ready-ordinary | browser | 0.846 to 1.231 | 0.800 to 2.200 | 0.920 to 1.256 | 0.783 to 2.121 |

- Large sparse isolated core medians are 1.024 / 1.007 native, 1.033 / 1.011 Node and 0.950 / 1.000 Chromium. Native sparse p95 is 1.142 / 1.139; Node forward sparse p95 is 1.169, total p95 1.134; Chromium forward sparse core p95 is 1.250. Sparse does not satisfy a strong no-regression claim. The counted gate never activates on this sparse trace, but the checks still run.
- Switch produces a repeat general-ready native regression at 1,280 rows (median 1.292 / 1.282, p95 1.333 / 1.169). Absolute medians are 0.0427 / 0.0423 ms versus 0.0331 / 0.0330 ms. This is a combined candidate result, not attributable to activation alone. Isolated dense switch at 128 rows changes direction between orders, and 1,280-row Node switch is 1.011 / 1.018.
- Churn gives mixed isolated native and Node medians, with a native 128-row reverse p95 of 1.508. Against ordinary dense, browser 128-row churn medians are 1.167 / 1.167. General-ready Node churn also has small repeat adverse core medians at both sizes.
- Diamond isolated 128-row medians are adverse in both native and Node orders. General-ready browser 128-row forward diamond core p95 is 2.200 and total p95 2.121, not repeated to that extent in reverse.

## Uncertainty and interpretation

Each order has 21 retained replays per case and engine, so nearest-rank p95 is the second-largest observation. No formal confidence interval is reported: warm replays share a process, heap and JIT state, and the two serial orders are not independent randomized trials. The distributions include quartiles and extremes so overlap can be inspected. At 1,280-row dense, interval and shortcut native interquartile ranges overlap in both orders (forward interval 0.650 to 0.695 ms, shortcut 0.664 to 0.692 ms; reverse 0.649 to 0.679 ms, shortcut 0.665 to 0.682 ms). Node shows a small, better-separated median difference, but the absolute gain is only 0.032 / 0.039 ms per replay. Browser rounding is about 0.005 ms, especially material for the sparse and other short cases. JS normalization does not remove program-specific JIT or heap effects, and can amplify timer noise.

Historical scan and delta were not rebuilt or timed here. The [earlier follow-up](../../spreadsheet-dense-followup/README.md) recorded large dense Node core medians of 3.1134 ms lean scan, 3.1292 ms lean ready, 2.7894 ms lean delta and 2.8977 ms front-order ready. The current general-ready interval is 2.762 / 2.863 ms in Node. These are different windows and profiles, not a contemporaneous ranking or evidence that interval beats scan or delta. The older scan dormant-signal work and delta relabel counts are algorithmic controls, not elapsed measurements of this candidate.

The count result was substantial, but elapsed results against the first-source shortcut do not justify the added interval logic. Keep the isolated experimental implementation and evidence. Retain the approved ordinary ready default and dense opt-in. No product changes, builds, timing, commits or remote operations were performed during this analysis.

# Compiled reactive timing results

Scan has lower cumulative step latency on most of these allocation-heavy and small active graphs. Ready wins native churn by a large margin, but the Node churn results are mixed. At quarter density, managed list forwarding can bring the native ready profile close to parity with auto scan. With HO held equal, scan still has lower median latency for the managed list cases. These workloads do not support a uniform ready default.

## Evidence and method

The final retry contains 50 comparisons (25 native, 25 Node Wasm), with 12 adjacent pairs each, for 1,200 production executions on CPU 4. A is the scan profile and B is the ready profile. Six pairs run scan first and six ready first, alternating within the comparison block. Each sample is the sum of the host's monotonic-clock intervals around its calls to `rz_step`; it excludes process startup, most model construction and disposal, output checks and printing. The churn oracle includes a short fixed suite as well as the 2,048-step seeded workload. It is not a single induced rewire test.

The first reactive timing attempt aborted at the first Node case because Emscripten's C `getenv("RZ_TIMING")` did not see the Node process environment. The run was discarded, including its native samples. The timer-only correction uses Node `-e` to load the exact original JS file, requires one occurrence of `var ENV={};`, replaces it in memory with `var ENV={RZ_TIMING:"1"};` and compiles the resulting CommonJS module with the original filename and module paths. This retains relative Wasm loading and the original main arguments. The original loader file and Wasm bytes did not change. The command log includes the correction on every timed Node invocation. The smoke result is excluded. The relevant window excerpt is in [window-reactive.log](window-reactive.log).

The original preparation runner was reconstructed by reversing that timer-only change and matches the manifest's `source_runner` SHA-256 exactly. The archived [preparation runner](preparation-run.py), [timing runner](timing-run.py) and [patch](timing-only.patch) record the two versions. They are source snapshots, not entry points to run from this folder. The working runner is one directory up. The prep manifest and verification JSON retain their original hashes and match both hashes embedded in the timing report. The prep source archive had a .gz extension but contained a plain tar due to a file-descriptor write. It is now gzip-compressed without changing the tar payload, whose original SHA-256 is `25a0031709a34ee98da3e77ffb3c7f4ad5913f7a5d9cd3d9924aa35ea44a2126`.

[analyze.py](analyze.py) checks the archive hashes and source and binary sizes against the manifest, compares the 205 retained verification stdout records to the verification JSON, rechecks the case-specific oracle fields across all builds and platforms, checks counted teardown and memory totals, and reconstructs all 1,200 timed commands in their recorded order. The timing runner checked every timed execution against the corresponding verified plain oracle before adding a sample. The timing JSON contains only cumulative elapsed samples, not the individual timed stdout or event times. This offline audit verifies the saved evidence and runner checks, but cannot independently reconstruct each timed oracle from the timing JSON.

Reproduce the analysis without running the benchmarks:

```sh
python3 experiments/default-profile-research/reactive/results/analyze.py
```

The audit passed for 45 exact measured files (15 native executables, 15 Wasm modules and 15 JS loaders), 205 timer-disabled verification outputs, 82 counted rows, 50 timing comparisons and all 1,200 commands. The [original timing JSON](reactive.json.gz) is deterministic gzip of the unmodified report. [reactive.json.sha256](reactive.json.sha256) gives the uncompressed SHA-256. [measured.tar.gz](measured.tar.gz) contains the exact measured files and the original manifest. No builds or timings were run for this analysis.

## Auto profile comparison

All times are milliseconds of cumulative step latency per process run. The paired ratio is the median of the individual ready/scan ratios in that order group; below 1 favors ready. It is not the ratio of the marginal medians. Reported p95 uses the empirical nearest-rank definition, which is the maximum with 6 or 12 observations. The pooled table gives each marginal median and p95. [comparisons.tsv](comparisons.tsv) gives the same statistics separately for AB, BA and pooled, including the paired ratio p95 and ratio of marginal p95s for each comparison. These small-sample p95 values are sensitive to an outlier and are not per-event p95. No browser was measured.

| Target | Workload | Profile | Scan median / p95 | Ready median / p95 | Paired AB | Paired BA | Paired pooled |
|---|---|---|---:|---:|---:|---:|---:|
| native | list-heavy | base | 17.557 / 17.715 | 19.787 / 22.160 | 1.129 | 1.135 | 1.129 |
| native | list-heavy | dense | 15.153 / 15.405 | 16.895 / 20.060 | 1.123 | 1.106 | 1.116 |
| native | web-frp | base | 0.173 / 0.185 | 0.189 / 0.251 | 1.100 | 1.097 | 1.097 |
| native | web-frp | dense | 0.161 / 0.336 | 0.178 / 0.226 | 1.083 | 1.112 | 1.101 |
| native | list-small | base | 0.826 / 1.023 | 0.869 / 1.083 | 1.053 | 1.067 | 1.060 |
| native | list-small | dense | 0.837 / 0.951 | 0.880 / 0.913 | 1.057 | 1.039 | 1.053 |
| native | list-quarter | base | 7.095 / 8.009 | 7.162 / 7.340 | 1.010 | 1.001 | 1.002 |
| native | list-quarter | dense | 7.209 / 7.501 | 7.097 / 7.143 | 0.984 | 0.982 | 0.982 |
| native | map-scan-small | base | 0.753 / 0.929 | 0.928 / 1.015 | 1.239 | 1.246 | 1.242 |
| native | map-scan-small | dense | 0.637 / 1.138 | 0.855 / 0.929 | 1.328 | 1.271 | 1.320 |
| native | map-scan-quarter | base | 7.416 / 7.556 | 7.879 / 8.142 | 1.065 | 1.053 | 1.059 |
| native | map-scan-quarter | dense | 6.430 / 6.604 | 7.065 / 7.362 | 1.113 | 1.084 | 1.103 |
| native | mixed-half | base | 2.862 / 3.037 | 2.954 / 3.071 | 1.027 | 1.036 | 1.031 |
| native | mixed-half | dense | 2.945 / 3.131 | 3.124 / 3.695 | 1.052 | 1.035 | 1.046 |
| native | churn | base | 2.167 / 2.366 | 1.008 / 1.039 | 0.475 | 0.459 | 0.463 |
| native | churn | dense | 2.105 / 2.262 | 0.915 / 1.173 | 0.438 | 0.432 | 0.432 |
| wasm | list-heavy | base | 39.239 / 50.737 | 44.675 / 49.420 | 1.145 | 1.140 | 1.140 |
| wasm | list-heavy | dense | 36.901 / 39.708 | 42.817 / 45.122 | 1.135 | 1.154 | 1.147 |
| wasm | web-frp | base | 5.776 / 6.425 | 5.420 / 8.029 | 0.879 | 1.351 | 1.067 |
| wasm | web-frp | dense | 5.724 / 5.873 | 6.526 / 7.813 | 0.853 | 1.322 | 1.179 |
| wasm | list-small | base | 9.375 / 9.913 | 12.058 / 13.969 | 1.392 | 0.947 | 1.275 |
| wasm | list-small | dense | 9.589 / 10.807 | 13.990 / 15.536 | 1.470 | 1.464 | 1.470 |
| wasm | list-quarter | base | 24.042 / 28.032 | 26.564 / 29.501 | 1.150 | 1.108 | 1.143 |
| wasm | list-quarter | dense | 24.611 / 29.509 | 26.936 / 29.940 | 1.201 | 1.047 | 1.078 |
| wasm | map-scan-small | base | 8.409 / 9.147 | 9.533 / 12.944 | 0.976 | 1.335 | 1.172 |
| wasm | map-scan-small | dense | 8.233 / 9.838 | 10.546 / 14.191 | 1.306 | 1.125 | 1.243 |
| wasm | map-scan-quarter | base | 23.447 / 25.758 | 23.846 / 32.626 | 0.996 | 1.049 | 1.043 |
| wasm | map-scan-quarter | dense | 21.841 / 23.440 | 24.333 / 25.397 | 1.078 | 1.080 | 1.080 |
| wasm | mixed-half | base | 14.470 / 16.027 | 16.700 / 17.948 | 1.208 | 1.173 | 1.203 |
| wasm | mixed-half | dense | 15.500 / 16.458 | 17.168 / 18.352 | 1.110 | 1.101 | 1.106 |
| wasm | churn | base | 6.304 / 7.271 | 7.015 / 15.791 | 1.159 | 1.011 | 1.074 |
| wasm | churn | dense | 7.652 / 15.028 | 6.032 / 13.436 | 0.947 | 0.724 | 0.876 |

- List-heavy: ready costs 11% to 13% more native and 14% to 15% more in Node by paired median. Both schedulers benefit from the dense package. The Node base marginal p95 favors ready despite the scan median win. Treat this as a tail observation, not a reversal of the median finding.
- Web FRP: native ready median overhead is about 10% in both orders. The base spans are only 0.17 to 0.19 ms per 512 events, and the dense scan maximum is an outlier. Node order reverses the ranking: AB favors ready, BA favors scan. There is no stable Node median win for either scheduler.
- Eight active roots: native managed lists favor scan by 5% to 6% with auto HO, and native stock map/scan by 24% to 32%. The Node list-small base and map-scan-small base rankings depend on order. The corresponding dense profiles favor scan in both orders.
- Quarter density (256 active, 768 idle): native managed list auto profiles are close to parity. Stock map/scan still favors scan native by 6% to 10%; Node base is near parity with a split order and dense favors scan. These cases have relatively expensive active callbacks. The fraction of idle roots alone does not predict the winner.
- Mixed-half: ready costs 3% to 5% more in native paired ready/scan comparisons; Node ready costs 11% to 20% more. Ready's forwarding allocation savings are not sufficient to remove its scheduler overhead in this workload.
- Churn: ready reduces native cumulative step latency by 54% to 57%. Both orders and the observed native p95 favor ready. Node base ready is slower and has a long upper tail. Dense ready is faster in both median order groups, but the p95 remains large (13.4 ms ready versus 15.0 ms scan). Native churn is strong evidence for ready in this particular suite, not proof of a browser or universal churn win.

## Explicit HO controls

A remains scan and B ready. Hold HO enabled for both base or dense, or hold HO disabled for both base. The managed HO binary contains the adapter metadata, and forwarding changes allocation counts. The app and scheduler binary groups have no HO adapters: preparation proved their preprocessed C equal under opposite HO flags after normalizing the diagnostic configuration print. Stock map/scan in the HO group has zero successful HO forwards, but we did not prove the code identical with opposite flags.

| Target | Workload | Matched policy | Scan median / p95 ms | Ready median / p95 ms | Paired AB | Paired BA | Paired pooled |
|---|---|---|---:|---:|---:|---:|---:|
| native | list-small | base HO 1 | 0.789 / 0.937 | 0.855 / 0.922 | 1.103 | 1.083 | 1.093 |
| native | list-small | dense HO 1 | 0.754 / 0.908 | 0.868 / 1.096 | 1.155 | 1.109 | 1.154 |
| native | list-small | base HO 0 | 0.819 / 0.842 | 0.977 / 1.209 | 1.226 | 1.175 | 1.185 |
| native | list-quarter | base HO 1 | 6.651 / 6.945 | 7.046 / 7.126 | 1.066 | 1.059 | 1.060 |
| native | list-quarter | dense HO 1 | 6.572 / 8.694 | 7.165 / 7.681 | 1.111 | 1.076 | 1.105 |
| native | list-quarter | base HO 0 | 7.017 / 7.586 | 7.567 / 7.722 | 1.079 | 1.087 | 1.083 |
| native | mixed-half | base HO 1 | 2.547 / 3.010 | 3.068 / 3.178 | 1.195 | 1.193 | 1.195 |
| native | mixed-half | dense HO 1 | 2.516 / 2.798 | 3.016 / 3.072 | 1.184 | 1.214 | 1.190 |
| native | mixed-half | base HO 0 | 2.850 / 2.990 | 3.208 / 3.419 | 1.143 | 1.111 | 1.126 |
| wasm | list-small | base HO 1 | 8.868 / 10.324 | 13.525 / 16.202 | 1.271 | 1.607 | 1.545 |
| wasm | list-small | dense HO 1 | 9.160 / 11.601 | 12.360 / 15.911 | 1.290 | 1.244 | 1.268 |
| wasm | list-small | base HO 0 | 9.680 / 10.932 | 12.334 / 14.069 | 1.236 | 1.273 | 1.258 |
| wasm | list-quarter | base HO 1 | 23.337 / 24.388 | 27.619 / 29.599 | 1.127 | 1.236 | 1.210 |
| wasm | list-quarter | dense HO 1 | 22.632 / 25.095 | 27.268 / 29.917 | 1.185 | 1.240 | 1.202 |
| wasm | list-quarter | base HO 0 | 24.053 / 25.101 | 29.372 / 32.408 | 1.186 | 1.200 | 1.200 |
| wasm | mixed-half | base HO 1 | 14.041 / 18.757 | 17.024 / 21.318 | 1.049 | 1.283 | 1.180 |
| wasm | mixed-half | dense HO 1 | 14.420 / 16.014 | 16.545 / 18.555 | 1.133 | 1.150 | 1.145 |
| wasm | mixed-half | base HO 0 | 14.621 / 16.565 | 16.724 / 18.257 | 1.129 | 1.141 | 1.140 |

Every matched HO comparison favors scan by paired median in both orders. Native ready costs 9% to 15% more for the small managed list with HO enabled, 6% to 11% more at quarter density with HO enabled, and about 19% more for the mixed list with HO enabled. Disabling HO on both base profiles also favors scan. All matched Node medians favor scan, though the size of the advantage varies by order. The controls separate HO's forwarding effect on allocation and show that auto-ready's native quarter-density parity does not establish a scheduler-only advantage. HO-only elapsed improvements cannot be measured as adjacent pairs here because the forced and auto samples come from separate blocks.

## Dense upgrade within each scheduler

The dense upgrade combines scalar int, Delay fusion and unique tail retention. Values are ratios of medians (dense/base), with a separate column for ratios of p95s. These are comparisons of independently sampled, adjacent scan/ready blocks, not paired dense/base timing. [dense-upgrades.tsv](dense-upgrades.tsv) also gives order-specific ratios and a separate estimate from the HO=1 blocks for the three managed workloads. A ratio below 1 favors dense.

| Target | Workload | Scan dense/base median / p95 | Ready dense/base median / p95 |
|---|---|---:|---:|
| native | list-heavy | 0.863 / 0.870 | 0.854 / 0.905 |
| native | web-frp | 0.929 / 1.816 | 0.941 / 0.898 |
| native | list-small | 1.013 / 0.930 | 1.013 / 0.843 |
| native | list-quarter | 1.016 / 0.937 | 0.991 / 0.973 |
| native | map-scan-small | 0.847 / 1.225 | 0.921 / 0.915 |
| native | map-scan-quarter | 0.867 / 0.874 | 0.897 / 0.904 |
| native | mixed-half | 1.029 / 1.031 | 1.058 / 1.203 |
| native | churn | 0.972 / 0.956 | 0.908 / 1.130 |
| wasm | list-heavy | 0.940 / 0.783 | 0.958 / 0.913 |
| wasm | web-frp | 0.991 / 0.914 | 1.204 / 0.973 |
| wasm | list-small | 1.023 / 1.090 | 1.160 / 1.112 |
| wasm | list-quarter | 1.024 / 1.053 | 1.014 / 1.015 |
| wasm | map-scan-small | 0.979 / 1.076 | 1.106 / 1.096 |
| wasm | map-scan-quarter | 0.931 / 0.910 | 1.020 / 0.778 |
| wasm | mixed-half | 1.071 / 1.027 | 1.028 / 1.023 |
| wasm | churn | 1.214 / 2.067 | 0.860 / 0.851 |

List-heavy and native stock map/scan show the clearest shared dense benefits. List-heavy cumulative malloc calls fall by 114,688 (10.8%) for both schedulers. Stock map/scan falls by 8,192 for the small case and 65,536 for quarter density (13.3% for each). Managed list and mixed-half counts do not change with dense at fixed scheduler and HO. Their dense medians are small or inconsistent in magnitude between blocks. Dense churn reduces 2,727 allocations for either scheduler, but the Node timing depends strongly on the distribution of runs. The native and Node web FRP timing spans differ substantially, and the Node ready dense median is worse in its independent comparison block. Do not use those differences as paired causal estimates.

## Counts, memory and code size

The separate counted runs establish allocation and index work. They are not the production timing runs. [resources.tsv](resources.tsv) retains every base, dense and forced-HO row on both targets, including malloc/realloc calls, requested bytes, peak requested bytes, live and reserved index peaks, direct destination hits, HO hits, and linked native executable and Wasm file sizes. For Wasm the table also reports the JS loader bytes separately. Churn counts include setup and the fixed checks. Other event counts subtract setup. The peak requested bytes include the runtime peak up through the event snapshot, not just bytes allocated during events. Sizes exclude native shared libraries and are for the entire translation unit shared by the corresponding group, not per-workload code.

| Target | Workload | Base malloc calls scan / ready | Dense malloc calls scan / ready | Base peak requested bytes scan / ready | Ready index peak bytes |
|---|---|---:|---:|---:|---:|
| native | list-heavy | 1,060,864 / 1,060,864 | 946,176 / 946,176 | 444,720 / 512,072 | 67,352 |
| native | web-frp | 9,184 / 9,184 | 8,160 / 8,160 | 2,544 / 3,384 | 840 |
| native | list-small | 57,344 / 53,248 | 57,344 / 53,248 | 4,072 / 4,824 | 840 |
| native | list-quarter | 458,752 / 425,984 | 458,752 / 425,984 | 475,496 / 555,048 | 79,640 |
| native | map-scan-small | 61,440 / 61,440 | 53,248 / 53,248 | 6,336 / 7,944 | 1,608 |
| native | map-scan-quarter | 491,520 / 491,520 | 425,984 / 425,984 | 770,368 / 976,192 | 205,824 |
| native | mixed-half | 229,376 / 212,992 | 229,376 / 212,992 | 53,608 / 73,600 | 19,992 |
| native | churn | 70,840 / 78,661 | 68,113 / 75,934 | 61,184 / 80,944 | 23,080 |
| wasm | list-heavy | 1,060,864 / 1,060,864 | 946,176 / 946,176 | 444,584 / 486,624 | 42,040 |
| wasm | web-frp | 9,184 / 9,184 | 8,160 / 8,160 | 2,408 / 2,896 | 488 |
| wasm | list-small | 57,344 / 53,248 | 57,344 / 53,248 | 3,936 / 4,336 | 488 |
| wasm | list-quarter | 458,752 / 425,984 | 458,752 / 425,984 | 475,360 / 523,456 | 48,184 |
| wasm | map-scan-small | 61,440 / 61,440 | 53,248 / 53,248 | 6,200 / 7,200 | 1,000 |
| wasm | map-scan-quarter | 491,520 / 491,520 | 425,984 / 425,984 | 770,232 / 898,232 | 128,000 |
| wasm | mixed-half | 229,376 / 212,992 | 229,376 / 212,992 | 53,472 / 65,560 | 12,088 |
| wasm | churn | 70,840 / 78,661 | 68,113 / 75,934 | 61,048 / 73,272 | 14,184 |

At equal HO, both schedulers have the same list and mixed allocation counts. For each target the auto policy removes 4,096 signal allocations and records 4,096 successful HO fills for list-small, 32,768 for list-quarter and 16,384 for mixed-half relative to scan auto; forcing scan HO 1 reproduces the saving, and forcing ready HO 0 removes it. The base native list-quarter requested bytes drop from 18,350,080 to 15,466,496 with HO enabled, while ready peak requested bytes remain 79,640 above matched scan (the ready index peak). Native list-heavy and web FRP base requested bytes are identical across schedulers. Every ready workload shows a higher peak requested allocation than scan, including churn despite its native speed benefit. Native churn adds 7,821 malloc calls across the whole suite and the ready index peaks at 23,080 bytes. Index peaks are not physical RSS or Wasm linear-memory capacity.

| Target | Group | Base bytes scan / ready | Dense bytes scan / ready |
|---|---|---:|---:|
| native | app | 127,024 / 144,616 | 131,232 / 148,824 |
| native | ho | 79,760 / 76,536 | 75,664 / 80,584 |
| native | scheduler | 81,616 / 91,320 | 81,624 / 91,376 |
| wasm | app | 117,411 / 130,993 | 119,663 / 133,346 |
| wasm | app JS loader | 70,724 / 70,725 | 70,725 / 70,726 |
| wasm | ho | 41,931 / 56,144 | 42,624 / 56,912 |
| wasm | ho JS loader | 70,994 / 70,995 | 70,995 / 70,996 |
| wasm | scheduler | 72,259 / 86,230 | 73,138 / 87,185 |
| wasm | scheduler JS loader | 70,959 / 70,960 | 70,960 / 70,961 |

The ready Wasm modules are larger by 13.6 to 14.3 kB in the base groups. Ready native executable size is higher for the app and scheduler groups; the auto HO native base executable is smaller than auto scan despite ready indexing (the dense ready executable is 4,920 bytes larger than dense scan). Linked executable sizes can vary with alignment, generated code elimination and HO selection, so the comparison is not a measurement of the index implementation in isolation.

## Relation to prior evidence

The historical both-stores candidate and sparse spreadsheet runs used different configurations, workloads or timing windows. Their large sparse ready wins remain evidence for large dormant populations with light active work. The fresh quarter-density managed list and map/scan samples identify adverse cases even with 768 idle roots, while native churn shows a favorable case at a different topology and workload. The current measurements do not establish a common density crossover or an aggregate throughput score. The prior dense spreadsheet comparison already demonstrated scan can obtain continuation savings with lower dense step latency. Here the list-heavy and stock map/scan counts and medians independently show that those savings do not require the ready index. The decision should account for active callback cost, dormant graph size and structural churn, as well as the index memory budget. No browser latency claim follows from Node Wasm.

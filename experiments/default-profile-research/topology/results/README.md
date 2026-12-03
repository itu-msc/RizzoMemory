# Matched scheduler topology results

Scan and ready do not dominate one another. The fresh C driver measurements favor ready for large sparse heaps on both native and Node Wasm. Scan wins the smallest heap and the dense and mixed workloads. Ready has a setup cost in every measured case and adds index storage proportional to the live heap, including dormant owners. The Wasm churn and small-heap results are less decisive than the native results.

Retain ready for long-lived sparse interactive graphs where dormant owners accumulate. Prefer scan for known small heaps, densely active workloads, or memory-sensitive deployments that can afford the cost of traversing dormant owners. There is no evidence for a general density cutoff or a universal default based on these ten cases.

## Provenance and verification

The two serial orders ran on 2026-12-03 between 07:28:29 and 07:29:56 UTC on logical CPU 4. The [window log](window.log) records the quiet-window confirmation, process snapshots, and order of all three experiment matrices. The host was not otherwise idle: the process snapshot includes the agent and service processes. The timing clock was monotonic wall time.

- Revision `89195917385e35cfecf68fab9669f60cf3674eb8`. Both raw files reference manifest SHA-256 `d070314ef75b96cc803786b455d89a0d122247cb265465507e3b5e12d98922fd`.
- The [manifest](../manifest.json) pins all 20 source files, exact compile commands, actual macros, and 24 archived artifacts. The analyzer checked every source hash, aggregate runtime hash, prepared tar SHA, each artifact size and hash, and equality of the archived manifest, counts and verification JSON to the copies in the repository. The original Node binary at `/usr/local/bin/node` also matched its manifest SHA when checked offline. The archive contains the timing, counted, sanitizer, block-probe and layout binaries or Wasm modules and launchers. It does not contain Node itself.
- The [preparation log](../preparation.txt), [initial setup failure](../initial-setup-failure.txt), [counted results](../counts.json), [verification record](../verification.json), and [prepared archive](../prepared.tar) remain available. The initial failure was a POSIX feature-macro setup error, not a runtime test failure. The successful preparation fixed the macro before compiling the pinned artifacts.
- Forward uses 21 adjacent pairs per target and case, 11 scan-first and 10 ready-first. Reverse reverses target and case order and uses 10 scan-first and 11 ready-first pairs. Together there are 840 pairs, 1,680 fresh production processes and 340,704 individual event durations. There are no missing or zero individual event durations. Every timed peak signal count matches the independent oracle.
- Recomputed every saved setup/teardown, pooled-event, per-process mean, per-event-kind and per-process event quantile, paired sample and paired mean ratio. All match the original summaries exactly. Event arrays duplicated within the JSON agree with the authoritative raw arrays. The original ordering metadata matches the expected rotations. This checks recorded orders, not an independent timestamp for each process.
- Recomputed the expected ordered callback IDs and values from the workload definitions, including the survivor sequence in grow-shrink. Encoded the resulting FNV-1a trace independently of the C runtime. All 60 counted records agree with the independent digest, output count, peak/final signals and measured scan/candidate counts. The 20 native sanitizer snapshots equal the corresponding nonsanitized native snapshots. Every teardown has zero live signals, edges, wait heads and blocks. All counted runs have zero scheduler fallbacks and destination hits. The separate two native sanitized block probes agree on the 4,511-event digest `f94ffa36cb7b40c2`. That probe result is preserved evidence, not a new run or an independently reconstructed block trace.

Independent oracle results below match every native and Wasm counted record, including the sanitized native records. Outputs and digests include warmup; visits and candidates exclude warmup.

| Case | Expected digest | Expected outputs | Peak signals | Scan visits | Ready candidates |
| --- | --- | ---: | ---: | ---: | ---: |
| fixed-0 | `80c9bbef0841018a` | 2,112 | 8 | 2,048 | 2,048 |
| fixed-100 | `80c9bbef0841018a` | 2,112 | 108 | 27,648 | 2,048 |
| fixed-1000 | `80c9bbef0841018a` | 2,112 | 1,008 | 258,048 | 2,048 |
| fixed-100000 | `80c9bbef0841018a` | 2,112 | 100,008 | 25,602,048 | 2,048 |
| clustered | `5e656c32797de832` | 33,792 | 32,896 | 8,421,376 | 32,768 |
| scattered | `5e656c32797de832` | 33,792 | 32,896 | 8,421,376 | 32,768 |
| dense | `07941f72f529526d` | 589,824 | 8,192 | 524,288 | 524,288 |
| mixed | `d0b3db925368690d` | 425,984 | 16,384 | 1,572,864 | 393,216 |
| rewire | `3a7147f444f736dd` | 204,800 | 9,216 | 1,769,472 | 196,608 |
| grow-shrink | `07418b2152eb60c9` | 2,800 | 1,282 | 161,560 | 2,800 |

The production binaries exclude counted instrumentation. The C driver validates exact callback order, values, updated flags and survivor state in counted runs; production runs check peak signals, dormant state and the empty heap sentinel links at teardown. Independent trace correctness is therefore evidence about the counted builds, not full trace validation of each timed process.

Scan is scheduler 0, ready is scheduler 4 with deferred blocks and singleton refresh. Destination passing is enabled in both. The HO auto header resolves off for scan and on for ready, but the driver has no generated destination adapter and records zero destination hits. The C driver has no Delay fusion or scalar tail-replacement certificate. This is not a measurement of compiler optimizations or an end-to-end compiled Rizzo application.

## Results

All times are microseconds. Each order has 21 processes per mode and case. Setup is the median across those processes. Each event pair in the table is pooled individual-event median / p95, not a quantile of process means. The paired ratio is the median / p95 of the 21 ratios of scan process mean event time to its adjacent ready process mean event time. Ratios above 1 favor ready; the wins column counts such pairs. The two orders are reported separately. Quantiles use the ordinary median and nearest-rank p95.

### Native

Forward order.

| Case | Scan setup | Ready setup | Ready/scan setup | Scan event | Ready event | Paired scan/ready | Ready wins |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 2.600 | 3.280 | 1.26 | 0.461 / 0.590 | 0.599 / 0.699 | 0.775 / 0.965 | 1/21 |
| fixed-100 | 14.000 | 23.941 | 1.71 | 0.660 / 0.691 | 0.640 / 0.689 | 1.036 / 1.090 | 18/21 |
| fixed-1000 | 129.091 | 187.672 | 1.45 | 4.050 / 4.160 | 0.691 / 0.730 | 5.863 / 6.853 | 21/21 |
| fixed-100000 | 14152.293 | 21980.545 | 1.55 | 442.368 / 481.032 | 0.820 / 0.870 | 536.235 / 556.724 | 21/21 |
| clustered | 4476.779 | 6470.011 | 1.45 | 134.411 / 147.152 | 9.070 / 9.440 | 14.969 / 15.390 | 21/21 |
| scattered | 4475.719 | 6504.664 | 1.45 | 136.601 / 149.021 | 13.580 / 14.000 | 10.127 / 10.310 | 21/21 |
| dense | 1140.307 | 1631.901 | 1.43 | 479.693 / 503.073 | 629.869 / 689.404 | 0.761 / 0.782 | 0/21 |
| mixed | 2295.225 | 3493.543 | 1.52 | 297.163 / 311.292 | 453.378 / 490.982 | 0.653 / 0.669 | 0/21 |
| rewire | 1228.448 | 1756.361 | 1.43 | 89.811 / 99.750 | 84.181 / 89.431 | 1.074 / 1.095 | 21/21 |
| grow-shrink | 154.652 | 220.051 | 1.42 | 5.230 / 18.080 | 1.900 / 18.550 | 1.843 / 1.887 | 21/21 |

Reverse order.

| Case | Scan setup | Ready setup | Ready/scan setup | Scan event | Ready event | Paired scan/ready | Ready wins |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 2.631 | 3.310 | 1.26 | 0.460 / 0.480 | 0.590 / 0.620 | 0.779 / 0.845 | 1/21 |
| fixed-100 | 13.921 | 23.990 | 1.72 | 0.670 / 0.720 | 0.650 / 0.790 | 1.027 / 1.081 | 15/21 |
| fixed-1000 | 131.892 | 193.171 | 1.46 | 4.089 / 4.141 | 0.700 / 0.770 | 5.916 / 6.079 | 21/21 |
| fixed-100000 | 14509.236 | 22662.489 | 1.56 | 478.168 / 556.765 | 0.810 / 0.901 | 596.854 / 625.099 | 21/21 |
| clustered | 4549.151 | 6655.863 | 1.46 | 134.031 / 147.221 | 9.120 / 9.659 | 14.790 / 15.065 | 21/21 |
| scattered | 4557.220 | 6635.174 | 1.46 | 135.931 / 150.060 | 13.620 / 14.080 | 10.049 / 10.162 | 21/21 |
| dense | 1161.048 | 1638.511 | 1.41 | 478.539 / 502.442 | 631.289 / 873.396 | 0.760 / 0.771 | 0/21 |
| mixed | 2296.895 | 3565.933 | 1.55 | 296.161 / 322.921 | 459.193 / 500.264 | 0.651 / 0.679 | 0/21 |
| rewire | 1247.108 | 1791.451 | 1.44 | 90.101 / 99.270 | 84.066 / 91.821 | 1.081 / 1.105 | 21/21 |
| grow-shrink | 156.910 | 223.921 | 1.43 | 5.280 / 18.250 | 1.929 / 18.811 | 1.847 / 2.105 | 21/21 |

### Node Wasm

Forward order.

| Case | Scan setup | Ready setup | Ready/scan setup | Scan event | Ready event | Paired scan/ready | Ready wins |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 49.060 | 200.912 | 4.10 | 2.130 / 4.249 | 2.360 / 4.230 | 0.873 / 1.514 | 5/21 |
| fixed-100 | 63.591 | 280.241 | 4.41 | 2.620 / 4.681 | 2.440 / 4.571 | 0.965 / 1.885 | 9/21 |
| fixed-1000 | 3518.712 | 3820.285 | 1.09 | 7.630 / 9.959 | 2.480 / 4.301 | 1.063 / 6.854 | 14/21 |
| fixed-100000 | 16764.000 | 32449.814 | 1.94 | 520.623 / 606.493 | 2.480 / 4.430 | 43.207 / 48.374 | 21/21 |
| clustered | 8055.694 | 13858.251 | 1.72 | 160.192 / 186.192 | 19.660 / 27.760 | 3.577 / 3.761 | 21/21 |
| scattered | 8082.153 | 13980.572 | 1.73 | 169.751 / 269.571 | 26.201 / 51.691 | 3.315 / 3.564 | 21/21 |
| dense | 4628.910 | 7909.722 | 1.71 | 1070.616 / 1138.448 | 1219.392 / 1325.119 | 0.876 / 0.924 | 0/21 |
| mixed | 5686.447 | 10135.458 | 1.78 | 619.794 / 788.266 | 739.790 / 776.265 | 0.840 / 0.920 | 1/21 |
| rewire | 4667.651 | 8233.154 | 1.76 | 170.601 / 184.631 | 156.427 / 186.371 | 1.003 / 1.107 | 11/21 |
| grow-shrink | 3549.454 | 3574.383 | 1.01 | 8.645 / 58.590 | 5.240 / 60.460 | 1.243 / 3.855 | 13/21 |

Reverse order.

| Case | Scan setup | Ready setup | Ready/scan setup | Scan event | Ready event | Paired scan/ready | Ready wins |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 49.130 | 201.452 | 4.10 | 2.070 / 4.240 | 2.349 / 4.260 | 0.899 / 1.124 | 3/21 |
| fixed-100 | 63.959 | 281.932 | 4.41 | 2.600 / 4.780 | 2.310 / 4.180 | 1.028 / 1.570 | 13/21 |
| fixed-1000 | 3532.622 | 3896.116 | 1.10 | 7.691 / 10.360 | 2.470 / 4.269 | 1.097 / 6.977 | 15/21 |
| fixed-100000 | 16774.680 | 33142.879 | 1.98 | 512.833 / 577.974 | 2.490 / 4.499 | 39.946 / 43.656 | 21/21 |
| clustered | 7940.032 | 13684.061 | 1.72 | 160.631 / 181.431 | 19.995 / 28.790 | 3.597 / 3.854 | 21/21 |
| scattered | 7912.451 | 13746.960 | 1.74 | 171.171 / 340.373 | 25.351 / 53.099 | 3.358 / 5.282 | 21/21 |
| dense | 4555.550 | 7998.482 | 1.76 | 1077.226 / 1228.718 | 1222.299 / 1325.170 | 0.884 / 1.000 | 2/21 |
| mixed | 5583.637 | 10224.007 | 1.83 | 619.105 / 640.493 | 737.409 / 777.934 | 0.845 / 0.864 | 0/21 |
| rewire | 4596.140 | 7948.631 | 1.73 | 171.403 / 186.341 | 157.251 / 175.192 | 1.021 / 1.125 | 15/21 |
| grow-shrink | 3550.085 | 3972.406 | 1.12 | 8.619 / 58.730 | 4.691 / 60.211 | 0.903 / 3.717 | 9/21 |

## Index storage and artifact size

Memory in bytes. Ready setup and peak through the end of the measured events are requested index bytes; live / reserved is the snapshot after measured events. Scan uses zero explicit index bytes. All 88-byte signal objects have the same size in both modes. These figures exclude signal and continuation storage, allocator overhead, RSS and Wasm linear-memory capacity.

| Case | Native setup | Native live / reserved | Native peak | Wasm setup | Wasm live / reserved | Wasm peak |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 840 | 384 / 456 | 840 | 488 | 256 / 232 | 488 |
| fixed-100 | 8,872 | 5,184 / 3,688 | 9,328 | 5,320 | 3,456 / 1,864 | 5,504 |
| fixed-1000 | 78,544 | 48,384 / 30,160 | 78,544 | 47,504 | 32,256 / 15,248 | 47,504 |
| fixed-100000 | 8,264,312 | 4,800,384 / 3,463,928 | 9,208,144 | 4,948,888 | 3,200,256 / 1,748,632 | 5,406,944 |
| clustered | 2,552,984 | 1,579,008 / 973,976 | 2,552,984 | 1,545,144 | 1,052,672 / 492,472 | 1,545,144 |
| scattered | 2,552,984 | 1,579,008 / 973,976 | 2,552,984 | 1,545,144 | 1,052,672 / 492,472 | 1,545,144 |
| dense | 636,136 | 393,216 / 242,920 | 636,136 | 384,968 | 262,144 / 122,824 | 384,968 |
| mixed | 1,272,600 | 786,432 / 486,168 | 1,272,600 | 770,104 | 524,288 / 245,816 | 770,104 |
| rewire | 699,392 | 442,368 / 257,024 | 699,440 | 424,960 | 294,912 / 130,048 | 424,992 |
| grow-shrink | 79,736 | 49,248 / 30,816 | 96,288 | 48,248 | 32,832 / 15,584 | 58,624 |

| Production artifact | Scan bytes | Ready bytes | Ready / scan |
| --- | ---: | ---: | ---: |
| Native ELF | 84,696 | 61,016 | 0.720 |
| Wasm module | 30,378 | 43,006 | 1.416 |
| Node launcher | 69,916 | 69,917 | 1.000 |

Native ready uses a 48-byte edge and 328-byte block. Wasm ready uses a 32-byte edge and 168-byte block. At 100,000 dormant signals the ready peak index alone reaches 9.21 MB native and 5.41 MB Wasm. It costs memory to skip dormant signals. The native ELF is smaller with ready in this particular linked driver, while the Wasm module is 42% larger. These are complete on-disk artifact sizes rather than scheduler text-section sizes or application bundle estimates.

## Decisions by topology

- Fixed chain, no dormant owners: scan wins 20 of 21 pairs in each native order. Ready needs 26% more native setup time and about 29% more median event time. Node scan wins 16 and 18 of 21 pairs. Node ready setup is about 4.1 times scan; pooled p95 is nearly equal.
- 100 dormant owners: native ready median is 0.02 µs lower in both orders, but reverse ready p95 is worse. The native paired median advantage is only 3% to 4%, despite 71% to 72% higher setup cost. Wasm paired means disagree in direction between orders even though ready has a lower pooled event median. Neither target has a strong ready recommendation at this point.
- 1,000 dormant owners: native ready wins every pair, with paired means about 5.9 times faster and lower p95 in both orders. Wasm pooled medians show an approximately 3.1-fold advantage, but paired mean medians show only 1.06 and 1.10 times. Ready wins 14 and 15 pairs. This is evidence of lower steady event latency, not a decisive process-level throughput win at 1,000 dormant signals on Node.
- 100,000 dormant owners: ready wins all pairs in both orders on both targets. Native scan visits 25,602,048 signals across 256 measured events; ready visits 2,048 candidates. Native paired mean ratios are 536 and 597. Wasm paired mean ratios are 43 and 40, substantially lower than its roughly 206 to 210-fold pooled median ratio due to long events in the ready processes. Ready setup is roughly 1.55 times native and 1.96 times Wasm. Its native setup premium is about 8 ms to 9 ms, versus hundreds of microseconds saved per typical event. This is clearest for a sustained event stream rather than a graph that is constructed and discarded.
- Clustered and scattered: same 32,896 signals, 128 active independent waits and identical candidate counts. Native ready is about 14.8 to 15.0 times faster by paired means for clustered and 10.0 to 10.1 times for scattered. Wasm paired ratios are 3.58 to 3.60 and 3.31 to 3.36. Both are unanimous ready wins. Scattered ready events cost more than clustered events despite identical callback work, so density alone is insufficient.
- Dense: both schedulers visit 524,288 active signals. Ready loses every native pair and 40 of 42 Wasm pairs. Scan has lower medians and p95s in both orders and less setup and index storage. Native ready's paired mean latency is approximately 31% higher, Wasm's approximately 13% to 14% higher.
- Mixed: ready visits only a quarter as many candidates as scan, yet scan wins every native pair and 41 of 42 Wasm pairs. Native ready has about 54% higher paired mean event time; Wasm about 18% to 19% higher. Wasm reverse p95 favors scan, unlike the forward pooled p95. The count reduction is not itself a guarantee of a latency reduction.
- Rewire: 1,024 active owners switch channels each event. Native ready wins all pairs with a modest 7% to 8% paired advantage and lower p95 in both orders. Wasm pooled medians favor ready but paired means are close to parity (1.003 and 1.021), with 11 and 15 ready wins. Its p95 changes direction across orders. Index maintenance limits the advantage despite a ninefold reduction in visited owners.
- Grow-shrink: ready eliminates most dormant scan visits but pays for inserting and deleting edges and blocks. Native ready wins all pairs, has approximately 1.84 times better paired means, and has a lower pooled median. Its pooled p95 is slightly worse in both orders. Wasm ready's pooled medians are lower but its p95 is worse and the paired mean result reverses (1.24 forward and 0.90 reverse). The result does not support a general recommendation for mutation-heavy workloads on Wasm.

The observed small fixed-chain crossover is between zero and 100 dormant signals by pooled median on these specific targets, but the result at 100 is marginal. Native supports an unambiguous latency and paired-mean gain at 1,000; Wasm supports one at 100,000. These are measured points, not a precise numerical threshold. The startup premium, index allocation and application event count matter.

## Adverse tails and process variation

The pooled p95 is a statistic of all events in an order. It does not weight processes as independent statistical observations, and it is not the p95 of process means. In Node, eight driver warmups do not eliminate rare millisecond-scale events. No event was discarded. The data do not identify the cause of these events; JIT compilation, allocator and host effects are possible mechanisms, not measured attributions.

| Target / case | Order | Scan run mean median / p95 | Ready run mean median / p95 | Scan max event | Ready max event |
| --- | --- | ---: | ---: | ---: | ---: |
| native / dense | forward | 479.561 / 497.001 | 628.319 / 663.702 | 831.355 | 2016.832 |
| native / dense | reverse | 478.959 / 487.627 | 629.719 / 852.222 | 801.554 | 1109.657 |
| wasm / fixed-0 | forward | 23.051 / 24.488 | 26.144 / 27.385 | 3626.354 | 4090.258 |
| wasm / fixed-0 | reverse | 24.371 / 25.410 | 26.518 / 28.205 | 4306.939 | 4117.768 |
| wasm / fixed-1000 | forward | 18.949 / 20.574 | 18.035 / 19.909 | 2553.118 | 3423.383 |
| wasm / fixed-1000 | reverse | 19.454 / 20.426 | 17.768 / 21.094 | 3262.751 | 3018.990 |
| wasm / fixed-100000 | forward | 535.391 / 577.416 | 12.410 / 13.980 | 1998.563 | 2392.705 |
| wasm / fixed-100000 | reverse | 526.624 / 542.564 | 13.066 / 15.383 | 1944.532 | 2207.964 |
| wasm / rewire | forward | 175.213 / 194.791 | 181.044 / 212.685 | 3905.376 | 9902.654 |
| wasm / rewire | reverse | 180.893 / 200.072 | 174.934 / 212.012 | 7755.521 | 8532.327 |
| wasm / grow-shrink | forward | 38.858 / 51.378 | 30.502 / 59.176 | 3751.034 | 4173.047 |
| wasm / grow-shrink | reverse | 39.560 / 55.060 | 41.063 / 54.521 | 3605.954 | 4044.177 |

Grow-shrink event kinds, pooled median / p95 in µs. Each process has 80 grows, 40 removes and 20 survivor probes.

| Target | Order | Event kind | Scan | Ready |
| --- | --- | --- | ---: | ---: |
| native | forward | grow | 5.020 / 8.389 | 1.801 / 6.780 |
| native | forward | remove | 6.280 / 6.680 | 2.790 / 3.330 |
| native | forward | probe | 13.806 / 18.540 | 9.116 / 19.501 |
| native | reverse | grow | 5.070 / 8.520 | 1.840 / 6.990 |
| native | reverse | remove | 6.349 / 6.790 | 2.840 / 3.910 |
| native | reverse | probe | 18.009 / 19.741 | 9.036 / 19.660 |
| wasm | forward | grow | 7.875 / 14.720 | 4.300 / 10.519 |
| wasm | forward | remove | 12.445 / 21.340 | 10.910 / 14.970 |
| wasm | forward | probe | 27.655 / 68.621 | 24.070 / 91.241 |
| wasm | reverse | grow | 7.981 / 15.011 | 4.080 / 9.700 |
| wasm | reverse | remove | 12.595 / 19.391 | 10.860 / 14.370 |
| wasm | reverse | probe | 25.960 / 66.209 | 24.835 / 172.501 |

Native dense ready reverse p95 is 873 µs despite a 631 µs median. All 67 events strictly above the pooled p95 occur in the three processes with the most such events. Forward has 65 of 67 in the top three processes as well. Wasm dense forward shows a similar concentration for both modes (66 and 67 of 67). This limits the precision of pooled p95 as an estimate for future processes. It does not erase the paired mean and median scan wins in dense cases.

Wasm grow-shrink ready reverse survivor-probe p95 reaches 172.5 µs, versus scan's 66.2 µs. Native ready's probe p95 is worse forward and close to scan reverse. Ready grows and removes are faster by median and p95 in both targets and orders. The combined p95 cannot be interpreted as the cost of one homogeneous event kind.

First-mode subgroups in [summary.json](summary.json) retain paired means by rotation order. The large sparse wins and dense/mixed scan wins survive stratification. In Wasm grow-shrink forward the median ratio is 0.863 for scan-first and 2.094 for ready-first, while reverse is 0.973 and 0.842. This sensitivity is a reason not to infer a robust Wasm churn win. There are only 10 or 11 pairs in each subgroup.

## Historical comparison and limits

The analyzer reads the [historical native repeat](../../../stable-tail-council/results/native-full-repeat.json.gz) at revision `48682725c7e9ebb719c99b01679817b179e91b29` and verifies workload parameters, digests and output counts against all ten current cases. Its 12 rotations, different runtime and benchmark hash, and disabled destination setting prevent a within-window speedup claim. It shows the same broad direction: sparse ready gains, scan wins for tiny, dense and mixed, and a small native rewire advantage. See the [preparation report's historical table](../README.md#historical-evidence) for those values. The fresh data support the direction, not a quantitative improvement over that study.

The experiment uses one host, one Node version and two adjacent serial passes in one quiet window. It has no independent-day repeat or confidence interval. It does not measure browser Wasm, generated continuation optimizations, full applications, compile time, total requested allocation, resident memory, or the frequency of each workload in practice. The scheduler work counters explain behavior in these drivers. They cannot establish a workload distribution for choosing a universal default. The compiled reactive and list experiments address different workload classes, and this analysis does not combine them into a score.

## Reproduce offline

The two raw JSON files are archived without changing their bytes using gzip without a timestamp or filename. [raw.sha256](raw.sha256) records each original decompressed SHA-256 and the full window-log SHA. The analyzer requires Python 3.10 or later and the pinned source tree, historical archive and prepared artifacts. It does not execute benchmarks, binaries or builds.

```sh
cd experiments/default-profile-research/topology/results
python3 analyze.py > /tmp/topology-summary.json
cmp /tmp/topology-summary.json summary.json
```

[summary.json](summary.json) includes every case/order's setup and teardown quantiles, pooled quantiles, mean event time, process-mean and process-p95 quantiles, maximum event and process mean, tail concentration, paired-ratio range, first-mode subgroups, independent oracle and memory/counter results. Raw durations and the original per-process quantiles remain in the two compressed files.

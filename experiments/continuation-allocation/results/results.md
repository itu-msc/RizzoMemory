# Serial timing results

## Result

Dense 1,280-row replays show a repeatable improvement for ready4 with the same new compiler and fusion enabled. The core median falls 12.8% and 13.4% in Node, 21.5% and 17.9% in native, and 11.0% and 18.6% in Chromium. The dense p95 also falls in both runs, although the second native p95 changes by only 2.6%. The 16,653 eliminated allocations and 49,959 eliminated RC mutations predicted by the lifetime analysis are independently confirmed by the [counts](../counts/README.md). The timing differences are ratios or differences of medians, not paired measurements of the cost of those operations. They include code-generation and runtime effects of enabling fusion.

The other enabled schedulers also improve dense versus their old artifacts. They lack a timed same-new-compiler disabled control. Ready4 on is not uniformly fastest: scan on has the lowest native dense median in both runs; delta on has the lowest Node dense median. Delta on leads Chromium in the first run; scan on leads in reverse. The JS gap remains substantial.

## Dense, 1,280 rows

Every cell with two values reports first/reverse separately. All times are milliseconds. Median and nearest-rank p95 are recomputed for each set of 21 replays. They are the 11th and 20th sorted observations; no historical samples are pooled.

| Mode | Native median | Native p95 | Node core median | Node core p95 | Browser core median | Browser core p95 |
|---|---:|---:|---:|---:|---:|---:|
| Old scan | 1.573/1.600 | 1.634/1.628 | 3.052/3.169 | 3.190/3.212 | 2.995/2.995 | 3.355/3.245 |
| Old ready4 | 1.967/1.943 | 2.106/2.455 | 3.213/3.133 | 3.559/3.357 | 3.380/3.320 | 3.860/3.880 |
| Old delta | 1.784/1.908 | 1.965/1.990 | 2.825/2.862 | 2.897/2.911 | 2.990/3.015 | 3.295/3.445 |
| New scan on | 1.361/1.363 | 1.392/1.409 | 2.643/2.647 | 2.681/2.734 | 2.670/2.570 | 2.890/2.680 |
| New ready4 off | 2.007/2.013 | 2.031/2.060 | 3.111/3.228 | 3.688/3.393 | 3.235/3.305 | 3.435/3.515 |
| New ready4 on | 1.575/1.653 | 1.684/2.007 | 2.714/2.796 | 2.918/2.957 | 2.880/2.690 | 3.010/3.090 |
| New delta on | 1.407/1.441 | 1.440/1.501 | 2.488/2.554 | 2.766/2.675 | 2.660/2.715 | 2.995/2.950 |

Core JS medians in Node are 0.252/0.263 ms. Each browser bundle has its own matched JS distribution; its core median ranges from 0.135 to 0.165 ms across the two runs. The following are Wasm/JS ratios of medians within the same run (and, in Chromium, the same bundle).

| Mode | Node core | Node total | Chromium core | Chromium total |
|---|---:|---:|---:|---:|
| Old scan | 12.10/12.06 | 12.01/11.95 | 20.66/19.97 | 15.20/14.37 |
| Old ready4 | 12.74/11.92 | 12.63/11.82 | 23.31/21.42 | 16.55/14.25 |
| Old delta | 11.20/10.89 | 11.10/10.79 | 21.36/18.84 | 14.74/13.54 |
| New scan on | 10.47/10.07 | 10.39/9.99 | 18.41/17.72 | 11.70/12.69 |
| New ready4 off | 12.33/12.28 | 12.23/12.18 | 20.22/20.66 | 15.83/14.83 |
| New ready4 on | 10.76/10.64 | 10.67/10.56 | 19.20/16.30 | 13.16/11.83 |
| New delta on | 9.86/9.72 | 9.78/9.64 | 19.70/17.52 | 12.52/13.09 |

The same-compiler ready4 core difference is 0.433/0.360 ms native, 0.397/0.432 ms Node and 0.355/0.615 ms Chromium. Dividing these differences by the fusion-hit count would not isolate the cost of an allocation, an RC write or a CPU cycle. The ready4 bridge is small relative to its core in dense. Total and outer times corroborate the core result.

| Target, ready4 | Bridge median | Total median | Outer median |
|---|---:|---:|---:|
| Node New ready4 off | 0.008/0.008 | 3.120/3.237 | 3.128/3.241 |
| Node New ready4 on | 0.007/0.008 | 2.721/2.805 | 2.725/2.810 |
| Browser New ready4 off | 0.090/0.105 | 3.325/3.410 | 3.325/3.410 |
| Browser New ready4 on | 0.085/0.100 | 2.960/2.780 | 2.960/2.785 |

## All workloads

Each cell contains native, Node, Chromium core median ratios in that order. Each ratio is first/reverse. Lower is faster. The ready4 on/off comparison isolates the flag on the new compiler; the scan and delta comparisons include compiler changes. New ready4 off/old ready4 is an adverse control for changes unrelated to enabling fusion. The JSON retains ready4 on/old ready4, all p95 ratios, JS ratios, bridge, total, outer, and between-run ratios for all cases.

| Rows and scenario | Ready4 on/off | Scan on/old | Delta on/old | Ready4 off/old |
|---|---|---|---|---|
| 128 dense | 0.66/0.71, 0.83/0.88, 0.79/1.11 | 2.11/0.65, 0.82/0.84, 0.84/0.90 | 0.33/1.28, 0.79/0.82, 0.84/0.92 | 2.24/1.04, 0.93/0.97, 1.13/0.90 |
| 128 sparse | 0.94/0.77, 0.97/0.94, 1.12/1.15 | 1.50/0.99, 1.00/0.98, 1.02/0.99 | 0.77/0.89, 0.97/0.98, 0.95/0.85 | 0.97/1.26, 0.98/1.01, 0.89/1.00 |
| 128 switch | 0.97/0.69, 0.95/0.96, 0.88/0.88 | 1.48/1.03, 1.00/0.98, 1.04/1.01 | 0.30/0.75, 0.92/0.99, 0.87/0.93 | 0.91/1.32, 0.97/0.98, 1.07/0.94 |
| 128 churn | 0.89/0.93, 0.92/0.89, 1.00/1.00 | 0.98/0.99, 0.98/1.02, 1.08/0.98 | 0.76/0.91, 0.94/1.07, 0.92/0.92 | 1.00/1.02, 1.01/1.03, 1.08/1.08 |
| 128 diamond | 0.96/0.95, 0.94/0.93, 0.89/0.89 | 1.03/0.90, 0.99/0.98, 1.07/1.03 | 0.89/0.96, 0.93/0.95, 1.12/0.83 | 0.97/1.00, 0.98/1.01, 1.06/1.12 |
| 1280 dense | 0.78/0.82, 0.87/0.87, 0.89/0.81 | 0.87/0.85, 0.87/0.84, 0.89/0.86 | 0.79/0.76, 0.88/0.89, 0.89/0.90 | 1.02/1.04, 0.97/1.03, 0.96/1.00 |
| 1280 sparse | 0.91/0.92, 0.96/0.97, 0.89/0.95 | 1.01/1.02, 1.01/0.98, 1.02/0.99 | 0.94/0.92, 0.99/0.94, 1.11/0.84 | 1.01/1.01, 0.97/0.99, 1.12/1.06 |
| 1280 switch | 0.87/0.91, 0.96/0.93, 1.00/0.94 | 0.99/0.98, 1.01/0.99, 1.02/1.00 | 0.89/0.91, 0.94/0.94, 1.00/1.08 | 0.94/1.00, 0.95/1.03, 0.94/1.00 |
| 1280 churn | 0.83/0.79, 0.95/0.93, 0.93/1.00 | 1.00/1.01, 1.01/0.98, 1.01/1.00 | 0.93/0.93, 0.92/0.92, 1.00/0.92 | 1.11/1.17, 0.97/1.02, 0.93/1.08 |
| 1280 diamond | 0.90/0.92, 0.94/0.96, 0.95/0.73 | 1.03/1.02, 1.01/0.99, 1.02/1.01 | 0.92/0.94, 0.93/0.90, 0.89/0.89 | 0.96/1.01, 0.96/0.97, 1.00/1.05 |

Ready4 on reduces the Node core median in all ten cases in both runs. At 1,280 rows the non-dense savings are 3.5% to 6.9% in Node and 8.2% to 21.4% in native. Chromium sparse, switch, churn and diamond improve or tie at 1,280 rows, but several small differences are one or two 0.005 ms timer ticks. At 128 rows, same-compiler Chromium sparse regresses 11.8%/15.0%, dense reverses from a 21.0% gain to an 11.1% loss, and churn ties. The ready4-on native p95 for 128 sparse is 2.02x off in the first run but 0.71x in reverse. The Chromium 1,280 switch and churn p95 ratios are 1.17/0.95 and 1.22/1.00. Small workload results do not establish uniform tail improvements.

The old native 128 dense control medians move substantially between runs: scan 0.146/0.197 ms, ready4 0.210/0.162 ms, delta 0.360/0.152 ms. Even the new disabled ready4 moves 0.471/0.169 ms. Consequently the first 128-row scan and delta comparisons against old controls are unreliable estimates of fusion. New ready4 off is 1.02/1.04x old ready4 for large native dense, 0.97/1.03x in Node and 0.96/0.995x in Chromium. The old compiler differs in generated C and Wasm bytes. The old and new disabled comparison is not a measurement of flag-on cost. The enabled scan regressions in large native sparse, churn and diamond are small but repeat; near-zero differences cannot be claimed as improvements.

## Evidence and limits

- Both runs use the fixed case order dense, sparse, switch, churn, diamond at 128 rows and then at 1,280 rows. Each uses three untimed preconditioning replays and 21 warm samples. Native rotates the seven mode positions by case; Node rotates its eight engines by case and sample, with JS always first in the base list. The base Wasm/native list is truly reversed in run two. Chromium alternates JS/Wasm within each bundle and visits the actual seven bundle start timestamps in forward and exact reverse order. Case order itself is not reversed.
- The timing window logs 04:30:16 through 04:31:05 CET on December 3, 2026. Native, Node and Chromium start in that order in each run. Node v24.21.0, Chromium 159.0.8154.6, Linux 6.12.117, AMD Ryzen 5 8600G, six virtual CPUs under KVM. The load average was 2.15/1.61/0.87 at the start and 1.65/1.55/0.89 at the end. The serial runner avoids concurrent benchmarks within the measurement process. The log does not prove exclusive CPU use, stable frequency or absence of VM scheduling noise. Two ordered repetitions are not confidence intervals.
- Native core measures only sheet_apply. Node and browser core exclude packing; bridge is total minus core. Node has no DOM subscriber work. Browser total includes synchronous rendering/control work, not paint. Outer includes replay-loop and timing-record overhead. Reset, setup and disposal are outside timing. No cold-start, paint, memory-exhaustion or production deployment claim follows.
- All 10 binary fixtures decode to the exact same trace/reset edits in all Node and Chromium cases. Their final reset workbook equals their initial workbook. The retained native verification reports cover 140 production/counted case checks, with every batch/reset and disposal reported successful. Native timing reports identify exact binary/fixture/verification hashes and contain production only. Node timing checked projections before and after each replay and all browser samples passed the corresponding snapshot checks; their raw timing files do not contain the snapshots or per-sample digests.
- Both runs' merged verification reports have identical engine entries (different JSON key order). Production and counted Node oracle entries agree on 970 operations, 20 lifetimes and digest `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Browser production verification agrees on 344 batches and DOM digest `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`. These are independently recorded verification digests, not newly recomputed full-workbook or DOM digests.
- The archived per-mode manifests match every listed file. Retained binaries, loaders, dist Wasm, HTML, source, native driver/HO header, compiler and fixtures match the scratch manifests and timing/verification metadata. Same-new ready4 off/on generated C and counted C match byte for byte; native commands and Wasm arguments identify the explicit 0/1 flag. The analysis also verifies the unmeasured scan/delta off module hashes recorded in the scratch off-comparison report. All sample sums, medians and p95 match the retained summaries.
- [evidence.tar.gz](evidence.tar.gz) stores exact original report bytes for both timing runs, the timing-window log, native/Node/Chromium verification reports, original scratch manifests/build arguments and the referenced artifacts. Its member names mirror the scratch archive; compiler-input and repo-input contain the additional compiler and matched driver/header files. [evidence.sha256](evidence.sha256) records each member's original SHA-256. The duplicate browser reports at scratch root were checked identical to the per-comparison copies and are not stored twice. The previous combined verification report matches the committed compressed baseline byte for byte. No original report was rewritten.

## Reproduce

The analysis uses only Python's standard library and reads the retained archive, with no new measurements.

```sh
R=experiments/continuation-allocation/results
J=$(mktemp /tmp/rizzo-continuation-statistics.XXXXXX.json)
python3 "$R/analyze.py" > "$J"
cmp "$J" "$R/statistics.json"
E=$(mktemp -d /tmp/rizzo-continuation-evidence.XXXXXX)
tar -xzf "$R/evidence.tar.gz" -C "$E"
(cd "$E" && sha256sum -c "$OLDPWD/$R/evidence.sha256")
```

To collect fresh runs, use the prepared original scratch with all seven registered modes intact, a quiet window, and distinct new output paths. Do not overwrite the retained comparison directories. See [measurement preparation](../measurement/README.md) to reconstruct the baseline and fusion variants in fresh directories from the isolated compiler inputs.

```sh
M=experiments/continuation-allocation/measurement
S=/tmp/rizzo-continuation-measurement.hmBCwL/archive
D=$(mktemp -d "$S/fresh-timing-XXXXXX")
CONTINUATION_QUIET_WINDOW=confirmed SHEET_SAMPLES=21 "$M/run.sh" "$S" time \
  "$D/first-${D##*/}" lean-scan lean-ready lean-delta fusion-lean-scan-1 \
  fusion-lean-ready-0 fusion-lean-ready-1 fusion-lean-delta-1
CONTINUATION_QUIET_WINDOW=confirmed SHEET_SAMPLES=21 "$M/run.sh" "$S" time \
  "$D/reverse-${D##*/}" fusion-lean-delta-1 fusion-lean-ready-1 \
  fusion-lean-ready-0 fusion-lean-scan-1 lean-delta lean-ready lean-scan
```

The retained [statistics.json](statistics.json) covers both runs and contains unrounded ratios, with exact rational forms derived from the serialized sample values. The tables round ratios only for presentation.

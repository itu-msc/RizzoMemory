# Automatic scalar continuation timings

The compiler-generated specialization reduces every dense core median in all 48 matched comparisons. At 1,280 rows with fusion enabled, the observed large-dense core improvements are about 6% to 17% native when the anomalous forward original-off comparison is set aside for interpretation, 9% to 13% Node, and 8% to 16% Chromium. The source clone showed a similar effect in a separate campaign. Typed int is not required for the gain. Sparse and other controls show mixed changes, adverse medians and tails. These results do not establish a speed non-regression bound.

## Measurement and verification

The four blocks ran serially on 2026-12-03, 05:07:25 to 05:08:12 local time, in this order: fusion 1 forward, fusion 0 forward, fusion 0 reverse, fusion 1 reverse. The system was an AMD Ryzen 5 8600G under Linux 6.12.117 with GCC 14.2, Node 24.21.0 and Chromium 159.0.8154.6. One-minute load averages ranged between 1.12 and 1.29. CPU isolation was not demonstrated.

All eight builds used the same unmodified workbook from `d6bd48ac531411d758e69d03b24de9c312fb5461`, SHA-256 `b3ff58a879a0b92a0d5a5940e1a62cf64ea89062e6094923d79562dd864e6acc`. The compiler SHA-256 is `1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb`. Original sets scalar continuations off; automatic sets scalar continuations int. The suffix off/int denotes the separate typed backend option. The scalar-off generated C matches the source-clone campaign byte for byte. The JS source, shared frontend and timed fixtures also match that campaign.

Each engine and case retained 21 warm samples after three precondition replays. Native rotates the four modes per case, Node rotates the five engines per sample and case with JS first in the base order, and Chromium runs the four bundles serially in each block. Each browser bundle pairs and alternates its own JS and Wasm pages. The reverse blocks reverse the four modes, not the fixed case list. Node and browser sample order is documented by the pinned runner and metadata rather than independently timestamped per sample.

Native core is the sum of time within `sheet_apply` over the trace. Node and Chromium separately report core, bridge, total (core plus bridge) and outer replay time, with a 12-row visible projection. Chromium bridge includes DOM work. These intervals differ across targets. No cold, setup, memory or wrapper-only elapsed timing was taken. Only production artifacts were timed.

The analysis verified all 385 raw archive members, 574 browser archive members, 32 compiler/input pins and five runner hashes. It checked the workbook hash for every mode, the scalar and typed flag records, native production and counted binary hashes, matching native and Node oracle records, production Wasm/loader/HTML bundle hashes, unchanged JS, and byte equality of the 16 browser output copies to their originals. It decoded each binary fixture and independently reconstructed its reset, checked trace and reset actions against all Node and Chromium reports, checked case order and serial report start times, recomputed all sample sums and all 2,240 median/p95 pairs (11th and 20th sorted values), and checked the reported summaries.

Native verification checked every full workbook state, effective edit counts, reset, and disposal for 160 production/counted fixture checks across eight builds. Node production and counted each passed 970 operations and 20 lifetimes per mode, with a common oracle digest. Chromium production passed 344 DOM batches per engine and bundle, with a common DOM digest. The browser runner asserts JS fetches zero Wasm and Wasm fetches one matching module. The timing runners check initial and final snapshots around each replay. Reset work is outside the timed interval. The analysis checks saved oracle reports and artifact bindings, not a new execution of the oracles.

## Dense and sparse core ratios

Ratios divide candidate by reference within the same block. Values below 1 are faster. Each cell is forward median/p95, then reverse median/p95. Automatic comparisons hold typed fixed. Typed comparisons hold scalar fixed. No samples are removed or pooled.

### Dense

| Target | Rows | Fusion | Automatic/off | Automatic/int | Typed/original | Typed/automatic |
| --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 1 | 0.88/1.09; 0.87/1.10 | 0.86/0.72; 0.85/0.89 | 1.04/1.25; 1.03/1.03 | 1.01/0.82; 1.01/0.83 |
| native | 128 | 0 | 0.80/0.61; 0.80/0.88 | 0.83/0.80; 0.84/0.88 | 0.96/0.75; 0.96/0.93 | 1.01/0.99; 1.01/0.94 |
| native | 1280 | 1 | 0.38/0.38; 0.87/0.86 | 0.94/2.33; 0.83/0.71 | 0.42/0.45; 1.05/1.23 | 1.04/2.76; 1.00/1.01 |
| native | 1280 | 0 | 0.86/1.03; 0.84/0.83 | 0.83/0.68; 0.93/0.93 | 1.02/1.55; 0.98/0.99 | 0.98/1.02; 1.10/1.10 |
| node | 128 | 1 | 0.79/0.82; 0.79/0.82 | 0.86/0.79; 0.84/0.84 | 0.92/1.09; 0.93/0.95 | 1.01/1.05; 0.99/0.98 |
| node | 128 | 0 | 0.82/0.79; 0.86/0.98 | 0.91/0.83; 0.88/0.90 | 0.90/0.95; 0.96/1.21 | 1.00/1.00; 0.98/1.11 |
| node | 1280 | 1 | 0.88/0.93; 0.87/0.83 | 0.91/0.94; 0.88/0.88 | 0.99/0.98; 1.00/1.01 | 1.03/0.99; 1.02/1.06 |
| node | 1280 | 0 | 0.91/0.89; 0.91/0.93 | 0.89/0.89; 0.93/0.92 | 1.02/1.01; 0.97/0.97 | 0.99/1.01; 0.99/0.96 |
| chromium | 128 | 1 | 0.78/0.80; 0.86/0.90 | 0.84/0.84; 0.94/1.03 | 0.91/0.95; 0.96/0.95 | 0.98/1.00; 1.05/1.09 |
| chromium | 128 | 0 | 0.84/0.96; 0.88/0.80 | 0.87/0.84; 0.87/0.91 | 0.97/0.97; 1.05/0.88 | 1.00/0.85; 1.04/1.00 |
| chromium | 1280 | 1 | 0.84/0.88; 0.86/0.86 | 0.92/0.97; 0.89/0.93 | 0.96/0.93; 0.97/0.93 | 1.06/1.03; 1.00/1.01 |
| chromium | 1280 | 0 | 0.87/0.90; 0.88/0.88 | 0.84/0.87; 0.89/0.82 | 1.02/1.02; 0.92/0.98 | 0.98/0.98; 0.93/0.91 |

### Sparse

| Target | Rows | Fusion | Automatic/off | Automatic/int | Typed/original | Typed/automatic |
| --- | --- | --- | --- | --- | --- | --- |
| native | 128 | 1 | 1.08/1.04; 0.97/0.68 | 0.99/0.79; 1.00/0.81 | 0.98/1.08; 0.96/0.84 | 0.90/0.82; 0.99/0.99 |
| native | 128 | 0 | 1.02/0.98; 1.00/0.86 | 0.99/0.94; 1.00/0.97 | 1.02/1.02; 1.02/0.98 | 0.99/0.98; 1.02/1.10 |
| native | 1280 | 1 | 1.01/0.84; 1.03/1.08 | 0.99/0.99; 1.01/1.15 | 1.01/0.91; 0.98/0.95 | 0.99/1.07; 0.96/1.00 |
| native | 1280 | 0 | 0.90/0.93; 0.99/1.30 | 1.02/0.87; 1.03/0.99 | 0.91/0.99; 1.00/0.99 | 1.03/0.93; 1.03/0.75 |
| node | 128 | 1 | 1.04/0.96; 1.01/1.01 | 1.01/1.13; 1.02/0.89 | 1.01/0.93; 0.98/1.18 | 0.98/1.08; 0.99/1.04 |
| node | 128 | 0 | 0.94/1.04; 1.05/1.14 | 1.10/1.09; 1.07/0.98 | 0.92/1.00; 0.98/1.04 | 1.07/1.05; 1.00/0.89 |
| node | 1280 | 1 | 1.02/1.02; 1.00/0.87 | 1.04/1.31; 1.02/1.05 | 1.00/1.01; 0.98/0.93 | 1.02/1.30; 1.00/1.12 |
| node | 1280 | 0 | 1.01/1.10; 1.01/1.06 | 1.00/1.04; 0.99/1.03 | 1.02/0.98; 0.98/1.02 | 1.01/0.93; 0.96/0.98 |
| chromium | 128 | 1 | 1.05/1.08; 1.11/1.12 | 1.00/1.24; 1.05/0.96 | 1.05/1.04; 1.00/1.00 | 1.00/1.19; 0.95/0.86 |
| chromium | 128 | 0 | 1.11/1.10; 1.05/1.00 | 0.95/0.96; 0.90/0.90 | 1.05/0.93; 1.00/1.04 | 0.90/0.82; 0.86/0.93 |
| chromium | 1280 | 1 | 0.89/1.12; 1.12/0.92 | 1.00/0.88; 1.00/0.87 | 0.89/1.00; 1.06/0.88 | 1.00/0.78; 0.95/0.83 |
| chromium | 1280 | 0 | 1.12/1.04; 1.17/1.17 | 1.05/0.96; 1.06/1.10 | 1.12/1.04; 0.94/0.88 | 1.05/0.96; 0.86/0.82 |

At 1,280 rows with fusion on, absolute core milliseconds are below. Each entry is median/p95.

| Target | original-off | original-int | automatic-off | automatic-int |
| --- | --- | --- | --- | --- |
| native | 3.843/4.141; 1.620/1.722 | 1.621/1.859; 1.699/2.125 | 1.472/1.569; 1.412/1.484 | 1.530/4.324; 1.417/1.501 |
| node | 2.633/2.788; 2.796/3.061 | 2.616/2.722; 2.805/3.080 | 2.323/2.584; 2.431/2.556 | 2.385/2.560; 2.469/2.716 |
| chromium | 2.860/3.155; 2.845/3.165 | 2.755/2.940; 2.755/2.950 | 2.390/2.770; 2.450/2.720 | 2.530/2.855; 2.445/2.735 |

The first block's large-dense native original-off median of 3.843 ms is anomalous: reverse is 1.620 ms and the other fused mode medians are 1.412 to 1.699 ms. All 21 forward original-off samples lie between 3.220 and 4.199 ms, not a single outlier. Forward automatic-int also has a 4.324 ms p95, with four late samples above 4 ms. The cause is unverified. Keep the forward ratios (0.38 automatic-off, 0.42 typed/original) in the data, but do not interpret them as a 62% optimization or a large typed-only benefit. Reverse automatic-off is 0.87 and automatic-int is 0.83. The unfused native comparisons are 0.83 to 0.93 at large size.

Five of 48 dense core p95 comparisons are adverse: native small fused automatic-off forward and reverse (1.09 and 1.10), native large fused forward automatic-int (2.33), native large unfused forward automatic-off (1.03), and Chromium small fused reverse automatic-int (1.03). All Node core p95 ratios are below 1. In large fused dense total time, the automatic ratios are 0.87 to 0.91 in Node and 0.83 to 0.93 in Chromium. Small fused dense total ratios are 0.79 to 0.86 in Node and 0.79 to 1.02 in Chromium; the adverse Chromium reverse automatic-int total p95 is 1.09. Core improvement does not guarantee total or tail improvement.

The typed effect on large dense core time is generally near 1, apart from the anomalous native comparison. The small-dense Node original typed medians are 0.90 to 0.96, but original typed p95 ratios reach 1.21. With automatic specialization, typed Node small-dense ratios are 0.98 to 1.01. Typed and scalar effects overlap; do not add their independently measured savings. Fusion on and off both show dense gains, and the measured fusion interaction varies. [fusion.csv](stats/fusion.csv) gives the within-order ratio of the scalar or typed ratio with fusion on to that ratio with fusion off. In large dense core, automatic-off interaction ratios are 0.44/1.04 native (forward anomalous), 0.97/0.95 Node and 0.96/0.98 Chromium. There is no consistent additional multiplier to apply.

## Other controls

Observed core ratios across both run orders, fusion states and fixed typed/scalar settings. The sparse rows include the same comparisons listed above. These are observed extrema, not confidence intervals.

| Target | Rows | Scenario | Automatic median | Automatic p95 | Typed median | Typed p95 |
| --- | --- | --- | --- | --- | --- | --- |
| native | 128 | sparse | 0.97 to 1.08 | 0.68 to 1.04 | 0.90 to 1.02 | 0.82 to 1.10 |
| native | 128 | switch | 0.81 to 1.24 | 0.77 to 1.11 | 0.81 to 1.25 | 0.86 to 1.32 |
| native | 128 | churn | 0.91 to 1.39 | 0.91 to 1.74 | 0.82 to 1.51 | 0.81 to 1.51 |
| native | 128 | diamond | 0.92 to 1.33 | 0.86 to 1.30 | 0.90 to 1.34 | 0.90 to 1.32 |
| native | 1280 | sparse | 0.90 to 1.03 | 0.84 to 1.30 | 0.91 to 1.03 | 0.75 to 1.07 |
| native | 1280 | switch | 0.96 to 1.02 | 0.89 to 1.16 | 0.96 to 1.05 | 0.89 to 1.17 |
| native | 1280 | churn | 0.85 to 1.03 | 0.67 to 1.20 | 0.86 to 1.06 | 0.76 to 1.42 |
| native | 1280 | diamond | 0.86 to 1.05 | 0.80 to 1.10 | 0.88 to 1.06 | 0.90 to 1.54 |
| node | 128 | sparse | 0.94 to 1.10 | 0.89 to 1.14 | 0.92 to 1.07 | 0.89 to 1.18 |
| node | 128 | switch | 0.93 to 1.05 | 0.85 to 1.15 | 0.93 to 1.04 | 0.90 to 1.31 |
| node | 128 | churn | 1.01 to 1.06 | 0.88 to 1.31 | 0.95 to 1.01 | 0.77 to 1.13 |
| node | 128 | diamond | 0.97 to 1.03 | 0.88 to 1.21 | 0.96 to 1.01 | 0.72 to 1.20 |
| node | 1280 | sparse | 0.99 to 1.04 | 0.87 to 1.31 | 0.96 to 1.02 | 0.93 to 1.30 |
| node | 1280 | switch | 0.97 to 1.04 | 0.95 to 1.07 | 0.98 to 1.02 | 0.96 to 1.02 |
| node | 1280 | churn | 0.99 to 1.02 | 0.82 to 1.21 | 0.95 to 1.00 | 0.82 to 1.21 |
| node | 1280 | diamond | 0.98 to 1.03 | 0.91 to 1.14 | 0.94 to 1.01 | 0.85 to 1.15 |
| chromium | 128 | sparse | 0.90 to 1.11 | 0.90 to 1.24 | 0.86 to 1.05 | 0.82 to 1.19 |
| chromium | 128 | switch | 0.88 to 1.00 | 0.77 to 1.25 | 0.82 to 1.13 | 0.90 to 1.14 |
| chromium | 128 | churn | 0.85 to 1.17 | 0.79 to 1.25 | 0.86 to 1.18 | 0.79 to 1.19 |
| chromium | 128 | diamond | 0.89 to 1.18 | 0.85 to 1.18 | 0.90 to 1.25 | 0.85 to 1.18 |
| chromium | 1280 | sparse | 0.89 to 1.17 | 0.87 to 1.17 | 0.86 to 1.12 | 0.78 to 1.04 |
| chromium | 1280 | switch | 0.88 to 1.14 | 0.95 to 1.24 | 0.88 to 1.14 | 0.83 to 1.29 |
| chromium | 1280 | churn | 0.93 to 1.17 | 0.84 to 1.12 | 0.93 to 1.17 | 0.94 to 1.19 |
| chromium | 1280 | diamond | 0.95 to 1.06 | 0.81 to 1.13 | 0.90 to 1.11 | 0.85 to 1.27 |

Sparse median core trace times are 0.031 to 0.036 ms native, 0.068 to 0.082 ms Node and 0.095 to 0.110 ms Chromium at 128 rows; at 1,280 rows they are 0.035 to 0.044, 0.065 to 0.071 and 0.085 to 0.105 ms, respectively. Chromium timer steps of about 0.005 ms are substantial at these scales.

Adverse examples include:

- Native small fused reverse churn automatic-off has median/p95 ratios of 1.39/1.74. Original-int/original-off is also 1.51/1.51. Small fused reverse diamond automatic-int is 1.33/1.30. Large unfused reverse sparse automatic-off p95 is 1.30.
- Node small unfused forward sparse automatic-int has median ratio 1.10; reverse is 1.07. Small churn automatic core medians are all above 1 (1.01 to 1.06). Large fused forward sparse automatic-int core p95 is 1.31. Small unfused forward churn automatic-off core p95 is 1.31. Large unfused forward switch automatic-int total median is 1.12; small unfused forward churn automatic-off total p95 is 1.21.
- Chromium large unfused sparse automatic-off medians are 1.12 and 1.17. Small fused forward diamond automatic-int and small unfused reverse diamond automatic-off are both 1.18. Small fused forward sparse automatic-int total p95 is 1.93, with median ratio 1.03. Large unfused reverse sparse automatic-off total median/p95 ratios are 1.17/1.29.
- JS-only control itself varies despite identical sources. Across non-dense browser cases, JS control medians reach 2.00 in core and 1.22 in total. JS p95 reaches 1.83 in core and 1.55 in total. Timing variation in JS cannot be attributed to scalar code.

The [automatic count experiment](../README.md) found unchanged event allocations and RC counts for all four control scenarios. It did find one fewer setup PAP per row. Unchanged event counts do not imply identical latency. Layout, compiler code generation, run order, timer resolution and system noise are possible contributors; the data do not identify the cause or prove no slowdown. All adverse values, including bridge and outer timing, are retained in [ratios.csv](stats/ratios.csv).

## Matched JavaScript gap

Wasm/JS median ratios below are forward/reverse. Each column lists all four modes in this order: original-off; original-int; automatic-off; automatic-int. Node uses the JS engine from the same block. Chromium uses each bundle's paired JS page, not a different bundle's JS timing.

| Target | Rows | Scenario | Fusion | Core ratios (four modes) | Total ratios (four modes) |
| --- | --- | --- | --- | --- | --- |
| node | 128 | dense | 1 | 7.77/7.63; 7.16/7.10; 6.10/6.02; 6.16/5.93 | 6.67/6.69; 6.16/6.25; 5.23/5.32; 5.32/5.24 |
| node | 128 | dense | 0 | 8.89/9.03; 7.98/8.68; 7.26/7.72; 7.28/7.61 | 7.61/7.10; 6.76/7.04; 6.18/6.18; 6.19/6.00 |
| node | 128 | sparse | 1 | 7.03/7.31; 7.14/7.20; 7.35/7.39; 7.23/7.35 | 3.59/3.81; 3.65/3.71; 3.77/3.78; 3.70/3.95 |
| node | 128 | sparse | 0 | 8.26/6.25; 7.59/6.16; 7.78/6.59; 8.32/6.59 | 4.02/3.22; 3.76/2.88; 3.87/3.18; 4.03/3.20 |
| node | 1280 | dense | 1 | 10.37/10.64; 10.30/10.67; 9.15/9.25; 9.39/9.40 | 10.28/10.56; 10.21/10.59; 9.07/9.18; 9.32/9.33 |
| node | 1280 | dense | 0 | 10.76/12.08; 10.99/11.77; 9.82/11.02; 9.76/10.90 | 10.67/11.98; 10.92/11.67; 9.74/10.93; 9.69/10.81 |
| node | 1280 | sparse | 1 | 6.88/7.02; 6.87/6.90; 6.99/7.05; 7.16/7.02 | 4.00/4.12; 4.09/4.09; 4.07/4.11; 4.25/4.23 |
| node | 1280 | sparse | 0 | 7.19/7.51; 7.35/7.37; 7.28/7.58; 7.38/7.31 | 4.06/4.26; 4.25/4.30; 4.20/4.41; 4.31/4.30 |
| chromium | 128 | dense | 1 | 6.75/8.33; 6.13/6.86; 6.00/6.14; 5.86/5.63 | 3.43/3.14; 2.83/2.91; 2.71/2.76; 2.76/2.60 |
| chromium | 128 | dense | 0 | 7.75/8.43; 10.00/10.33; 7.43/7.43; 7.43/7.71 | 3.50/3.67; 3.80/3.81; 3.19/3.24; 3.29/3.04 |
| chromium | 128 | sparse | 1 | 4.75/6.33; 5.00/4.75; 6.67/7.00; 5.00/5.00 | 1.89/2.19; 2.12/2.12; 2.27/2.13; 2.19/2.19 |
| chromium | 128 | sparse | 0 | 6.33/7.00; 5.00/5.25; 5.25/5.50; 6.33/6.33 | 2.13/2.06; 2.19/2.31; 2.06/2.12; 1.94/1.94 |
| chromium | 1280 | dense | 1 | 19.72/19.62; 18.37/18.37; 17.07/16.33; 16.32/16.30 | 14.10/13.63; 13.19/12.91; 12.02/10.77; 11.21/11.24 |
| chromium | 1280 | dense | 0 | 20.78/24.18; 21.84/20.83; 20.64/21.96; 19.62/18.47 | 14.29/16.52; 15.84/14.93; 14.17/15.30; 13.95/13.28 |
| chromium | 1280 | sparse | 1 | 4.75/5.67; 4.25/6.00; 5.67/4.75; 5.67/6.00 | 2.14/2.14; 2.00/1.93; 2.14/2.13; 2.21/2.07 |
| chromium | 1280 | sparse | 0 | 5.67/6.00; 6.33/5.67; 6.33/4.20; 6.67/6.00 | 2.29/1.87; 2.29/2.21; 2.07/2.19; 2.13/2.29 |

At 1,280 rows with fusion on, automatic-off remains 9.15/9.25 times Node JS core and 17.07/16.33 times Chromium JS core. Matched total gaps are 9.07/9.18 and 12.02/10.77. Automatic-int is 9.39/9.40 times Node JS core and 16.32/16.30 times Chromium JS core. The optimization closes only part of the gap. Sparse has no consistent speed improvement. The full-precision median and p95 ratios, including both original modes, are in the CSV.

## Comparison with the source clone

The previous [source-clone campaign](../../results/README.md) used the same fixtures, JS frontend and scalar-off generated C, but a source patch and the previous compiler. Both campaigns have four separate serial blocks. The following ranges describe matched dense core medians across typed settings and both orders; they do not pool raw timings.

| Target | Rows | Fusion | Automatic | Source clone |
| --- | --- | --- | --- | --- |
| native | 128 | 1 | 0.85 to 0.88 | 0.83 to 0.90 |
| native | 128 | 0 | 0.80 to 0.84 | 0.83 to 0.89 |
| native | 1280 | 1 | 0.38 to 0.94 | 0.84 to 0.92 |
| native | 1280 | 0 | 0.83 to 0.93 | 0.82 to 0.86 |
| node | 128 | 1 | 0.79 to 0.86 | 0.78 to 0.87 |
| node | 128 | 0 | 0.82 to 0.91 | 0.81 to 0.90 |
| node | 1280 | 1 | 0.87 to 0.91 | 0.85 to 0.90 |
| node | 1280 | 0 | 0.89 to 0.93 | 0.88 to 0.93 |
| chromium | 128 | 1 | 0.78 to 0.94 | 0.74 to 0.83 |
| chromium | 128 | 0 | 0.84 to 0.88 | 0.88 to 0.98 |
| chromium | 1280 | 1 | 0.84 to 0.92 | 0.82 to 0.86 |
| chromium | 1280 | 0 | 0.84 to 0.89 | 0.81 to 0.90 |

The anomalous native forward original-off makes the automatic fused range appear wider. Its reverse automatic ratios (0.87 off and 0.83 int) are close to the prior clone's reverse ratios (0.84 and 0.86). Node and Chromium gains also have the same direction in both campaigns, with different magnitudes. Large fused dense clone-off previously had core Wasm/JS ratios 8.9/9.1 in Node and 16.1/16.3 in Chromium. The automatic specialization reproduces much of the source-clone speed improvement on the unchanged source, not the exact times. Neither campaign reaches JS parity. Both campaigns have mixed sparse control ratios. At 1,280 rows, automatic versus original median ranges are 0.90 to 1.03 native, 0.99 to 1.04 Node and 0.89 to 1.17 Chromium. The prior clone ranges are 0.95 to 1.03, 0.96 to 1.03 and 0.89 to 1.11, respectively. At 128 rows the corresponding automatic ranges are 0.97 to 1.08, 0.94 to 1.10 and 0.90 to 1.11; clone ranges are 0.81 to 1.01, 0.94 to 1.02 and 0.90 to 1.18.

The [count data](../README.md) agree across automatic and clone modes for all setup and event counts. At 1,280 rows with fusion on, automatic removes 66,560 actual RC writes from 266,409 and 1,280 setup callback PAPs. Event allocations remain at 66,599. This measured count reduction is distinct from elapsed measurements. The retained escaping continuation objects and other remaining runtime work are not eliminated by specialization.

## Reproduce analysis

[raw.tar.gz](raw.tar.gz) preserves all 24 exact timing JSON reports, the run log, compiler pins, production and counted native binaries, fixture bytes, verification reports and input manifests and their members. [raw.sha256](raw.sha256) hashes every member. The separately retained [browser archive](../browser/evidence.tar.gz) contains the browser bundle bytes and manifests. No raw report was rewritten. The source-clone evidence was read only.

From the repository root, reproduce the analysis without building or running any artifact:

```bash
set -euo pipefail
R=$(realpath experiments/scalar-continuations/automatic/results)
T=$(mktemp -d /tmp/rizzo-automatic-analysis.XXXXXX)
mkdir "$T/raw" "$T/browser"
(cd "$R" && sha256sum -c SHA256SUMS)
tar xzf "$R/raw.tar.gz" -C "$T/raw"
tar xzf "$R/../browser/evidence.tar.gz" -C "$T/browser"
(cd "$T/raw" && sha256sum -c "$R/raw.sha256")
(cd "$T/browser" && sha256sum -c "$R/../browser/evidence.sha256")
python3 "$R/analyze.py" "$T/raw" "$T/browser" "$T/recomputed"
diff -r "$R/stats" "$T/recomputed"
rm -rf "$T"
```

[verification.log](verification.log) records the live scratch and archive checks. [stats.csv](stats/stats.csv) has 2,240 recomputed median/p95 pairs, [ratios.csv](stats/ratios.csv) has 3,560 comparisons, [fusion.csv](stats/fusion.csv) has 1,440 fusion and interaction pairs, and [prior.csv](stats/prior.csv) joins 2,000 automatic and historical source-clone ratio pairs by matching design cell. [artifacts.csv](stats/artifacts.csv) records the artifact bindings and [orders.csv](stats/orders.csv) records the case sequence, actions and reset batches. The analysis checks the pinned runner hashes against repository sources; use the matching revision if those change.

For a new separately approved quiet window, use a fresh output path and the original scratch pin, dependencies and toolchain. The following replays the exact timing design but yields new observations:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed SHEET_SAMPLES=21
S=/tmp/rizzo-scalar-automatic.gWXlg0
R=experiments/scalar-continuations/automatic
out="$S/automatic-comparison-$(date +%s)"
"$R/timing-matrix.sh" "$S" "$out" > "$out.log" 2>&1
```

No builds or new timings were run during this analysis.

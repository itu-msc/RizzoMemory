# Final serial production DOM timing

Only the two final serial production browser blocks enter this analysis. The
window was 2026-12-03 06:03:22 to 06:04:05 CET. No native, Node, held-out,
gate, earlier browser timing, or phase instrumentation samples enter the ratios.

The ready4 B prototype preserves the dense improvement and reduces core time
relative to original retention in all four dense comparisons. It does not
establish non-dense latency non-regression. Scan B has mixed dense results
relative to original retention and frequent adverse non-dense results.
Neither scheduler reaches the paired JS core or outer latency.

## Method and verification

The forward mode order was product-scan, ready-f1-t0, ready-f1-t1, ready-f1-b,
scan-f1-t0, scan-f1-t1, scan-f1-b. The reverse block ran the exact opposite
order. All 14 report starts are strictly ordered within the logged boundaries.
The runner executes the modes serially and rotates JS/Wasm order by case and
replay. The raw reports do not store individual engine execution timestamps.

Each report has ten cases, 128 and 1,280 rows, and the dense, sparse, switch,
churn and diamond scenarios in that order. Each engine has three preconditions
and 21 retained warm replays per case. The 5,880 warm replays contain 202,272
batch timings. The runner also performed 840 precondition replays; their
individual timings are not archived. The runner checks initial and final
visible snapshots on every replay, checks for page errors, and asserts zero
Wasm fetches on JS and one exact production Wasm fetch on Wasm. The snapshots
are assertions in the pinned runner, not raw sample fields.

The offline checker independently decodes the ten earlier native oracle
fixtures, confirms their hashes against both native verification reports and
reconstructs the reset actions. All 140 case entries match the fixture traces
and resets exactly. The checker verifies the separate DOM oracle digests
and batch counts, 344 batches per engine in each of seven timed bundles, for
4,816 previously verified batches. The window log records both successful
checks of all nine registered bundles, including two A bundles excluded from
timing. The Node production and counted oracle records for the timed modes
also match their registered artifact digests.

The exact production Wasm, loader and HTML hashes for all 14 reports match
the archived bundle files and manifests. The fetched Wasm hash matches its
DOM verification report and its bundled dist asset. Both B artifacts match
the feasibility archive. All five controls match the previous automatic
retention build and browser archive, including the exact product-scan
bundle. The paired JS engine source hash is identical in every mode.
The checker verifies all members of the referenced evidence archives.
No new execution of the artifacts is required.

For each sample, core and bridge are sums of the per-batch timings; total
equals their sum. Outer is the separate page-side elapsed timer around the
synchronous replay. All samples and reported summaries pass independent
arithmetic checks. Median is the 11th sorted warm sample and nearest-rank
p95 is the 20th. Ratios divide the candidate statistic by the matching
reference statistic, within the same order, size and scenario. B/paired JS
uses the JS page in B's own report. B/product-scan is the cumulative
comparison with the exact previous product-scan artifact remeasured in
this window, rather than a historical elapsed time. Ratios below 1 favor B.
No blocks are pooled and no outliers are removed.

The browser clock has roughly 0.005 ms granularity in these reports. Small
absolute core and bridge sums can give large ratio changes. Some ratios
above 1 differ by only floating-point representation of equal clock
increments. The counts below use strict unrounded ratios; grouped.csv
also records counts above 1.01 as a descriptive sensitivity check, not a
statistical significance threshold.

## Large dense ratios

Each cell is median / p95. T1 is original retention, T0 is fusion without
retention, and product is the pinned product scan with neither change.

| Scheduler | Order | Metric | B/T1 | B/T0 | B/product | B/paired JS |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| ready | forward | core | 0.951 / 0.940 | 0.557 / 0.579 | 0.461 / 0.494 | 9.786 / 9.176 |
| ready | forward | bridge | 1.118 / 1.043 | 1.187 / 0.923 | 1.000 / 1.043 | 1.357 / 1.412 |
| ready | forward | outer | 0.961 / 0.974 | 0.577 / 0.590 | 0.474 / 0.521 | 6.952 / 6.608 |
| ready | reverse | core | 0.925 / 0.809 | 0.506 / 0.500 | 0.408 / 0.422 | 8.323 / 7.784 |
| ready | reverse | bridge | 1.118 / 0.880 | 1.000 / 0.917 | 1.000 / 0.917 | 1.357 / 1.222 |
| ready | reverse | outer | 0.926 / 0.820 | 0.522 / 0.518 | 0.423 / 0.440 | 6.000 / 5.741 |
| scan | forward | core | 1.012 / 0.983 | 0.582 / 0.600 | 0.440 / 0.461 | 8.188 / 7.865 |
| scan | forward | bridge | 1.176 / 1.100 | 0.952 / 0.880 | 1.053 / 0.957 | 1.538 / 1.375 |
| scan | forward | outer | 1.022 / 0.990 | 0.595 / 0.618 | 0.456 / 0.482 | 6.690 / 5.887 |
| scan | reverse | core | 0.996 / 1.017 | 0.534 / 0.598 | 0.397 / 0.450 | 8.097 / 8.297 |
| scan | reverse | bridge | 0.944 / 1.364 | 0.850 / 1.304 | 0.895 / 1.250 | 1.308 / 1.579 |
| scan | reverse | outer | 0.996 / 1.063 | 0.548 / 0.632 | 0.413 / 0.478 | 6.000 / 5.525 |

Ready B large dense core medians are 1.370 and 1.290 ms in forward and
reverse order, compared with product-scan at 2.975 and 3.165 ms. Scan B
core medians are 1.310 and 1.255 ms. Ready B improves large dense core
by 4.9% and 7.5% versus T1, and by 53.9% and 59.2% versus product-scan.
The large dense outer median is still 6.95 and 6.00 times paired JS.
Scan B's large dense core median is 1.2% slower than T1 forward and
0.4% faster reverse, with reverse p95 1.7% slower.

Across both sizes and both orders, all four ready B dense core and outer
median/p95 pairs improve versus T1. Ready B bridge medians worsen in all
four. Scan B worsens three of four dense core medians and one p95 versus
T1. Both schedulers improve all four dense core and outer median/p95
comparisons versus T0 and product-scan.

## Non-dense adverse comparisons

Each cell counts ratios strictly above 1 for median / p95, out of 16
matching comparisons per statistic. The full ranges for both dense
and non-dense comparisons are in grouped.csv. No adverse results are dropped.

| Scheduler | Metric | B/T1 | B/T0 | B/product | B/paired JS |
| --- | --- | ---: | ---: | ---: | ---: |
| ready | core | 2 / 4 | 8 / 7 | 0 / 0 | 16 / 16 |
| ready | bridge | 8 / 6 | 7 / 5 | 3 / 5 | 12 / 14 |
| ready | outer | 3 / 5 | 7 / 5 | 0 / 0 | 16 / 16 |
| scan | core | 11 / 9 | 11 / 8 | 12 / 10 | 16 / 16 |
| scan | bridge | 9 / 11 | 7 / 8 | 5 / 7 | 16 / 15 |
| scan | outer | 11 / 8 | 9 / 8 | 12 / 10 | 16 / 16 |

Ready B reduces non-dense core and outer time versus product-scan in
all 16 matched median and p95 comparisons, consistent with a large
cumulative scheduler benefit. The incremental B change is less
consistent. Ready B/T0 non-dense core median ratios span 0.857 to
1.167 and p95 ratios span 0.760 to 1.389. The largest core p95 regression
is the forward 1,280-row switch case, at 1.389 times T0. Ready B/T1
has a reverse 1,280-row churn core median ratio of 1.083 and outer
median ratio of 1.136. The reverse 128-row sparse p95 ratios versus
T1 are 1.207 for core and 1.203 for outer.

Scan B/T0 worsens 11 of 16 non-dense core medians, including floating-point
near ties; six exceed 1.01. The scan B/product-scan non-dense core median
ratios range from 0.974 to 1.120 and the outer median ratios range from
0.946 to 1.133. The forward 128-row churn case accounts for the upper
ends of those ranges. Scan B is not an across-workload replacement for
product-scan on this evidence.

All non-dense core and outer Wasm median and p95 observations for both
B modes are slower than their paired JS observations. Ready B non-dense
core median ratios to JS range from 4.000 to 14.000 and outer median
ratios range from 1.429 to 3.000. These observations include browser
bridge costs in outer but do not measure user-perceived end-to-end
interaction latency. Two order blocks do not establish confidence
intervals or prove that any residual cost has a specific mechanism.

## Offline reproduction

From this directory, with Python 3 and the repository's earlier evidence
archives intact:

```bash
sha256sum -c archive.sha256
python3 analyze.py "$(mktemp -d)/stats"
```

The analyzer reads the raw archive directly, verifies all 17 original
member hashes, and checks the four preceding evidence archives. It neither
extracts nor executes a program under test. The checked outputs are:

- [raw.tar.gz](raw.tar.gz), exact compressed raw reports, both mode lists
  and the window log.
- [raw.sha256](raw.sha256), original file hashes, and
  [archive.sha256](archive.sha256), compressed archive hash.
- [archive-check.log](archive-check.log), extraction checksum verification.
- [analysis.log](analysis.log), offline validation result.
- [stats.csv](stats/stats.csv), all 1,120 median/p95 pairs in milliseconds.
- [ratios.csv](stats/ratios.csv), all 640 matched median/p95 ratio pairs,
  including total as well as core, bridge and outer.
- [adverse.csv](stats/adverse.csv), every pair with median or p95 above 1.
- [grouped.csv](stats/grouped.csv), case counts, ranges and adverse counts.
- [artifacts.csv](stats/artifacts.csv), report order, starts and exact
  artifact hashes.
- [traces.csv](stats/traces.csv), fixture hashes, action and reset counts.
- [oracles.csv](stats/oracles.csv), separate DOM oracle checks.

No build, benchmark execution, or product change was made for this analysis.

# Guard timing results

The original retention guard adds measurable work on zero-hit traces in Node. The same-binary gate-on/off core median ratio is 1.0340 in fresh modules and 1.0371 in reused modules. Variant B reduces the ready4 fused regression and improves dense timing, but it does not remove the regression across the non-dense controls. Gate-off is generally faster than the separately compiled tail-off binary, so the original compiled on/off comparison does not isolate the failed guard cost.

## Evidence and checks

[raw-timing.tar.gz](raw-timing.tar.gz) preserves the exact eight JSON timing reports, both timing logs, the retry SHA256SUMS and the empty aborted gate directory. [raw-timing.sha256](raw-timing.sha256) records all 11 file hashes. [archive.sha256](archive.sha256) pins the compressed archive. The source was `/tmp/rizzo-tail-overhead-timing.yf7Hfq`. No new benchmarks or builds ran during this analysis.

Run `python3 analyze.py --output-dir "$(mktemp -d)/analysis"` in this directory to verify the archived reports and recompute the CSV in a fresh directory. The retained outputs are [ratios.csv](ratios.csv) and [analysis.log](analysis.log). The CSV has 4,040 individual ratios with both absolute measurements in milliseconds. It includes native core, Node core/bridge/total/outer, both orders, both sizes, all five workloads and all matched comparisons. Ratios below 1 favor the numerator. Median means the 11th of 21 warm replays and p95 the 20th. Aggregate figures below are medians of individual ratios, not ratios of pooled replay times. There are four dense and 16 non-dense matched ratios per comparison.

The audit checked:

- All raw file hashes and the four original gate retry hashes.
- 22 native and 44 Wasm/loader artifact hashes for the 11 feasibility modes, plus exact native verification report hashes. The archived Node production oracle digest is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e` for all 12 engines, 970 events over 20 lifetimes each.
- The gate manifest, production and counted Wasm/loader hashes, exact decompressed verification hash, per-case oracle digest equality across both lifecycle policies and build types, 24 replays in each verification lifetime, and all 2,880 verification iterations. The trace hash is `fb9a6f4b362db30af59ebb92a78280318a275beed12a9b3fee8ff657af5aa236`. Gate-off and gate-on use the same production Wasm hash `896212ed94932cd8734c03c09fb3022f0128402557d9fc9c20d2a44dde8c5a08`. Compiled tail-off uses `147d2655e49e1f6f424badc5343023c4f8de28c63eab403f160bbf8541319c4b`, identical to the feasibility control.
- The actual scratch fixture and frontend file hashes, production artifacts and native verification report hashes agree with the recorded hashes. See [scratch-check.log](scratch-check.log). These checks used the existing scratch files and did not modify them.
- All reports have 21 warm samples per engine/case after three preconditions. All batch counts, sample sums, native disposal flags, supplied feasibility summaries, case identities and available orders agree. The gate timing plans are identical to the feasibility Node traces and reset actions. Native has 4,620 timed replay samples, feasibility Node has 5,040, and gate Node has 2,520. There are no cold samples.
- Native checks effective actions and full initial/final cells in each timing replay. Node feasibility checks visible initial/final cells each replay. Gate checks visible initial/final cells each replay and full initial/final cells at lifetime boundaries, plus disposal. Independent untimed verification checks every full workbook after every batch; these checks do not imply a full-cell assertion after each timed batch.

The native process order rotates per fixture, with the mode list reversed in the second block. Feasibility Node reuses a separate module per Wasm variant across cases; engine order rotates by case and replay index. The reverse block reverses the Wasm list, leaving JS first in the base list. Gate blocks ran in forward fresh, forward reused, reverse reused, reverse fresh order, with the three engine modes rotated per case and replay. All runs keep case order fixed: 128 rows, then 1,280 rows, with dense, sparse, switch, churn and diamond in each size. Fresh modules therefore remove prior workbook lifetimes for a module, but not all process-level history. The feasibility and gate runners also differ in the number of competing module instances. Compare within matched blocks first.

The timing window log starts at 05:57:39 CET and records the feasibility completion and initial gate assertion at 05:57:53. The retry starts at 05:58:06. The retry log ends at 05:59:29 after the subsequent held-out work, which is outside this archive. Kernel load averages were 0.32/0.38/0.45 at the initial start and 0.60/0.44/0.47 at the retry header. These logs do not prove CPU isolation. The feasibility forward/reverse variation and 21-replay p95 estimates warrant caution for small differences.

## Feasibility: original guard and A/B

The notation follows the [feasibility report](../../feasibility/README.md): A rejects non-Tail root arguments earlier; B shares root inspection and dispatch with Delay fusion. B exists only with fusion enabled. All dense core median and p95 comparisons against tail-off improve across both orders, sizes, targets and available variants: 64/64 comparisons for each statistic. The non-dense traces have zero retention hits and exact matching count records.

Each cell below gives the median of core median ratios / the median of core p95 ratios. The last column counts non-dense core median ratios greater than 1, out of 16.

| Target and mode | Dense vs off | Non-dense vs off | Non-dense medians >1 |
|---|---:|---:|---:|
| Native ready fused original | 0.5067 / 0.4646 | 1.0310 / 0.9965 | 13 |
| Native ready fused A | 0.4739 / 0.4673 | 1.0131 / 0.9743 | 11 |
| Native ready fused B | 0.4686 / 0.5029 | 1.0197 / 0.9686 | 11 |
| Native ready unfused original | 0.4373 / 0.4543 | 1.0144 / 1.0001 | 12 |
| Native ready unfused A | 0.4265 / 0.3920 | 1.0150 / 1.0176 | 12 |
| Native scan fused original | 0.5631 / 0.5658 | 1.0047 / 0.9963 | 10 |
| Native scan fused A | 0.5502 / 0.5657 | 1.0037 / 0.9899 | 11 |
| Native scan fused B | 0.5512 / 0.5475 | 1.0178 / 1.0410 | 13 |
| Node ready fused original | 0.5951 / 0.5676 | 1.0500 / 1.0353 | 16 |
| Node ready fused A | 0.5901 / 0.5886 | 1.0276 / 1.0241 | 14 |
| Node ready fused B | 0.5380 / 0.5367 | 1.0172 / 1.0092 | 11 |
| Node ready unfused original | 0.4802 / 0.4980 | 1.0457 / 1.0335 | 14 |
| Node ready unfused A | 0.4880 / 0.4992 | 1.0404 / 1.0188 | 16 |
| Node scan fused original | 0.5490 / 0.5695 | 1.0140 / 1.0043 | 10 |
| Node scan fused A | 0.5561 / 0.5609 | 1.0191 / 1.0013 | 12 |
| Node scan fused B | 0.5304 / 0.5276 | 0.9959 / 1.0013 | 6 |

The same comparison against original tail-on:

| Target and mode | Dense vs on | Non-dense vs on | Non-dense medians >1 |
|---|---:|---:|---:|
| Native ready fused A | 0.9859 / 1.0041 | 0.9724 / 0.9524 | 6 |
| Native ready fused B | 0.9765 / 0.9454 | 0.9905 / 0.9907 | 7 |
| Native ready unfused A | 0.9873 / 0.8484 | 1.0033 / 1.0363 | 8 |
| Native scan fused A | 0.9751 / 0.9718 | 1.0017 / 1.0020 | 9 |
| Native scan fused B | 0.9725 / 0.9645 | 1.0110 / 1.0275 | 14 |
| Node ready fused A | 0.9979 / 1.0117 | 0.9804 / 0.9738 | 3 |
| Node ready fused B | 0.9290 / 0.9246 | 0.9592 / 0.9490 | 4 |
| Node ready unfused A | 1.0220 / 1.0009 | 0.9931 / 0.9970 | 7 |
| Node scan fused A | 1.0100 / 1.0037 | 1.0000 / 0.9932 | 8 |
| Node scan fused B | 0.9662 / 0.9270 | 0.9772 / 0.9804 | 2 |

B improves all four ready fused and scan fused dense Node medians and p95 values against original tail-on. For ready fused non-dense Node, B improves 12/16 medians against original tail-on, but 11/16 still exceed tail-off. All eight reverse-order medians exceed tail-off, versus three in the forward block. B's non-dense ratio range against tail-off is 0.9139 to 1.0958. A is a smaller change and gives less consistent improvement. In Node ready fused non-dense, total median ratios against off are 1.0528 original, 1.0254 A and 1.0193 B. B's outer median ratio is 1.0046. The p95 and bridge/outer results are variable. Native does not show a consistent B improvement across schedulers; scan B worsens 14/16 non-dense medians versus original on.

## Same-binary gate

| Lifecycle and comparison | Dense median / p95 | Non-dense median / p95 | Non-dense median >1 | Non-dense p95 >1 |
|---|---:|---:|---:|---:|
| Fresh gate-on / gate-off | 0.5588 / 0.6164 | 1.0340 / 1.0034 | 13/16 | 8/16 |
| Reused gate-on / gate-off | 0.5630 / 0.5939 | 1.0371 / 1.0461 | 16/16 | 11/16 |
| Fresh gate-off / compiled off | 0.9811 / 0.9846 | 0.9622 / 0.9593 | 3/16 | 6/16 |
| Reused gate-off / compiled off | 0.9929 / 1.0136 | 0.9683 / 0.9068 | 1/16 | 4/16 |
| Fresh gate-on / compiled off | 0.5567 / 0.5950 | 1.0069 / 1.0069 | 10/16 | 9/16 |
| Reused gate-on / compiled off | 0.5380 / 0.5732 | 1.0132 / 0.9639 | 9/16 | 6/16 |

Fresh gate-on/off non-dense median ratios range from 0.9624 to 1.0895, reused from 1.0071 to 1.1066. Gate-on/off total median ratios are 1.0288 fresh and 1.0273 reused. All dense gate-on/off medians and p95 improve. In gate-off versus compiled off the non-dense medians are faster in 13/16 fresh and 15/16 reused cases despite the extra volatile branch.

For the *same mode* across separate processes, reused/fresh non-dense core median ratios are 0.9895 for compiled off, 0.9976 for gate-off and 0.9986 for gate-on. The corresponding p95 ratio medians are 1.0291, 0.9786 and 0.9865. There is no consistent reused-module penalty unique to gate-on. Dense reused/fresh p95 ratios exceed 1 in all four comparisons for all three modes. This is not a controlled within-process estimate of lifetime costs.

## Interpretation and limits

The [guard diagnosis](../../diagnosis/README.md) shows that all non-dense guard attempts miss the exact certificate lookup. In fusion-on modes each miss also repeats overlapping root inspection. A and B preserve counted behavior, so the reduction in ready4 Node non-dense time relative to original on supports removing redundant inspection. Same-binary gate-on/off shows a small but repeatable regression that persists without previous dense workbook lifetimes in a module. This establishes a contribution from execution of the enabled path on these fixtures, not a count of cycles consumed by any particular instruction. Both variants run separate module instances, so branch outcomes, JIT behavior and allocation history within the current lifetime are not isolated.

The original linked compiled ready fused Wasm advance body grows from 1,537 to 2,143 bytes with retention; stack reservation grows from 224 to 256 bytes. The gate patch itself changes code and adds a volatile load/branch. Its bypass control's favorable timings versus compiled tail-off show that the compile-time binary differences matter. This comparison cannot distinguish code layout, changed compiler decisions, JIT behavior and the gate instruction. It does not establish that layout alone has a favorable effect, nor permit subtracting the aggregate ratios to determine a cost per guard check.

In every gate report, capacity before setup, after setup, after replay and after disposal is 16,908,288 bytes. The counted lifecycle comparisons also have identical non-dense allocation calls and live/peak requested bytes. This argues against a linear memory growth or requested-byte-capacity explanation for the measured difference. It cannot establish equal heap addresses, allocator state, resident memory, cache behavior or JIT memory. Neither gate nor feasibility measures those directly. No native gate timings or Chromium gate timings were collected.

B merits further consideration as a structural change, not as proof that unconditional retention is free on non-dense workloads. The original compiled ready fused regression repeats in all 16 Node controls; B improves the dense cases and reduces the regression against original on, but does not consistently match compiled off. The same-binary gate supports actual failed-guard work as one contributor while showing that layout/compilation and lifetime effects cannot be collapsed into one slowdown estimate. The results do not by themselves validate an application profile selection rule.

## Aborted gate run

The first gate run exited before sampling with `ERR_ASSERTION` at original `gate-replay.mjs:159:97`. The archived timing-window log shows four expected numeric `-0` values compared with actual `0` in the JSON-loaded reset plans. JavaScript's strict deep equality distinguishes signed zero; JSON serialization does not. The initial gate directory contains no timing report.

The parent preserved [gate-replay-original.mjs](../../locality/gate-replay-original.mjs) and changed only the comparison of verified metadata/plans against `base[key]` to compare with `JSON.parse(JSON.stringify(base[key]))`. The correction normalizes the serialized comparison domain without altering generated traces, oracle, measured replay, artifact selection or output format. The original trace SHA and artifact manifest checks remain. The retry used the same manifest, trace and verification hashes and produced all four reports; their original SHA256SUMS matches the archived bytes. This was a verification serialization setup failure, not a product or timing failure. Node strict equality behavior was confirmed separately without a benchmark.

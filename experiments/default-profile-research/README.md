# General profile challenge

Base: `89195917385e35cfecf68fab9669f60cf3674eb8`, the approved local publication bundle. This branch does not incorporate the rejected batched frontier, shared dispatch or direct publication experiments. It does not change compiler/runtime source, wrapper profiles, the publication branch or any remote.

## Question

The publication recommends the lean ready wrapper for ordinary mixed interactive applications, and dense as an explicit opt-in. The raw compiler/runtime default is still scan with eager reuse, destination passing off and other performance switches off. The wrapper recommendation is not a claim that raw defaults changed.

A fair scheduler comparison must hold the compiler and other relevant optimizations fixed. Previous comparisons sometimes used a different compiler, reuse policy or Perceus setting. We ask whether the optimized scan profile obtains the same compiler gains and whether the ready index is worth its memory, code size and maintenance costs outside spreadsheet and dashboard.

## Existing evidence, not repeated

The [publication report](../research-publication/README.md) establishes the integrated ready and dense profiles, 194 native suite cases per wrapper, actual spreadsheet Node and Chromium oracles and the Todo control. It does not compare matched lean scan in that timing window.

The [earlier candidate comparison](../research-candidate/README.md) distinguishes compiler savings from scheduler work. Unique reverse lowers 99,072 RC mutations to 33,536 in the lean candidate at fixed combined runtime. Shared reverse retains 115,968 RC mutations. List-heavy eliminates 229,376 PAP allocations; these are compiler transformations, not evidence that indexing alone caused the improvement. The managed HO dense fixture removes a separate 65,536 signal allocations and 327,680 RC mutations when direct forwarding is active. Ordinary consolidated and browser application code contains no HO adapter.

The [earlier candidate scheduler comparison](../research-candidate/README.md#incremental-timing-and-decision) uses both-stores rather than the lean Perceus-off profile for the scan/ready slice. It records scan/ready core median ratios of 3.074 native and 1.781 Wasm for managed sparse, 6.796 and 2.297 for stock sparse, and 0.738 and 0.897 for stock dense. Scan has lower peak requested memory in dense dashboard and spreadsheet. These historical results establish the need for a matched lean comparison, not a current timing ranking.

The [tail replacement timing report](../tail-replacement/automatic/results/README.md) already compares scan and ready with the same scalar, fusion and retention options on the spreadsheet. At 1,280 dense rows, scan with all three options gives native core medians of 0.663/0.692 ms versus ready's 0.777/0.782, Node 1.222/1.219 versus 1.318/1.400, and Chromium 1.370/1.305 versus 1.455/1.575. These are forward/reverse serial results in an earlier window. In the sparse case, scan instead takes 2.698/2.579 ms native versus ready 0.036/0.037, and 3.888/3.876 ms Node versus 0.073/0.075. Scan can obtain the dense continuation allocation savings, but it cannot remove the cost of scanning dormant owners. Do not rerun these cases to establish that fact.

The historical [ready-block study at e11df91](../ready-blocks/bench.py) contains fixed sparse chains, clustered/scattered activation, dense seeding and structural churn. The fresh work uses the accepted runtime instead of the older ready-block implementation. This is necessary to measure the effect of deferral, singleton refresh and destination passing at the accepted endpoint.

## Matched experiment

All compiled source comparisons use the exact compiler from the accepted publication preparation at source pin `07cd28629c216d8244e5d52abdb98ba15a521766`, executable SHA-256 `2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`. Base compiler options are hybrid reuse, Perceus off, list both, typed off and scalar off. Destination passing is enabled. The dense variants turn on scalar int, Delay fusion and unique tail retention together, for either scheduler. The general ready wrapper uses scheduler 4, deferred blocks and singleton refresh. Scan is scheduler 0; indexed-only settings are inactive. The same force-included HO policy enables higher-order forwarding for ready and disables it for scan. Where HO metadata is present, separate explicit HO controls distinguish scheduler effects from forwarding effects. Do not describe auto-vs-auto as a one-flag comparison.

| Label | Scheduler | Compiler | Continuation flags | HO policy |
|---|---:|---|---|---|
| scan-base | 0 | lean | off | auto, resolves off |
| ready-base | 4 | lean | off | auto, resolves on |
| scan-dense | 0 | lean + scalar int | fusion and retention on | auto, resolves off |
| ready-dense | 4 | lean + scalar int | fusion and retention on | auto, resolves on |

The three independent new matrices use existing pure unique/shared list transformations, compiled reactive and managed-list controls, and the existing scheduler topology benchmark. They target pure computation, short active graphs, varying dormant population, clustered/scattered fanout, dependency churn and allocation-heavy callbacks. They do not replace existing programs with hand-written specialized code or repeat spreadsheet/dashboard timings. Detail and exact selected case parameters are in the individual matrix reports.

Use native and Node Wasm production binaries without operation instrumentation for elapsed measurements. Counted and sanitizer builds check exact outputs/effects and teardown and record the allocation/index work separately. Report native linked executable size, Wasm byte size and requested live/peak allocation or actual index storage where available. Requested bytes, Wasm linear-memory capacity, physical RSS and code size are distinct quantities. Setup and reaction latency must be reported separately where a driver supplies them. Pure programs have no scheduler work, so any timing difference is a layout or other secondary effect rather than avoided signal scans.

## Decision contract

Retain a general ready recommendation only within the workload class that supports it. A uniform scheduler decision would need a workload distribution that we do not have. Report the observed crossover regions rather than infer one density threshold from unlike graph shapes. Prefer consistent median and p95 findings in both serial orders; distinguish very short spans, noisy tails and adverse cases. Compare scan-base versus ready-base, scan-dense versus ready-dense, and the dense upgrade within each scheduler. Avoid averaging unlike workloads into a universal score. If scan wins small, dense or allocation-heavy cases, state when to prefer it and whether the memory/code-size cost of indexing is justified by sparse latency at larger dormant populations. If neither profile dominates, preserve the opt-in recommendation with specific qualifications.

No build or timing alters the approved branch. The protocol requires all preparation and verification workers to stop and the formal lane to confirm a quiet window before timing. The two serial orders use pinned production binaries and retain raw samples, commands, hashes, independent oracles and adverse results.

## Results of the challenge

**The evidence does not justify ready as a blanket general recommendation.** Keep it as a selectable profile for long-lived sparse graphs, especially those with a large dormant population and light active callbacks. Scan with the same lean compiler options is a defensible first measurement for small, densely active, allocation-heavy and memory-sensitive programs. Measure actual mixed workloads rather than use a general active-density threshold. Raw defaults, the existing wrappers and the approved publication branch are unchanged.

The final timing window spans 07:28:29–07:38:56 UTC on December 3, 2026. All three preparation lanes had stopped, and the formal lane confirmed the quiet window and resumed only after release. The [window log](results/window.log) records the commands, initial process snapshot, chronology and two discarded partial attempts. There is no independent continuous process-overlap trace. All measured work ran serially on CPU 4.

Topology and list each retain 21 measured samples per case and mode in each of two opposite orders. Topology samples are fresh processes with multiple timed events; list samples are repeated transformation batches in a single warmed process per mode. Reactive uses 12 adjacent scan/ready pairs per comparison, six in each order. Its samples sum step time per replay, not individual events. Do not pool these different metrics into a universal score.

The first reactive attempt stopped at Node because the default Emscripten environment does not expose the Node environment to C getenv. The corrected run injects only the timer enable into the exact loader in memory, retaining the original file and Wasm hashes. Native samples from the partial attempt and a timing smoke result are excluded. The first pure-list schedule at 2,097,152 nodes per sample was stopped for excessive expected wall duration; both final orders use 262,144 nodes across 16 complete verified batches, with the same sample/warmup counts, for every case and mode. No partial results enter any comparison. See the [reactive evidence](reactive/results/README.md) and [list evidence](lists/results/README.md).

### Topology and crossover

These are ready / scan pooled individual-event median ratios in each serial order. Below one favors ready. The full [topology report](topology/results/README.md) also gives setup, teardown, p95 and adjacent paired process-mean ratios.

| Existing topology | Native forward / reverse | Node Wasm forward / reverse |
|---|---:|---:|
| Fixed 8 active, 0 dormant | 1.299 / 1.283 | 1.108 / 1.135 |
| Fixed 8 active, 100 dormant | 0.970 / 0.970 | 0.931 / 0.888 |
| Fixed 8 active, 1,000 dormant | 0.171 / 0.171 | 0.325 / 0.321 |
| Fixed 8 active, 100,000 dormant | 0.002 / 0.002 | 0.005 / 0.005 |
| Clustered 128 active, 32,768 dormant | 0.067 / 0.068 | 0.123 / 0.124 |
| Scattered 128 active, 32,768 dormant | 0.099 / 0.100 | 0.154 / 0.148 |
| Dense 8,192 active | 1.313 / 1.319 | 1.139 / 1.135 |
| Mixed 4,096 active, 12,288 dormant | 1.526 / 1.550 | 1.194 / 1.191 |
| Rewire | 0.937 / 0.933 | 0.917 / 0.917 |
| Grow-shrink | 0.363 / 0.365 | 0.606 / 0.544 |

The fixed chain crossover is near the tested 100-dormant case for pooled medians, but its native p95 changes direction and Wasm adjacent process means are mixed there. At 1,000 dormant owners, native gains are repeatable; Wasm pooled medians are favorable but process means are less decisive. At 100,000 dormant owners ready wins every adjacent process pair in both targets and orders. Native scan visits 25,602,048 owners for 2,048 advances; ready visits 2,048 candidates. Native pooled median is 442–478 microseconds for scan and 0.81–0.82 for ready. Wasm paired process-mean speedups are about 40–43 times, substantially below the pooled median speedup. The two measurements should remain separate because the Wasm process still has warm-up and JIT effects.

Clustered and scattered have the same callback count and heap size, yet scattered ready is slower. Mixed loses despite 75% dormant owners. Density alone does not predict latency. Native grow-shrink improves median and adjacent process mean under ready, but p95 is slightly adverse in both orders. Node grow-shrink and rewire are not uniformly favorable when comparing paired process means and tails.

Ready setup exceeds scan in all measured topologies. At fixed 100,000 dormant owners ready requests 9,208,144 peak index bytes native and 5,406,944 Wasm32, compared with no index for scan. This is requested index storage, not RSS or peak total program memory. Both profiles use 88-byte signal objects in this driver. The topology native ELF is smaller with ready (61,016 versus 84,696 bytes), while the Wasm module grows from 30,378 to 43,006 bytes. Linked code size is translation-unit dependent.

### Compiled reactive applications

The [reactive report](reactive/results/README.md) gives all 50 comparisons, cumulative step-latency medians and replay p95s, paired AB/BA ratios, resources and explicit HO controls. Selected auto-policy base results below are medians of adjacent ready / scan sample ratios. They are not ratios of marginal medians.

| Existing workload | Native AB / BA | Node Wasm AB / BA |
|---|---:|---:|
| List-heavy | 1.129 / 1.135 | 1.145 / 1.140 |
| Web FRP | 1.100 / 1.097 | 0.879 / 1.351 |
| Managed list, 8 active | 1.053 / 1.067 | 1.392 / 0.947 |
| Managed list, quarter active | 1.010 / 1.001 | 1.150 / 1.108 |
| Stock map/scan, 8 active | 1.239 / 1.246 | 0.976 / 1.335 |
| Stock map/scan, quarter active | 1.065 / 1.053 | 0.996 / 1.049 |
| Mixed, half active | 1.027 / 1.036 | 1.208 / 1.173 |
| Dynamic churn | 0.475 / 0.459 | 1.159 / 1.011 |

Scan is faster in the allocation-heavy native examples. Managed HO forwarding can bring auto scan/ready close to parity in the native quarter-active case. However, every measured explicitly matched-HO comparison favors scan by the paired median in both order groups. Enabling HO on scan reproduces the 4,096, 32,768 and 16,384 allocation reductions in the small managed list, quarter managed list and mixed case. That is not a recommendation to force HO on every scan program; the earlier auto-policy study found adverse scan workloads and the present forced-HO sample is limited.

Native churn, with dynamically changing dependencies and effects, is a genuine ready win, while Node base churn is mixed and dense churn favors ready in this run. All reactive ready variants have higher peak requested allocations than corresponding scan variants. For example, native list-heavy requests 512,072 peak bytes ready versus 444,720 scan; native quarter map/scan 976,192 versus 770,368. The native churn peak index is 23,080 bytes despite the speed benefit.

### Compiler savings without the index

The list-heavy count falls from 1,060,864 to 946,176 allocation requests with dense options in both schedulers. Stock quarter map/scan falls from 491,520 to 425,984, web FRP from 9,184 to 8,160, and churn saves 2,727 allocations for either scheduler. Managed list and mixed have no corresponding dense allocation change at fixed HO and scheduler. The historical dense spreadsheet count and timing show the same scheduler independence of the continuation optimization.

The separate reactive sampling blocks suggest list-heavy native dense/base median ratios of 0.863 scan and 0.854 ready. Stock quarter map/scan gives 0.867 scan and 0.897 ready. Those are marginal ratios across different comparison blocks, not adjacent paired causal measurements. Dense can save allocations without improving elapsed time on every workload. Keep it an explicit per-workload option rather than a general replacement for the lean compiler settings.

### Pure list negative controls, size and memory

All four pure-list profiles produce identical generated C. They have identical per-target allocation counts and peak requested bytes, and no scheduler activity. Base and dense even have identical native text within each scheduler and identical Wasm/loader bytes. Ready's linked pure-list native executable is 81,752 versus scan 76,552 bytes (+6.8%); Wasm 32,244 versus 28,168 (+14.5%). Node linear-memory capacity remains 17,891,328 bytes in production and counted verification and measured samples. Sanitizer builds use a larger capacity and are excluded from that comparison. These linked size and memory statements concern this exact fixture.

The [pure-list timing report](lists/results/README.md) preserves all 12 cases and 4,032 samples. Native shared integer map and long shared string map repeatedly favor scan, but there is no scheduler execution. Byte-identical negative controls also vary substantially, especially in Wasm. This is evidence of code layout and measurement sensitivity, not a causal scan optimization.

For reactive base groups ready Wasm modules add 13.6–14.3 kB to the respective scan module; native sizes vary by translation unit and HO selection. Neither index requested bytes nor Wasm capacity establish RSS or allocator overhead. No browser data was collected in this new matrix; retained Chromium spreadsheet and Todo results remain separate historical evidence.

## Verification and conclusion

The new topology matrix verifies 60 counted or native sanitized cases plus two 4,511-event block probes. The compiled reactive matrix verifies 205 runs (82 counted, 82 plain, 41 native sanitizer), exact compiled output and ordered effect traces, including 8 inactive-HO preprocessing controls. Pure list verifies 288 runs with independent values, retained list ownership and zero scheduler activity. Native ASan and UBSan passed; the pure-list Wasm sanitizer excludes the object-size diagnostic at the existing zero-field trailing-array constructor, with the original failed diagnostic retained. The topology production run checks heap state and peak signals rather than a full counted callback trace on each timed process. Reactive timing checks each replay oracle before retaining samples, but the final timing JSON does not store the individual stdout trace. These limits are distinct from a product correctness failure.

The archived analyzers verify the raw reports, source and artifact hashes and recompute the reported summaries. The three suites collectively discriminate pure code, small graphs, sparse graphs, allocation-heavy callbacks and dynamic rewiring beyond spreadsheet/dashboard. They establish conditional profile choices rather than a universal default.

For future applications, use the lean compiler settings independently of scheduler selection. Consider scan for small or continuously active graphs and as the memory/size control. Consider ready for long-lived workloads with many dormant signals or proven native churn benefits. Retain dense as an independent explicit opt-in for workloads with certified continuations and measured savings. No change to product defaults or the approved publication branch follows from this research.

## Final Council

Astra and Sol independently reviewed `05963afeaab9653c559d3c1efa636962d0ee2108` against the approved publication and scored 8.8 and 9.5. Astra found replay blockers and two reporting errors. Commit `ac584c860c34cbc17732815e9bdde2735d8e0e7f` fixed the topology preflight for the research descendant, preserved the original runner pin, required fresh reactive evidence destinations, corrected the replay pair count and historical medians, and distinguished production/count memory from sanitizer capacity. Positive and negative preflights passed without builds or timing. The original timing data and derived tables remained unchanged.

Both independent re-reviews of ac584c8 approve the conditional scheduler recommendation without material blockers.

| Criterion | Astra | Sol |
|---|---:|---:|
| Fair workloads, flags and historical comparisons | 2.0 | 2.0 |
| Source, artifacts, semantics and sanitizers | 2.0 | 1.9 |
| Serial timing and statistics | 2.0 | 1.9 |
| Crossover, allocation, memory, size and conclusion | 2.0 | 2.0 |
| Evidence preservation, replay and scope | 1.5 | 1.8 |
| Total | 9.5 | 9.6 |

Both verified the retained analyses and original evidence. The remaining minor replay finding was the potential overwrite of an incomplete reactive raw verification directory. The final guard refuses a partial directory, uses exclusive raw output creation and defaults to the measured twelve pairs. A negative guard test preserves the original sentinel file. No new builds or timing followed the review.

The working tree contains research evidence only. The publication ref remains at 8919591, without remote activity or profile/default changes.

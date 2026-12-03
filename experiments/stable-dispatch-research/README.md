# Residual stable dispatch research

Base: `74ca09f`. This is a new local experiment branch. The product
candidate at `7f8980f` and previous opt-in experiment branches are
unchanged.

The cumulative scalar specialization, Delay fusion, unique tail retention
and shared root inspection leave only 39 event allocations and 169 actual
reference-count writes in the 1,280-row dense workbook replay. The prior
measured ready4 Node core was 1.248 and 1.264 ms versus 0.257 and 0.251 ms
for the matched JS core. Scan was 1.166 and 1.171 ms but takes about
3.8 ms on the large sparse trace. Removing allocations did not remove
generic dispatch, epoch checks, index notification, order and queue work,
descriptor refresh, boxed formula calls or host input bookkeeping.

## Measurement boundary

Use the existing compiled workbook and JS engine. The dense trace contains
13 effective global writes, 1,280 dependents per write and 16,640 formula
evaluations. Keep the full-cell oracle, reset checks, and cleanup checks.
Compare scan 0, delta 3 and ready blocks 4 with the cumulative opt-in
baseline and the isolated experiment. Record core independently of bridge
and DOM. Separate dispatch and representation from formula evaluation,
notification from nested queue work, ready ordering from clock refresh.
Counts and linked instructions are not elapsed costs. Clock probes can
change inlining or perturb very small spans. Report calibration, sampling
limits and the uninstrumented timings separately. Do not subtract
independently measured medians and claim an exact cycle attribution.

The JS workbook uses a packed integer value array, edge offsets, fanout
counts and rank queues. It uses the same valid input and formula oracle,
but has a different generality boundary than the Rizzo runtime. Its
typed-array indexing and small arithmetic operations are relevant to the
residual core gap. Workbook values lie in the matched defined range;
JS uses Int32Array storage while Rizzo preserves its own Int64 domain.
This comparison does not claim the two engines have the same general ABI
or arithmetic semantics. Do not replace the Rizzo workbook with a hand-written
workbook implementation.

## Candidate

Test direct publication on the exact existing scalar retention certificate.
The hit already proves a live source updated in this epoch, an immediate
integer capture and heads, all four unique continuation shells and the
same owned tail graph. A pure certified formula cannot allocate a signal,
retire a source, change a subscription or execute a user effect. The
ordinary old immediate head drop is a no-op. Compute the same formula,
publish the immediate head and epoch, keep the existing owned tail, and
notify through the existing scheduler. For delta and ready4, a successful
hit need not rebuild or decode the unchanged descriptor or attach nonexistent
new survivors, provided the installed subscription is the exact singleton
Tail edge with the same owner and source and there is no outstanding
unindexed predecessor. A mismatch takes the old destination/refresh path.
Do not infer stability from a matching clock descriptor
alone. Preserve every existing runtime eligibility check and the exact
compiler formula identity. Keep the old combined fusion path on rejection.
Do not reorder ready owners or skip notifications to downstream dependents.
Scheduler modes whose normal advancement detaches subscriptions need the
old attachment path.

This is one candidate, not a new representation or static spreadsheet
replacement. The existing first-node order shortcut is a separate prior
negative/mixed experiment; order work is measured here without assuming
that shortcut is sufficient. The older adaptive scheduler experiment at
`924906e` found that per-event switching did not reliably outperform the
best static mode. Keep the current defaults even if an isolated dense
experiment improves. Reject the additional structure if it does not
provide a repeatable gain with acceptable adverse controls.

The serial timing window will begin only after the build and verification
workers and the proof lane release it.

The direct path relies on the certificate already issued by
[typed_backend.ml](../../src/lib/typed_backend.ml) and
[scalar_continuations.ml](../../src/lib/scalar_continuations.ml).
The formula's fixed-point admission excludes recursion, effect calls,
managed values and unknown applications. The exact map shape establishes
the recurrence. The runtime must still check ownership and liveness on
every hit. The previous ordinary output printer exposes reference counts,
so no sharing guard can be dropped. The existing release diagnostic and
defined arithmetic domain remain the scope of the claim. The direct path
must preserve the pending destination state and all publication counters
that describe actual operations, without inventing refresh checks that
did not execute.

## Count diagnosis

The [count report](counts/README.md) verifies all three scheduler modes
against the same full workbook oracle, in native and Wasm. The
[artifact archive](counts/artifacts.tar.gz) preserves the exact counted
runtime, generated C, wrapper, executables and loaders, with member
hashes. The [phase artifact archive](phases/artifacts.tar.gz) also
preserves the exact profiling variants before measurement.

Each effective 1,280-row global write performs the following work.
There are 13 such writes per dense replay.

| Operation | Ready4 | Delta3 | Scan0 |
|---|---:|---:|---:|
| Root tick checks | 1,281 | 1,281 | 8,961 |
| Rejected root ticks | 0 | 0 | 7,680 |
| Recursive tick nodes | 2,562 | 2,562 | 23,042 |
| Dependent edge visits | 1,280 | 1,280 | 0 |
| Candidate pops | 1,281 | 1,281 | 0 |
| Order steps / queue comparisons | 18,679 | 30,373 | 0 |
| Ready-tree steps / queue moves | 5,744 | 22,809 | 0 |
| Singleton descriptor checks | 1,281 | 1,281 | 0 |
| Singleton descriptor nodes | 2,562 | 2,562 | 0 |
| Survivor passes | 1,281 | 1,281 | 0 |
| Actual new survivors | 0 | 0 | 0 |
| Retained formula calls | 1,280 | 1,280 | 1,280 |

Each non-dense fixture has zero retention hits. All dense ready4
notification edges originate at the first live source. The previously
tested first-node order shortcut therefore removes all 242,827 order
steps across this trace, but leaves 74,672 ready-tree steps and the
complete continuation and notification work. This is a count prediction
on B, not a new elapsed result. We keep it separate from the direct
publication experiment to avoid combining two changes in one comparison.

The direct publication candidate targets 16,640 redundant descriptor
checks, 33,280 clock node inspections and 16,640 empty survivor passes
per large dense replay in indexed modes. It retains the formula calls,
tick checks, queue membership and notification order. These counts
bound the operations removed; they do not predict a percentage speedup.
The installed edge check is explicit and the usual path remains when it
does not match.

## Direct publication verification

The [isolated runtime patch](feasibility/direct-runtime.patch) and
[feasibility report](feasibility/README.md) preserve the exact cumulative
B generated C and independent fusion/recurrence tables. The formula still
executes at the original point. The direct path does not fill or consume
a destination or install a replacement tail. It validates the matching
singleton edge and predecessor state, clears the transition state,
publishes the same epoch and notifies the same dependents. Index-disabled
refresh remains the prior no-op. The ordinary path reinitializes the
destination on rejection and on independent fusion. The exact code is
in the copied runtime, not in the product tree.

All six paired native and Wasm builds match the complete workbook
oracle. On the large dense replay, ready and scan preserve 39 allocations
and 169 RC writes; delta preserves 47 native or 43 Wasm allocations and
169 writes. The difference between scheduler modes is queue storage work,
not a change caused by direct publication. The separate graph probes
confirm 21,120 publications for each scheduler and target, with exact
four-shell and source edge identities; the indexed probes omit exactly
21,120 refresh and survivor calls and 42,240 descriptor node inspections.
All other candidate and allocation counts remain unchanged except actual
destination operations. No new counter exports or representation changes
are required.

The fresh archive reproduction uses a new output directory and matches
every original member hash and the archived check report. No raw evidence
is overwritten.

## Measured phase attribution

The [phase analysis](results/phases/README.md) preserves all 85
elapsed records and their calibration results. The serial window was 06:29:08 to 06:30:08 CET on 2026-12-03.
It ran the uninstrumented native/Node matrix in forward and reverse
orders, the two production browser orders, then phase diagnostics
of cumulative ready4 B. The executed command set
`PHASE_CASES=1280-dense PHASE_REPS=200 PHASE_SAMPLES=5`; the phase JSON
does not itself store those settings. The phase diagnostics repeat the
full valid dense replay 200 times per sample, with reset and verification
outside core. The phase analyzer independently reproduces the ratios. The browser result is core measured in
the real production DOM application, not a separate DOM optimization.

The native baseline median was 0.7525 ms per replay, markers-only
0.7809 ms. Timer intervals of 100 and 257 microseconds had 191 and
195 total core observations respectively. The CPU sampling timer's
effective delivery granularity was much coarser than requested.
The following are pooled counts as shares of observed samples, not
a deterministic decomposition of the original core latency.

| Native phase | 100 us request | 257 us request |
|---|---:|---:|
| Queue/seed/order | 37.7% | 33.8% |
| Dependency notification excluding nested queue | 2.6% | 3.1% |
| Dispatch and representation | 51.3% | 56.9% |
| Formula body | 0.0% | 0.0% |
| Subscription refresh | 5.8% | 4.1% |
| Other | 2.6% | 2.1% |

The marker controls add about 3.8% to the baseline median. The zero
formula sample count is a resolution limit, not evidence of zero
formula cost. Counts establish the required 16,640 formula evaluations.

The exact historical B Wasm control median in this diagnostic was
1.1393 ms against 0.2013 ms for JS (5.66x, 0.9380 ms median
difference). The JS control varied across these five samples, so this
is not an additive phase-cost estimate. The two uninstrumented matrix
orders give a separate, more comparable warm-replay gap of about 4.9x.
V8 profiler samples assign 68 to 72% of named-Wasm core
stacks to dispatch, 6 to 8% to refresh and 6 to 7% to formula. The queue
and notification frames are missing or barely observed even in
the named/noinline diagnostic, so those categories are unresolved
in V8, not zero-cost. Native scoped probes separate those operations.
The original optimized JS inspector stacks primarily report
`propagate` bookkeeping; disabling JS inlining exposes roughly
29% notification and 14 to 15% formula samples, but increases
unprofiled JS core latency from 0.2013 to 0.3416 ms. Those percentages
do not describe the optimized JS baseline.

The measurements establish substantial generic dispatch/representation
and ready ordering work. They do not establish a precise decomposition
of the 5x Wasm/JS gap into individual hardware instructions or direct
ALU cost. The instrumented/native and named-JIT results cannot be
subtracted from the original JS timing to infer exact cycle costs.

## Uninstrumented serial measurements

The [timing analysis](results/timing/README.md) verifies all 10,500
retained warm replay samples. The six modes use the same generated
source and pinned tools. Ready and scan B reproduce the earlier
Wasm and loader bytes, but freshly built native B binary hashes differ.
Delta B is a new scheduler-3 build. Earlier elapsed measurements are
historical, not paired. The
within-window comparison uses the exact verified paired artifacts.
Each size/scenario has 21 warm samples per engine per order. These
are core medians in milliseconds on the 1,280-row dense trace:

| Target | Order | Ready B / direct | Delta B / direct | Scan B / direct |
|---|---|---:|---:|---:|
| Native | Forward | 0.7415 / 0.7214 | 0.5632 / 0.5378 | 0.6397 / 0.6726 |
| Native | Reverse | 0.7445 / 0.6783 | 0.5619 / 0.5343 | 0.6443 / 0.6262 |
| Node | Forward | 1.2401 / 1.1706 | 1.3238 / 1.2109 | 1.1722 / 1.1445 |
| Node | Reverse | 1.2327 / 1.1739 | 1.2494 / 1.1992 | 1.1699 / 1.1414 |
| Chromium | Forward | 1.410 / 1.375 | 1.455 / 1.285 | 1.400 / 1.235 |
| Chromium | Reverse | 1.620 / 1.375 | 1.325 / 1.325 | 1.220 / 1.280 |

Node matched JS core medians were 0.2513 and 0.2504 ms. Direct-ready
is 4.66x and 4.69x JS; direct-scan is 4.55x and 4.56x JS.
Scan is slightly faster on this dense Node trace but is not a
suitable sparse default: direct-scan takes 3.825 and 3.835 ms on
the large sparse workload, while direct-ready takes 0.071 and
0.072 ms and direct-delta takes 0.065 and 0.066 ms.

The median of the four dense ready Node direct/B core median ratios
is 0.9415. All four dense median and p95 comparisons improve.
The corresponding non-dense median ratio is 1.0312, with 15 of 16
medians slower. Native ready and delta show 15/16 and 14/16 slower
non-dense medians. Node delta non-dense medians are mixed and often
faster, so the result is not a universal sparse penalty. Chromium
large ready churn worsens from 0.050 to 0.070 ms forward and
0.060 to 0.075 ms reverse. The sub-millisecond Chromium controls
are sensitive to its timer granularity. Normalizing the large ready
browser core to each bundle's paired JS median gives direct/B ratios
of 1.009 and 1.012, so the raw browser gain does not establish an
improvement relative to its JS control. The complete distributions,
including adverse p95 values, remain in the raw results.

## Decision

Keep the direct-publication prototype as research, not a default
or compiler/runtime integration. The certificate supports eliminating
the redundant work. The measured cumulative gain is modest, and
the steady-state dense ready Node core remains about 4.7 times matched
JS. Zero-hit ready controls regress with the extra path in the
linked program. The residual gap is mostly generic execution rather
than formula arithmetic or allocation: the native scoped profile
assigns the majority of observations to queue/order and dispatch,
and the Wasm inspector cannot separate all optimized scheduler frames.

The first-node ordering shortcut remains a measured earlier experiment
and a count-based opportunity on this exact cumulative graph. More
general direct iteration of the unsorted dependent list would violate
the existing order and pending-candidate semantics. No clock, ownership,
effect, visibility or liveness semantics have been relaxed to obtain
these results. All prior product branches and defaults remain intact.

## Differential coverage

The [verification report](verification/README.md) records 52 paired
native sanitizer and Node Wasm execution rows across all five schedulers,
with 26 native ASan/UBSan/leak runs. Ten extra direct-path probes each
record 38 publications; schedulers 3 and 4 skip exactly 38 refresh and
survivor calls. The unchanged oracle covers independently shared shells,
released references, idle and equality ticks, downstream retained chains,
dynamic rewire, Int boundaries, printing, ordered effects and retirement.
All six production browser bundles pass 4,128 fresh DOM batch checks
across JS and Wasm; fetched Wasm matches the pinned binary. The
available-index singleton mismatch and unavailable-index fallback
are supported by the preserved ordinary path and inspection, not by
forced-failure execution. These valid-program checks are not a
general refinement proof.

## Independent Council

Astra and Sol each scored 9.4/10 for
`6a3e9ce81c32673a362ad3d1cbb8b071e2980cb3` against `74ca09f`.
Both approved research retention and rejected product integration,
with no material blockers. They independently verified 1,439
experiment archive members and 217 prior B archive members,
the measured work reduction and representative timing arithmetic.
Astra computed that direct ready closes 7.0% and 6.0% of the
excess Node core time relative to matched JS in the two orders.

The remaining deductions concern incomplete optimized Wasm stack
attribution, raw profiler ancestry and replay metadata, unexecuted
index failure and mismatch branches, and unverified CPU exclusivity.
The reviews support the limited research conclusion, not a general
compiler refinement or sparse latency guarantee.
This record changes documentation only; all measurements and
experiment inputs remain unchanged.

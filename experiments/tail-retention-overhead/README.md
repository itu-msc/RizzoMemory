# Tail retention overhead investigation

This local experiment starts at `07cd286`. The four-object
unique scalar recurrence retains all four continuation allocations
without caching formula results or changing object layout. The
[previous timing report](../tail-replacement/automatic/results/README.md)
finds all 36 matched dense median and p95 core ratios improve,
but 47 of 48 non-dense Node core medians worsen.

## Diagnosis plan

The non-dense traces have zero retention hits. Their setup and
event allocation, RC and scheduler metrics match the tail-off
control. They still run the retention preflight after the ordinary
tick predicate. A root that fails that check then runs the existing
Delay fusion or ordinary destination path.

We will distinguish actual guard attempts and failure reasons,
duplicated object inspection and dispatch, linked code size and
stack behavior, and any differences due to setup or module-lifetime
allocation order. Zero-hit event counts do not attribute elapsed
time to any one instruction. Earlier dense events and reset in
a reused module may affect subsequent allocator locality; fresh
workbook lifetimes and actual retained graph observations are
needed to assess that mechanism.

The most promising structural candidate is a shared root
inspection for certified Delay fusion and tail retention, or a
cheaper rejection before the retention-specific checks. Keep the
complete unique App/Delay/PAP/Tail proof, current immediate owner
and source heads, source liveness and epoch, and exact compiler
certificate. The old head is immediate on an eligible path, so
its ordinary release cannot alter the graph. The formula still
runs at the original point and the existing scheduler publication
sequence remains. No cache, new object tag or broad ABI change.

If a structural improvement cannot remove the adverse controls,
assess a simple application-selected profile on held-out valid
workloads. Do not fit an event threshold to the test results.
The prior adaptive scheduler work found no general per-event
threshold that beats the best static choice. A profile decision
must be based on expected application workload characteristics,
not an oracle that selects the fastest observed test result.

Before looking at held-out timing, the conservative static profile
rule is: select retention only when the application declares a
certified stable scalar recurrence and expects at least half of its
successful root advances to be eligible. Estimate that fraction
from dependency fanout and effective update mix, or a prior count
sample. Do not inspect the timing of the held-out trace to select
the profile. Use ready4 for the mixed interactive cases. This is
an intentionally coarse hypothesis, not a tuned break-even model
or an adaptive in-event scheduler policy.

## Lifecycle evidence

The count-only lifecycle replay passed 2,880 iterations across
fresh and reused Wasm modules, including the original three
precondition and 21 replay/reset sequences. All 48 matched non-dense
pairs agree on allocation calls, live and peak requested bytes,
linear memory capacity and retention hits during reset and replay.
Setup has no hits. Dense reset does retain the scalar graph again.

At 1,280 rows, native setup requests are 70,809 for the product
candidate and 69,529 with scalar specialization, independent of
tail retention. Native setup requested bytes are 3,162,768 and
3,121,808 respectively. The scalar Wasm setup requests 2,812,024
bytes; its capacity remains 16,908,288. These metrics exclude some
host allocations and are not resident memory.

Native starts a fresh process for each case, so it cannot inherit
allocator history from a prior dense case. Node reuses the module
across cases, and Chromium reuses its module across workbook resets.
Cross-lifetime allocator history remains possible but the non-dense
fresh-lifetime evidence does not establish retained-graph locality
as the cause. A same-binary dynamic gate control and fresh-module
timing control will separate failed guard work from code-layout
changes as far as this local experiment permits.

## Guard and linked-code diagnosis

The [dynamic and static diagnosis](diagnosis/README.md) uses two
independent native instrumentation passes on actual emitted C.
All 144 fixture/mode verifications pass. Every unsuccessful
retention attempt reaches the exact thunk certificate lookup;
all earlier shape and unique checks succeed on these workbook
roots. With Delay fusion enabled, every miss repeats the
App/Delay/PAP inspection and an overlapping lookup. The actual
workbook has no HO adapter metadata.

| Large trace | Retention attempts | Hits | Misses | Early non-Tail rejection |
|---|---:|---:|---:|---:|
| Dense | 16,653 | 16,640 | 13 | 13 |
| Sparse | 280 | 0 | 280 | 168 |
| Switch | 224 | 0 | 224 | 160 |
| Churn | 180 | 0 | 180 | 96 |
| Diamond | 320 | 0 | 320 | 192 |

Ready and scan have the same ticked attempts. Dormant scan visits
never execute the guard. The linked ready fused Wasm advance body
grows from 1,537 to 2,143 bytes with retention enabled, and the
stack reservation grows from 224 to 256 bytes. Native grows from
1,410 to 1,915 bytes without increasing its stack reservation.
These are linked static facts, not elapsed costs.

## Structural candidate and proof boundary

[Feasibility](feasibility/README.md) compares two isolated changes
to the actual generated workbook. A checks the Tail argument before
following the Delay and thunk. B shares the App/Delay/PAP inspection
and dispatches once through the exact compiler-selected thunk table.
The table returns the ordinary fusion target and an independent scalar
recurrence formula, when present. B does not infer recurrence from
clock descriptors, function names, or fusion eligibility.

B performs the common inspection after the existing scheduler
transition and old-head release. It snapshots the old head's kind
before release. Retention requires Int, so that release cannot change
any graph ownership on an eligible path. Scheduler detach removes
nonowning edges. No user code runs between the original preflight and
the new inspection on that path. The four independent uniqueness
checks and the live, updated, distinct source checks remain. A
retention rejection leaves the ordinary fusion target available
with its original adapter check. The formula still executes once
per hit. The destination owns the same tail as before and the
ordinary epoch and notification path remains unchanged.

Both A and B preserve the 39 allocation requests, 1,248 requested
Wasm bytes and 169 RC writes on the fused 1,280-row dense replay,
with 16,640 retention hits.
All non-dense count records match the original tail-on mode.
These are experiment-local changes to generated C and the copied
runtime. The production compiler and runtime remain at their
original revisions. No new metadata format, representation, layout
or default is implied by the experiments.

The same-binary diagnostic adds a separate volatile gate to a copy
of the original retention path. Its gate-off and gate-on settings
have identical Wasm bytes. The initial timing invocation stopped
before any samples when a verification assertion compared the
in-memory JavaScript value `-0` to the saved JSON value `0`.
The retry normalizes the comparison through JSON serialization,
while retaining the original script and trace digests. It changes
no model or timing operation.

## Initial serial timing findings

The same-binary Node experiment isolates the cost of taking the
guard branch better than comparing separately compiled Wasm.
For the eight zero-hit cases, gate-on is slower than gate-off
in 6/8, 8/8, 7/8 and 8/8 comparisons across the forward-fresh,
forward-reused, reverse-fresh and reverse-reused blocks.
The corresponding equal-case geometric mean ratios are 1.016,
1.039, 1.049 and 1.049. Gate-off versus the separate compiled
tail-off control is 0.983, 0.976, 0.962 and 0.956.
Thus code layout and the extra gate itself affect the comparison.
The failed guard has a measurable cost even on fresh modules.
Neither the retained allocation counts nor these timings identify
a cache-locality penalty as the primary cause of zero-hit regressions.

The following medians are milliseconds of core replay time for the
large ready4 dense fixture. B uses shared inspection; it does not
change allocation counts.

| Target and order | Scalar + fusion | Original retention | A | B |
|---|---:|---:|---:|---:|
| Native forward | 1.3932 | 0.7474 | 0.7429 | 0.7265 |
| Native reverse | 1.3896 | 0.7435 | 0.7420 | 0.7357 |
| Node forward | 2.3214 | 1.3026 | 1.3196 | 1.2477 |
| Node reverse | 2.3657 | 1.3984 | 1.4013 | 1.2636 |

B preserves the dense win and reduces the residual large Node
core time versus original retention by 4.2% and 9.6%.
The large sparse Node B/tail-off ratios are 1.005 and 1.041;
the original retention ratios are 1.092 and 1.052. Other
zero-hit controls remain mixed, including reverse diamond at
1.065. These observations do not establish latency non-regression.
The scan B dense core medians are 1.1655 and 1.1706 ms in Node,
but large sparse takes 3.8017 and 3.8015 ms. The ready B dense
core is still 4.85 and 5.03 times the matched JS core.

The frozen profile rule uses the same 50% cutoff for every held-out
pattern. It selects existing ready4 modes, not the B prototype.
The held-out evidence is separate from the training-size structural
comparison. As in the earlier adaptive scheduler work, it does
not justify dynamically switching schedulers inside an event.

## Held-out profile result

The [held-out analysis](results/heldout/README.md) preserves the
15 frozen fixtures, count-derived decisions, exact oracle records
and both serial measurement orders. The following ratios use
equal-case geometric means over the two orders. Lower is faster.

| Frozen rule relative to | Native | Node | Chromium engine/store |
|---|---:|---:|---:|
| Always off | 0.624 | 0.714 | 0.696 |
| Always on | 1.002 | 0.997 | 0.999 |
| Offline best of on/off | 1.010 | 1.006 | 1.005 |

All 11 cases in which the rule enables retention improve at
the core median in both orders on all three targets. The
73-row local-striped case has 37.48% eligible advances, so
the rule disables retention even though enabling it improves
the core median in both orders on every target. The rule
sits within about 1% of the offline best of the two ready
profiles by equal-case geometric mean, but always-on also
performs well on this intentionally mixed fixture set.
There is no established general threshold. Do not retune
it on these 15 cases.

The earlier adaptive scheduler at `924906e` paid index queue work
before a possible scan fallback. Even its offline per-event oracle
could lose to true static scan. This profile rule changes neither
scheduler mid-event nor the retention guard. It selects a static
application build based on a count sample. The separate count sample uses the same held-out action patterns,
not an independent estimate of a future workload. Sampling is
not free, so the rule is suitable for offline application evaluation,
not an online runtime threshold. Use ready for this mixed
spreadsheet workload. Pure scan remains competitive for the
large dense replay but performs many dormant visits in local work.

The frozen profile beats original product scan on all 15 held-out
cases in both orders. The same equal-case geometric mean core
ratios against scan are 0.103 native, 0.128 Node and 0.128 Chromium.
Matched JS still wins all the Wasm core median comparisons.
The selected mode takes 8.506 times JS core time in Node and
6.695 times JS core time in Chromium by the same aggregation. Chromium held-out results use the actual
workbook/store/engine bridge, not the production DOM, because
the production size selector has only the two training sizes.
The report gives the separate core and bridge results.

## Browser and sanitizer verification

The [verification report](verification/README.md) checks the
isolated B patch with the unchanged prior tail-replacement
regression and its exact oracle. A general experiment script
combines the actual emitted pointer tables and reproduces the
workbook B table byte-for-byte. All 64 execution rows match,
including 32 native sanitizer/leak checks and 32 Node Wasm
checks. Four shared-dispatch rows and four fusion-off A fallback
rows record 38 retention hits each; 56 rows record zero.
Independent sharing of each of the four shells, source
switching, release print equality, ordered effects and retirement
remain covered. Four new production browser bundles pass 2,752
fresh JS/Wasm DOM batch checks, and five prior pinned control
bundles contribute 3,440 retained batch checks. All fetched Wasm
artifacts match their registered hashes.

The [DOM timing](results/dom/README.md) uses 21 warm samples per
case and both serial bundle orders. At 1,280 rows, B ready
core time relative to original ready retention is 0.951
and 0.925. Relative to scalar plus fusion without retention
it is 0.557 and 0.506. Relative to prior product scan it is
0.461 and 0.408. The paired JS core still wins by 9.79 and
8.32 times; paired outer time ratios are 6.95 and 6.00.
Browser timer granularity limits comparisons of short core
and bridge spans. Large ready B sparse core ratios versus
retention off are 0.947 and 0.944, but churn is 1.167 and
1.083. There is no universal non-dense benefit.

## Decision

Retain B as a reproducible local feasibility result rather
than changing compiler emission or runtime defaults. Its
single inspection addresses a real cost and preserves the
dense allocation reduction. It does not remove all zero-hit
overhead, and the further dense reduction over original
retention is small relative to the preceding allocation
elimination. A alone does not justify integration. The
existing scalar/fusion/retention flags remain independently
opt-in. Keep the existing product candidate at `7f8980f`.

A static count-based profile is a reasonable conservative
starting point for a known recurring scalar workload. The
held-out test does not show an advantage over always-on on
this mix, and cannot establish a universal 50% cutoff.
Measure the actual application when latency matters, including
its zero-hit work, rather than making an adaptive scheduler
change. The experiment modifies no product source, hosted
demo, branch defaults, or published artifact.

The timings are local serial observations, in coordinated
quiet windows. They do not measure hardware cache misses,
CPU exclusivity, or a cross-machine confidence interval.
The B implementation is an isolated generated-C/runtime
patch with narrow semantic coverage, not a general compiler
refinement proof. Fresh replay uses the pinned local archived
artifacts and toolchain paths.

## Independent Council

Astra scored 9.6/10 and Sol scored 9.4/10 for
`59ade0588f49832127275c7c246a1420d890f97f` against `07cd286`.
Both approved local retention with no material blockers.
Each verified 1,603 archive members and 290 held-out artifact
hashes and independently recomputed representative timings.
Astra identified the three-decimal rounding correction to
the forward reused-gate ratio (1.039455 rounds to 1.039).

The reviews retain the stated limits on cache and JIT attribution,
count-derived profiles of the same action patterns, B-active
regression coverage and CPU exclusivity. They support keeping B
experimental and avoiding a universal retention threshold.
The rounding correction and this review record change only this
document. All raw and derived measurement files are unchanged.

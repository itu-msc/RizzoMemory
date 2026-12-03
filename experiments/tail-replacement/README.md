# Replacement tail allocation investigation

This branch starts at `0bb9841`. The scalar mode and Delay fusion
are prior independent opt-ins. The candidate `7f8980f` and all
earlier branches remain unchanged.

## Baseline and proposed recurrence

The [scalar continuation study](../scalar-continuations/README.md)
establishes 66,599 allocation requests, 1,998,048 requested bytes
and 199,849 actual RC writes in the fused large dense event region.
There are 16,640 dependent formula advances and 13 input advances.
The scalar compiler removed the retained callback PAP from each
dependent at setup, not the four objects allocated on each advance.

The compiler-generated scalar map body rebuilds a Later Tail (one
field, source signal), a two-argument thunk PAP (one immediate Int
capture), a Delay constructor (one field), and a Later App (two
fields, Delay and Tail). The runtime frees the old graph before
the target constructs the new graph. The old graph is not a value
bound in the target's final RC, so local reuse cannot connect the
old storage to these allocations. The source signal is shared.

The first narrow feasibility experiment asks whether that exact
certified recurrence can transfer its existing immutable tail
unchanged. It does not memoize a result. On every eligible root
advance, it reads the source signal head at the original evaluation
point and calls the same certified pure integer formula. It retains
the old Tail/Delay/PAP/App graph, which already owns the source
and immediate capture. It returns a new head through the existing
destination publication path. It leaves all scheduler transitions,
notifications and descriptor refreshes in place.

The conservative initial guard requires unique App, Delay, thunk
PAP and Tail, exact ordinary layouts, exact compiler thunk identity,
an immediate Int capture and source Int head, and a live distinct
source signal. Failed guards must perform no ownership changes and
use the existing advance path. The source signal itself need not
be unique. This avoids shared-tail alias assumptions, and nested
and effectful continuations retain generic behavior. The experiment
does not mutate the retained graph or retain a pointer to freed storage.

The earlier [stable-tail counterexample](../stable-tail/README.md)
rules out caching the result of arbitrary Later evaluation by object
and epoch. Two owners of one Later can observe separate effects.
The [stable-tail Council report](../stable-tail-council/README.md)
also documents why structural equality must preserve PAP semantics.
This experiment neither caches results nor changes representation.
The existing descriptor refresh is a scheduler optimization and does
not by itself certify that a continuation graph can be retained.

For the dense scalar trace, the prediction is four fewer allocations
and twelve fewer pointer RC writes per eligible dependent advance.
Only the 13 global input advances retain their three allocations and
thirteen RC writes each. The predicted event totals are 39 allocations,
1,248 requested bytes and 169 RC mutations. These are derived targets,
not measurements. General programs may share the old graph or change
dependencies, and their ordinary fallback must remain correct.

## Fresh lifetime evidence and sharing boundary

The [native histogram](lifetime/README.md) confirms all four shells
have RC 1 on entry in every one of 1,664 and 16,640 dense dependent
advances. The source has RC 129 and 1,281 respectively. Later forcing
temporarily raises the thunk RC to 2. The proposed path must classify
the live graph before those transient retains.

Release-build `rz_print_box` in `src/runtime/print.h` exposes ordinary
constructor, PAP and signal RCs. Thus shared immutable recurrence
retention is not generally observationally equivalent: the original
path replaces the shared graph with independent owned graphs.
Require uniqueness of all four shells, not just the App. The source
remains shared and owns the same reference count before and after an
eligible event. The pure formula cannot observe the transient ownership
differences. Retain only the immediate scalar recurrence; the separate
input Wait continuation is outside this experiment.

## Feasibility and actual prototype

The [disposable feasibility implementation](feasibility/README.md)
matches every count prediction in native and Wasm with both scan and
ready4. It retains all four live graph identities across the dense
trace, while the global input continues to allocate its ordinary
replacement graph. No unrelated allocation site changes. The two
serial native and Node comparisons support implementing the narrow
certificate: fused ready4 replacement/automatic dense core medians
measure 0.496/0.551 native and 0.561/0.524 Node.

The actual compiler derives its certificate directly from the
existing `Scalar_continuations.specialize_with_metadata` successful
clone construction. It records the exact new thunk and original
certified boxed formula. The [backend](../../src/lib/backend_c.ml)
emits a guarded pointer lookup only when the scalar pass has produced
a certificate. The guard requires both destination passing and
`RZ_HEAP_TAIL_REPLACEMENT`. The runtime flag defaults to zero and
is inactive if either destination or metadata is absent.

The [runtime](../../src/runtime/heap.h) checks the complete live graph
after the ordinary tick predicate and before the scheduler transition.
It reads the two immediate arguments, checks source epoch and
liveness and excludes self-source. The old head is required to be
immediate. On success the ordinary transition and head drop still
precede the formula call. No computation or reference release can
alter the accepted source between that preflight and the pure call.
The existing destination helper receives the newly computed head
and original tail, as a transfer of the owner's existing reference.
The ordinary result marker, epoch, descriptor refresh, notification
and survivor attachment sequence stays unchanged. There is no result
cache, mutable tail state, new tag or object layout.

The compiler mode and both runtime switches remain separate. Tail
replacement can run with Delay fusion disabled; any rejected graph
uses the existing Delay fusion or ordinary HO/boxed destination path
as selected by the original flags. Destination-disabled builds do
not execute this path.

## Actual count and correctness results

The [compiler-generated workbook matrix](automatic/README.md) verifies
the actual emitted certificate on unchanged source, not a hand-edited C
prototype. All eight native and Node production/count configurations
pass the exact prior workbook oracle. The prior product reference is
`7f8980f`, compiler pin `966f97f`, without scalar or Delay fusion.

| Large dense event region | Allocation requests | Actual RC writes | Tail retention hits |
|---|---:|---:|---:|
| Prior product candidate | 83,252 | 316,368 | 0 |
| Scalar and fusion | 66,599 | 199,849 | 0 |
| Scalar, fusion and tail retention | 39 | 169 | 16,640 |
| Scalar without fusion | 83,252 | 216,528 | 0 |
| Scalar and tail retention without fusion | 52 | 208 | 16,640 |

With fusion, the optimization eliminates 66,560 allocations,
1,996,800 requested bytes and 199,680 actual RC writes. The
remaining requests and writes belong to the 13 input advances.
Without fusion it also avoids the temporary PAP of every retained
dependent; the input fallback retains its ordinary temporary PAP.
All unrelated event allocation and RC sites, setup metrics, scheduler
counters and oracle work match within each scheduler. No tail is
retained on the four non-dense workbook event traces.

The [focused regression](regression/README.md) passes 64 native and
Wasm configurations, including 32 ASan/UBSan/leak runs. All eight
enabled scalar/destination combinations record exactly 38 retention
hits, all other rows zero. It checks live identity without allowing
allocator address recycling to pass the test, all four independently
shared shell fallbacks, exact release-format print and equality,
defined signed boundaries, changing upstream dependencies of the
same source cell, downstream notifications and source retirement.
The historical shared effectful Later still draws 269761 and 853505
separately. No memoization of heads or effects occurs.

The [integration report](integration/README.md) verifies 28 identical
scalar-off C pairs, 360 inactive preprocessing comparisons with
GCC/Emscripten, 177 selected native tests per scalar setting,
108 standard scheduler configurations, and both full web suites
with 35 browser tests each. The [actual browser matrix](automatic/browser/README.md)
passes 5,504 DOM checks and matching fetched Wasm hashes.
These finite valid-program checks are not a general refinement proof.

## Automatic timings and decision

The [actual timing report](automatic/results/README.md) retains both
serial orders and every raw sample. All 36 dense median and p95 core
comparisons improve. With fusion and ready4, large dense core times
fall in both orders:

| Target | Tail off/on, forward ms | Tail off/on, reverse ms | On/off forward/reverse |
|---|---:|---:|---:|
| Native | 1.390 / 0.777 | 1.395 / 0.782 | 0.559 / 0.561 |
| Node | 2.333 / 1.318 | 2.370 / 1.400 | 0.565 / 0.591 |
| Chromium | 2.540 / 1.455 | 2.405 / 1.575 | 0.573 / 0.655 |

Against the earlier product candidate, the ready4 dense Node
ratio is 0.441/0.442 and Chromium 0.440/0.467. Matched JS
Node core is 0.256/0.255 ms, so ready4 still takes 5.16/5.50x
JS. Scan with retention is 4.78/4.79x JS in large dense Node,
but it retains the dormant visits in sparse workloads. The
ready4 no-fusion retention control also improves dense.
At 1,280 rows, ready4 retention without fusion has lower core medians
than retention with fusion in both orders on all three targets. The
interaction does not justify disabling Delay fusion on unrelated
continuations.

The non-dense controls are adverse or mixed. Node core medians are
slower in 47 of 48 tail-on non-dense comparisons. Fused ready4
large sparse Node takes 1.051/1.066x the scalar+fusion control,
and Chromium 1.235/0.947x. A retained graph performs no work
on these particular sparse event traces, but the guard and
changed binary code can affect fallback performance. These
timings do not establish an individual cycle attribution.

Keep the exact unique scalar tail path independently opt-in
on the local experiment branch. It eliminates the four
replacement dependent allocations, not merely their allocation
cost. It preserves ordinary sharing, effects, equality, boxed
ABI and scheduler behavior in the tested scope. Do not change
the product candidate defaults or enable the path for arbitrary
Later computations or shared graphs.

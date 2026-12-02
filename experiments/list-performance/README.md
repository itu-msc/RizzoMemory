# List performance

This experiment starts at local revision `739a2c4`. The initial
question is why the previous Perceus drop specialization improves
unique append and reverse while unique integer map regresses and
shared list paths pay for guards that fail. It does not follow from
a reduction in RC operations that the emitted C executes faster.

## Reproduced count baseline

The current compiler reproduces the existing list controls and
the archived 5c7d403 dashboard through the actual generated C.
The following table uses 64-element input lists and eager reuse,
comparing Perceus off with both. Allocations are ordinary constructor
allocations, not total runtime requests. RC columns count raw pointer
increments and decrements.

| Case | Specialized reset hits | Shared fallbacks | Allocations | Reuses | Pointer RC off | Pointer RC both |
|---|---:|---:|---:|---:|---:|---:|
| Append unique | 64 | 0 | 0 | 64 | 129/129 | 1/1 |
| Append shared | 0 | 64 | 64 | 0 | 129/65 | 129/65 |
| Reverse unique | 64 | 0 | 1 | 64 | 193/194 | 65/66 |
| Reverse shared | 0 | 64 | 65 | 0 | 193/130 | 193/130 |
| Int map unique | 64 | 0 | 0 | 65 | 128/129 | 64/65 |
| Int map shared | 0 | 64 | 65 | 0 | 128/130 | 128/130 |
| String map unique | 64 | 0 | 0 | 65 | 192/257 | 64/129 |
| String map shared | 0 | 64 | 65 | 0 | 192/194 | 192/194 |

Unique integer map removes fewer pointer operations than append
because the head is an immediate. Its immediate RC operations fall
from 64 increments and 128 decrements to zero and 64. Shared integer
map retains its 64/64 immediate operations. Shared controls gain
no child-reference transfers.

Regional counts in the dashboard support a different distribution
at each compiler site. Append and dashboard_take have successful
specialized resets. List map and fold take shared fallback on every
observed visit. The ordinary list-heavy model takes 229,376 shared
drop fallbacks in fold and 229,376 shared reset fallbacks in map,
with no successes. These counts justify measuring shared overhead
but cannot prove that a site is always shared on other inputs.

All 72 original-harness cases, 24 archived workload profiles and
36 sanitized control runs passed their oracles. See
[all counts](baseline/counts.tsv),
[compiler-site attribution](baseline/sites.tsv),
[pure evidence](baseline/pure.json.gz),
[sanitizer results](baseline/pure-sanitized.json.gz),
[dashboard replay](baseline/dashboard.py) and
[dashboard evidence](baseline/dashboard.json.gz). No other
worktree was used. No timing was collected in this phase.

## Generated code and linked native assembly

The [inspection report](baseline/REPORT.md) reproduces 18 linked
GCC O3 builds using the original Perceus and stores fixtures.
The linked driver is important: GCC may outline a helper there
that it inlines in a standalone translation unit. The common
two-field transfer uses an outlined 287-byte helper in the
original eager benchmark. Its successful mask-3 reset path
executes 44 selected instructions, including eight conditional
branches. A shared path exits the helper early, then repeats
the original increments and reset. The selected map Cons path
saves only ten static instructions for unique Int and 32 for
unique string. The shared paths add 32 selected instructions.
These traces exclude recursive calls and callback/closure
bodies and are not measured dynamic instruction counts.

The integer callback already has a native integer kind
check and addition; its successful native path has no RC.
The generic closure application remains on every element.
The generic map function is larger with drop specialization
(520 to 671 bytes in the linked eager model). This changes
code layout and register use in addition to the actual extra
checks. The prior observed slowdown cannot be assigned to a
single mechanism from these counts alone.

See [linked static sizes](baseline/static-sizes.md),
[static path traces](baseline/static-paths.txt) and
[compiled code and assembly](baseline/linked-code.tar.gz).

## Feasibility variants

A temporary manual fusion of the exact full-transfer Cons sites
was compared with the original compiler output. It retains the
same reuse consumer and store policy. The generic guarded
variant checks layout and falls back to the original code.
The shape-proven variant uses direct field projections and a
single uniqueness test for an ordinary two-field owner. On a
unique reset it retains the shell and transfers both field
references. On a unique drop it frees the shell without
releasing either field. On a shared path it acquires both
projected references before decrementing the positive owner
count once. There is no change to the generic closure ABI.

Static size fell in all six shape-proven standalone function
configurations, while duplicating the generic fallback grew
all six. The manual variants passed eight unique/shared list
oracles and sanitizer probes for a unique prefix with a
shared suffix, retained self-append, aliased managed heads
and balanced static Boolean head references. They do not
constitute a compiler proof. The temporary C and assembly
are in [fusion-feasibility.tar.gz](baseline/fusion-feasibility.tar.gz).

To justify this transformation in the actual backend, require
a proven ordinary two-field constructor layout, exact one-time
projection and increment of both fields, a last-use reset or
drop, stable local binding identity and correct token use. An
owned parameter convention does not prove uniqueness. Neither
a dynamic observed sharing distribution nor a tag alone proves
an ordinary layout. A runtime uniqueness test remains necessary.

### First feasibility timing

GCC O3, CPU 4, 12 balanced serial repetitions, 2,048
transformations of 64-element lists per sample. Only the compiled
transformation is timed; checks and construction run outside
that interval. All results and retained inputs pass their oracles.
Each cell compares the paired median to Perceus off at the
same reuse policy.

| Workload | Eager both-stores | Eager guarded fusion | Eager shape-proven | Disabled both-stores | Disabled guarded fusion | Disabled shape-proven |
|---|---:|---:|---:|---:|---:|---:|
| append-unique | 0.768 | 0.754 | 0.908 | 0.820 | 0.816 | 0.908 |
| append-shared | 1.026 | 0.983 | 1.033 | 1.027 | 0.959 | 1.059 |
| reverse-unique | 0.679 | 0.689 | 0.665 | 1.116 | 0.919 | 1.133 |
| reverse-shared | 1.022 | 0.965 | 0.962 | 1.167 | 0.958 | 1.150 |
| map-int-unique | 0.809 | 0.853 | 1.255 | 0.906 | 0.919 | 0.908 |
| map-int-shared | 1.034 | 0.973 | 0.977 | 1.005 | 0.946 | 0.947 |
| map-unique | 0.954 | 0.953 | 1.140 | 0.911 | 0.896 | 0.910 |
| map-shared | 0.999 | 0.984 | 0.998 | 1.029 | 0.993 | 1.024 |

In this source composition, the current eager both-stores
mode already improves unique integer map relative to off.
The historical 15–16% regression is not reproduced by every
compiler translation unit. Guarded fusion reduces shared
integer-map time by about 5% relative to both-stores. The
shape-proven variant, which also removes checked projections,
takes 53.9% longer than eager both-stores for unique Int map.
Smaller standalone symbol sizes do not imply cheaper linked
execution. The aggressive shape variant is not justified.

The guarded variant improves the disabled-reuse reverse
control and most shared cases, but does not establish a
universal gain. The next comparison must separate projection
elision, shared fallback fusion and native optimizer layout
effects. Do not select a default or drop safeguards based on
this single feasibility run.

[Raw samples](feasibility-timing.json).

```sh
python3 experiments/list-performance/feasibility.py --cpu 4 --pairs 12 --iterations 2048 --output /tmp/list-feasibility.json
```

## Controlled transfer alternatives and decision

The second timing run uses the exact linked Perceus and
Perceus-stores fixture compositions, with 12 serial rotated
pairs, 2,048 transformations per sample and CPU 4. The
[variant details](second-feasibility.md) distinguish checked
projection retention and branch fusion:

- A removes the generic layout/mask guard under a shape proof.
- B checks the shared ordinary two-field case first, then
  retains the original generic helper and fallback.
- C keeps checked projections and a full positive-count layout
  guard. It fuses both unique and shared paths, with ordinary
  acquire/consume fallback rather than checking the mask again.

The original Int-map regression reproduces in both linked
fixtures. The following medians compare each variant to
Perceus off at the same eager reuse policy.

| Fixture | Workload | Drop | Both-stores | A | B | C |
|---|---|---:|---:|---:|---:|---:|
| perceus | append unique | 0.828 | 0.829 | 0.721 | 0.851 | 0.748 |
| perceus | append shared | 1.074 | 1.152 | 0.912 | 0.958 | 0.945 |
| perceus | reverse unique | 0.902 | 0.745 | 0.659 | 0.750 | 0.697 |
| perceus | reverse shared | 0.997 | 1.067 | 0.944 | 0.985 | 0.977 |
| perceus | map-int unique | 1.163 | 1.172 | 1.031 | 0.917 | 0.755 |
| perceus | map-int shared | 1.069 | 1.102 | 0.910 | 0.988 | 0.939 |
| perceus | map unique | 1.028 | 1.035 | 0.999 | 0.904 | 0.860 |
| perceus | map shared | 1.025 | 1.039 | 0.959 | 0.987 | 0.961 |
| perceus-stores | append unique | 0.832 | 0.782 | 0.682 | 0.793 | 0.700 |
| perceus-stores | append shared | 1.075 | 1.057 | 0.894 | 0.926 | 0.892 |
| perceus-stores | reverse unique | 0.714 | 0.704 | 0.656 | 0.707 | 0.741 |
| perceus-stores | reverse shared | 1.093 | 1.100 | 0.981 | 0.990 | 1.004 |
| perceus-stores | map-int unique | 1.245 | 1.238 | 1.042 | 0.922 | 0.736 |
| perceus-stores | map-int shared | 1.126 | 1.120 | 0.922 | 0.969 | 0.952 |
| perceus-stores | map unique | 1.071 | 1.067 | 1.037 | 0.969 | 0.919 |
| perceus-stores | map shared | 1.021 | 1.012 | 0.947 | 0.969 | 0.951 |

C corrects the observed unique integer-map regression in both
fixture compositions. It also reduces overhead for shared
maps and append. A reverse control is slightly slower than
both-stores in one fixture, but remains faster than off.
C is the narrowest measured candidate that keeps a runtime
layout check, checked projections and ordinary fallback.
No unchecked projection or global uniqueness assumption is
justified. [Raw samples](second-timing.json) and
[verification](second-feasibility-verification.json) are retained.

## Retained traversal and callback application

A four-site manual borrowed-traversal variant proves retention
of the source list through known capture-free integer arithmetic
callbacks. It removes two list-node RC operations per Cons:
917,504 in list-heavy, 67,328 in sparse dashboard and 1,155,072
in dense dashboard. The proof is specific to those call sites.
The manual variant pins the incoming root until traversal
returns. A general clone would require interprocedural owner
liveness and callback effect/retirement analysis. The counted
and sanitized evidence is in
[borrowed-feasibility.tar.gz](baseline/borrowed-feasibility.tar.gz).

The repeatable timing results below compare manual variants
to the same eager both baseline. The retained-traversal
variant's gain is small. It does not justify a new compiler
ownership convention or a general assumption about shared
roots and suffixes.

A separate exact callback application fusion matches adjacent
retained applications in final RC. A zero-capture unary PAP
uses its exact all-owned function pointer without an inc/dec
pair on the retained closure. Two adjacent applications of
a zero-capture binary PAP may instead invoke the same exact
function pointer directly, passing both owned arguments.
The intermediate PAP must have no other use. Captured,
curried or unsaturated cases keep their ordinary path.
This optimization requires no callback purity assumption.
See the [proof and counts](callback-feasibility.md).

| Workload | Retained traversal ratio | Callback fusion ratio | Callback PAP allocations removed |
|---|---:|---:|---:|
| list-heavy | 0.962 | 0.872 | 229,376 |
| dashboard-sparse | 0.992 | 0.887 | 30,080 |
| dashboard-dense | 0.987 | 0.889 | 320,768 |

Each of the 12 callback pairs is faster on all three workloads.
The removed PAP allocation is distinct from the removed
temporary signal in the HO destination experiment.
These results justify a conservative compiler prototype for
guarded transfer fusion and retained exact callback fusion.
The retained-traversal clone remains feasibility evidence only.

[Borrowed timing samples](borrowed-timing.json) and
[callback timing samples](callback-timing.json) are preserved.

## Compiler prototype

The compiler now exposes `--list-performance off|transfer|callback|both`
and `RIZZO_LIST_PERFORMANCE`. The default is `off`. Explicit CLI and API
settings override the environment. The reuse, Perceus and typed backend
policies remain independent.

The transfer pass recognizes a contiguous final RC sequence of two distinct
field projections, their increments, and the owning drop or reset. It
requires a stable local owner in a tagged two-field match arm, fresh local
bindings, and no subsequent owner use. The match metadata limits candidate
sites, but does not replace the runtime layout check. The fast path requires
an ordinary two-field object with a positive reference count. A unique owner
transfers both slots and either retains its allocation or frees only the
shell. A shared owner increments the selected children in their original
order, decrements the still-live owner, and returns a null reset token when
required. All other layouts execute the original increment and consume
sequence. The general Perceus helper remains available when selected.

The callback pass recognizes an increment of a retained local closure
immediately followed by its application. A second consecutive application
can qualify if its argument is already a stable local and the intermediate
closure has no subsequent use. The runtime checks for a positive-count,
zero-capture closure with the exact arity and invokes its stored function
pointer. The unary fast path removes the closure increment/decrement pair.
The binary fast path also avoids the intermediate partial application and
transfers both arguments to the same all-owned function entry. All other
cases execute the original application sequence. The optimization introduces
no destination claim, closure layout change or new calling convention.

Both passes preserve the ordinary boxed ABI and the existing RC insertion
and ownership inference. The claim covers well-formed values and finite
successful reactions, not allocation failure, arbitrary native callbacks,
or general productivity. In particular, no observed sharing distribution
is treated as a static proof and no new Boolean singleton invariant is
assumed.

## Actual compiled results

The compiler source revision is `5797a490601a4ab00dc4f9b42272a77283d8c67a`.
The recorded compiler executable SHA-256 begins `b7afc092`. All 408
count profiles pass the original value and cleanup oracles. The profiles
cross the four list modes and Perceus off or both-stores. The pure group
uses two original linked fixtures; the reactive group uses the archived
dashboard and list-heavy application; the HO group crosses scan and ready
blocks with direct and HO destination passing. See
[compiler-matrix.md](compiler-matrix.md) for the scope, commands and
counter definitions.

For 64-element integer map, the original unique path does 128 pointer
increments and 129 pointer decrements. Perceus both-stores reduces this
to 64 and 65. List transfer and callback fusion together reduce it to
zero and one. The shared path retains its required list ownership
operations, but cancels 64 retained callback increment/decrement pairs.
Append and reverse keep the same successful reuse counts; the cheaper
shared path avoids repeating the generic reset lookup. No assumption
that a shared root implies a shared suffix is needed.

| Reactive workload | PAP allocations, Perceus both-stores | With list both | Removed |
|---|---:|---:|---:|
| List-heavy | 458,752 | 229,376 | 229,376 |
| Dashboard sparse | 76,224 | 45,120 | 31,104 |
| Dashboard dense | 779,584 | 426,048 | 353,536 |

The compiler finds more exact binary applications in the dashboard
than the manual list-fold-only variant. Pointer RC operations in the
same event regions fall by 1,204,224, 102,528 and 1,639,680,
respectively. These are counted runtime operations, not estimates from
the instruction or call-site count.

### Native timing

Twelve adjacent AB/BA pairs on CPU 4, GCC O3, with no other benchmark,
build or proof work running in the coordinated lanes. Each pair checks
the original independent oracle. Pure samples time 2,048 transforms of
64-node inputs in batches of 256, excluding setup and checking. All
ratios compare elapsed time, so smaller is better.

| Workload | Original Perceus fixture, both vs original | Stores fixture, both vs original | Stores fixture, both vs prior both-stores |
|---|---:|---:|---:|
| Append unique | 0.756 | 0.702 | 0.909 |
| Append shared | 0.962 | 0.905 | 0.830 |
| Reverse unique | 0.708 | 0.734 | 1.042 |
| Reverse shared | 0.933 | 1.002 | 0.916 |
| Integer map unique | 0.581 | 0.564 | 0.458 |
| Integer map shared | 0.857 | 0.882 | 0.787 |
| String map unique | 0.719 | 0.859 | 0.823 |
| String map shared | 0.889 | 0.952 | 0.929 |

Here both means Perceus both-stores plus list mode both. Original
means Perceus off and list mode off. The prior both-stores integer-map
unique ratios against original were 1.183 and 1.247. Transfer alone
with both-stores takes 0.638 and 0.600 times the prior both-stores
elapsed time. The combined list mode takes 0.508 and 0.458. Thus
the measured integer-map regression is reversed. The residual generic
mask and shared fallback are material costs. Avoiding the retained
closure application overhead also matters. This does not imply that
each removed instruction has a fixed cycle cost. Unique reverse in the
stores fixture remains 4.2% slower than prior both-stores, although it
is faster than original. Shared reverse is effectively neutral against
original in that fixture.

| Reactive workload | Transfer vs prior both-stores | Callback vs prior both-stores | Both vs prior both-stores | Both vs original |
|---|---:|---:|---:|---:|
| List-heavy | 0.964 | 0.876 | 0.838 | 0.846 |
| Dashboard sparse | 0.978 | 0.899 | 0.876 | 0.886 |
| Dashboard dense | 0.960 | 0.894 | 0.863 | 0.861 |

These are independent paired comparisons, not products of separately
estimated ratios. Callback fusion accounts for most of the reactive
gain. The temporary borrowed-traversal study remains a negative
implementation decision: its incremental gain does not warrant a
second ownership convention.

### Wasm timing

The same actual compiler generates the Perceus fixture compiled with
Emscripten O3 and executed in Node. The first 12-pair run uses 2,048
transforms per sample and has substantial short-sample variability.
A second 12-pair run uses 32,768 transforms per sample, otherwise the
same executable, CPU 4, batch size and AB/BA procedure. Every timed
result has the expected digest. The longer samples have median
intervals of 23 to 114 ms.

| Workload | List both vs off, Perceus off | List both vs off, Perceus both-stores |
|---|---:|---:|
| Append unique | 0.500 | 0.972 |
| Append shared | 0.842 | 0.801 |
| Reverse unique | 0.575 | 0.950 |
| Reverse shared | 0.895 | 0.877 |
| Integer map unique | 0.584 | 0.914 |
| Integer map shared | 0.841 | 0.817 |
| String map unique | 0.767 | 0.993 |
| String map shared | 0.902 | 0.893 |

The latter two columns use independent pairings at fixed Perceus mode.
The longer samples support list optimization in Wasm as well, with
smaller marginal gains when Perceus is already active. They do not
establish browser timing or Wasm reactive performance. The initial
short samples remain in the archive, including the off/shared-reverse
regression which did not reproduce in the longer sample.

The [Wasm timing runner](wasm-timing.py) prepares verified executables.
The longer repeat uses its same timing function with
`MODES = ("off", "both")`, `pairs=12`, `iterations=32768`,
`batch=256` and CPU 4. The complete raw pairs, execution orders
for native, compiler hashes, timing commands and logs are preserved
in [compiler-timing.tar.gz](compiler-timing.tar.gz). The counts are
[ pure ](compiler-pure-counts.json.gz),
[reactive](compiler-reactive-counts.json.gz) and
[HO](compiler-ho-counts.json.gz).

## Higher-order destination recommendation

The original 1.127 sparse managed-list scan result was not stable.
The first 24-pair repeat of the original code gave 0.988. The actual
compiler matrix gives 1.000 for the unoptimized list mode and 1.002 for
the combined list mode. A separate 24-pair repeat gives the results
below. All ratios compare HO to direct destination at the same compiler
mode and scheduler.

| Case | Scan, original | Scan, combined list | Ready blocks, original | Ready blocks, combined list |
|---|---:|---:|---:|---:|
| Managed list sparse | 1.004 | 1.015 | 0.909 | 0.881 |
| Managed list dense | 0.979 | 0.933 | 0.903 | 0.888 |
| Managed list dormant | 1.024 | 1.043 | 0.978 | 1.002 |
| Stock map/scan sparse | 1.030 | 1.021 | 0.974 | 0.985 |
| Stock map/scan dormant | 1.034 | 1.025 | 1.060 | 1.031 |

The ready-block dormant samples are only 2 to 3 microseconds for the
whole 64-event run, so their ratios should not drive a policy change.
One adverse stock map/scan case with Perceus both-stores and list mode
off has a 1.937 scan ratio in the 24-pair repeat, compared with 0.996
on ready blocks. It has no new HO destination hit or allocation
difference. The actual compiler scan direct binary inlines the
outer tick dispatch and the HO binary calls `rz_ticked.isra.0` for
every visited signal. The update stack reservation changes from
0x98 to 0x118 bytes. See
[compiler-scan-assembly.txt.gz](compiler-scan-assembly.txt.gz).
As with the original sparse result, the code is different even on
dormant visits; exact cycle attribution remains unestablished.

The optimized direct path is substantially faster on managed lists.
On the ready-block scheduler, it takes 0.801 times original direct
elapsed time for sparse and 0.776 for dense. But it cannot remove
the temporary result signal. The independent optimized HO/direct
pairs still take 0.865 and 0.886 in the first run, and 0.881 and
0.888 in the repeat. The allocation counters separate the mechanisms:

| Ready blocks | Original direct requests | Optimized direct requests | Optimized HO requests |
|---|---:|---:|---:|
| Managed list sparse | 36,864 | 28,672 | 26,624 |
| Managed list dense | 1,179,648 | 917,504 | 851,968 |

Dense list callback fusion eliminates 262,144 PAP allocations.
HO then eliminates another 65,536 temporary signal allocations
and their associated ready-block insertion and removal work. The
optimized dense HO requests total 30,932,992 bytes versus
45,088,768 bytes for original direct. The stock map/scan workload
already has all direct destination hits, so HO saves no additional
allocations there.

**Recommendation.** For a future configuration in which both destination
passing and scheduler 4 are selected, enable root-only HO forwarding by
default, retaining an explicit `-DRZ_HEAP_DESTINATION_HO=0` override.
Keep it off by default for scan and other unverified schedulers. This
recommendation applies to the narrow existing forwarding convention and
the measured workloads. The stock ready-block controls are approximately
neutral, and the managed-list improvement persists after optimizing the
boxed baseline. It does not justify general higher-order recursive
forwarding or a global default change. This experiment changes neither
published default nor existing destination flags.

## Verification

* Native suite: 187 tests passed in each of off, both and combined
  hybrid/both-stores/int modes. All 14 valid fixture C outputs are
  byte-identical to the pinned baseline with list mode off.
* Native differential: 60 deterministic traces, 60 nested-step rejection
  checks, 72 sanitizer churn runs of 20,000 inputs, 35 effect checks
  and 10 scheduler probes passed. All compared traces match and teardown
  checks pass. See [native-verification.tar.gz](native-verification.tar.gz).
* The [compiler regression](compiler-regression.md) passes 16 emitted-C
  checks and 64 ASan/UBSan configurations across reuse policies,
  schedulers and destination configurations. It includes shared suffixes,
  managed captures, aliases, effectful callbacks and ordinary signal
  retirement.
* Actual web compilation and tests pass in standalone and combined
  hybrid/both-stores/int, scheduler 4, destination and HO configurations.
  Each passes 35 Chromium tests, the ABI and spreadsheet oracles.
  Eight additional Wasm regression configurations pass both ordinary
  and sanitizer runs. All 64 Wasm benchmark oracles pass with native
  digests. See [wasm-verification.tar.gz](wasm-verification.tar.gz).

These checks support the opt-in research changes. They are not a proof
of general semantic equivalence, stack bounds, or performance beyond the
tested programs. No published default, remote branch or deployment changes.

## Independent Council review

Astra and Sol independently reviewed `b2453d9` against `739a2c4`
using the same implementation, archived counts and raw sample records.
Both scored 9.5/10 and found no compiler correctness blocker.
They independently confirmed the medians and the conditional future HO
default recommendation.

Both reviewers identified a verification gap: the first Wasm regression
archive used an earlier version of the fixture. Sol also requested a
separate CLI precedence record. The follow-up uses the unchanged
compiler and runtime at the reviewed source revision and the final
expanded native regression sources. All eight Wasm configurations pass
again, normally and with ASan and leak detection, including the
three-field and borrowed-record controls. Explicit CLI settings produce
the same C as the equivalent environment selections, override conflicting
and invalid environment values, and reject invalid unoverridden
environment values and invalid CLI values with exit code 2.

The [follow-up archive](council-followup.tar.gz) retains the exact source
and compiler hashes, emitted C, Wasm artifact hashes, ordinary and
sanitizer logs, and CLI precedence log. No compiler or runtime change
was necessary. The reviewed implementation and measured artifacts
remain unchanged. The 9.0 acceptance target was met by both reviewers.

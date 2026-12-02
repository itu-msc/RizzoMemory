# Hybrid eager and drop-guided reuse

This experiment starts at `eac2545`. It investigates a concrete
allocation regression in the combined dashboard experiment. The local
Git object `5c7d403` contains its report and the compressed native,
Wasm and sanitizer counts. All reference source and evidence in this
study are read through Git objects or temporary archives, not by editing
the companion worktree.

## Existing evidence

The dashboard retains two selectable inputs per panel, reconstructs a
bounded immutable history using list append and recursive take, maps
that history and combines it with a shared adjustment. The combined
scheduler variant holds ready blocks, deferral, singleton stable-tail
refresh and destination passing enabled, with channel heads off.
The original count run identifies `f540a81`. At that configuration:

| Workload | Eager malloc | Guided malloc | Disabled malloc | Eager unique object resets | Guided unique object resets |
|---|---:|---:|---:|---:|---:|
| Sparse dashboard | 145,408 | 146,432 | 152,576 | 7,168 | 6,144 |
| Dense dashboard | 2,037,120 | 2,038,656 | 2,519,424 | 482,304 | 480,768 |
| Todo | 12,203 | 12,203 | 12,203 | 0 | 0 |
| Counter/list FRP | 9,696 | 9,600 | 9,888 | 192 | 288 |

Guided raises dashboard malloc requests by exactly 1,024 and 1,536
respectively, equal to the loss of successful ordinary constructor
reuse. It also removes all 2,048/65,536 failed signal resets and
reduces failed object resets on these workloads. The FRP control
instead gains 96 successful object reuses. These totals do not by
themselves establish which compiler sites are responsible.

All existing compiler reuse modes infer ownership signatures on the
same eager-transformed IR. They differ in the placement of reset/reuse,
not in the borrowed/owned parameter convention. Guided searches after
actual last-use drops, requires a positive proven field count, and
stops at branches, returns or other reset/reuse pairs. Eager chooses
pairs before RC insertion and can match zero-field constructors or
different branch-local destinations. Therefore neither policy is
uniformly more effective.

The goal is not a profile-driven runtime guess or a global default
change. A hybrid must preserve useful eager pairs whenever a failure
is only observed, not proved. It may remove a reset only if the
compiler can establish its result is null or that its storage
cannot be reused, or add a proven guided pair at the original drop
without conflicting with retained eager tokens. Existing signals
must retire and reinsert at their original ownership boundaries.
Borrowing, PAP ownership wrappers, boxed representations, layout,
structural equality and effect order remain unchanged.

The empirical correctness scope is well-formed typed programs with
finite successful evaluations and reactions. General productivity
and arbitrary native stack bounds are not implied.

## Site attribution

The counted dashboard was compiled using both the archived combined
compiler and the unmodified compiler at `eac2545`. Both reproduce
the recorded event-region counters, output digests and cleanup for
scheduler 4 and the combined runtime. The site profiler identifies
exactly one allocation difference between eager and guided in all
four configurations.

| Site | Eager unique resets, sparse / dense | Eager shared resets, sparse / dense | Guided extra mallocs, sparse / dense |
|---|---:|---:|---:|
| `list_append`, Cons | 3,584 / 256,768 | 0 / 0 | 0 / 0 |
| `list_map`, Nil | 0 / 0 | 1,024 / 32,768 | 0 / 0 |
| `list_map`, Cons | 0 / 0 | 3,584 / 256,768 | 0 / 0 |
| `map`, Signal | 0 / 0 | 1,024 / 32,768 | 0 / 0 |
| `scan`, Signal | 0 / 0 | 1,024 / 32,768 | 0 / 0 |
| `dashboard_take`, comparison on stopping branch | 0 / 0 | 0 / 31,232 | 0 / 0 |
| `dashboard_take`, Nil | 1,024 / 1,536 | 0 / 0 | 1,024 / 1,536 |
| `dashboard_take`, comparison on continuing branch | 0 / 0 | 2,560 / 224,000 | 0 / 0 |
| `dashboard_take`, Cons | 2,560 / 224,000 | 0 / 0 | 0 / 0 |

The empty-list branch of `dashboard_take(xs, n)` owns `xs` and
borrows `n`. Eager resets `xs` and reuses the allocation for
`Ctor0()`. Its reference count is exactly one on every measured
visit. Guided excludes all zero-field shapes in `positive_size`,
so it drops the old Nil and allocates a new Nil at the same result
binding. The ordinary allocated Nil is not a static Boolean singleton.

Eager performs two failed signal resets per active panel per event:
the owning Tail constructor already retains the source signal. It
also attempts resets on static comparison results. Observed shared
list resets do not imply that the same sites must fail for all inputs.

The full per-site event counters are in
[attribution/sites-events.tsv.gz](attribution/sites-events.tsv.gz).
The [RC dumps](attribution/) retain the exact ownership, reset and
reuse instructions. The archived counter inputs and validation script
can regenerate the table without running the compiler:

```sh
tmp=$(mktemp -d)
tar -xzf experiments/hybrid-reuse/attribution/site-inputs.tar.gz -C "$tmp"
cp experiments/hybrid-reuse/attribution/summarize.py "$tmp"
python3 "$tmp/summarize.py"
gzip -dc experiments/hybrid-reuse/attribution/sites-events.tsv.gz | diff - "$tmp/sites-events.tsv"
```

## Hybrid policy

The opt-in compiler policy starts with counted eager IR and retains
the existing ownership signatures. It validates reset groups across
branches. A retained reset token has one consuming reuse on each
returning branch and cannot escape as an ordinary value. Incomplete
groups instead use ordinary drops and constructors. This restriction
can lose eager reuse outside the measured cases, so it is not a claim
that hybrid always allocates at most as much as eager.

The pass removes an adjacent increment and reset when a proven
positive-size constructor still owns the original reference. It also
handles the exact increment, owning one-field constructor, reset
sequence that occurs in recursive signal combinators. The latter
transfers the original owned reference directly into the constructor.
Neither rule uses observed refcounts as proof. All associated
constructors use ordinary allocation rather than a reuse call with a
known null token. The pass retains complete eager pairs on Boolean
results, including known builtin comparisons. Static pointer storage
does not prove a reset will return null, because the runtime does not
enforce immutable singleton reference counts.

Finally, the existing guided search can recover unpaired drops when
no eager token is outstanding, using its positive-size and straight-line
constraints. No runtime representation or scheduling operation changes.

## Counted comparison

All 80 profiles passed their value and update-mask oracles. All 60
historical policy profiles match every archived phase count, scheduler
delta, configuration and output digest. The new hybrid profiles match
the observable results and leave no live allocations after teardown.
Both scheduler 4 and the archived combined runtime were tested.
These are the combined runtime event-region counts with Perceus off:

| Workload | Eager mallocs | Guided mallocs | Hybrid mallocs | Disabled mallocs |
|---|---:|---:|---:|---:|
| mk-sparse | 14,336 | 14,336 | 14,336 | 14,336 |
| mk-dense | 458,752 | 458,752 | 458,752 | 458,752 |
| map-sparse | 32,256 | 32,256 | 32,256 | 32,256 |
| map-dense | 1,032,192 | 1,032,192 | 1,032,192 | 1,032,192 |
| mixed | 198,912 | 198,912 | 198,912 | 209,664 |
| list-heavy | 1,290,240 | 1,290,240 | 1,290,240 | 1,290,240 |
| dashboard-sparse | 145,408 | 146,432 | 145,408 | 152,576 |
| dashboard-dense | 2,037,120 | 2,038,656 | 2,037,120 | 2,519,424 |
| todo | 12,203 | 12,203 | 12,203 | 12,203 |
| web-frp | 9,696 | 9,600 | 9,696 | 9,888 |

The dashboard hybrid retains every eager successful object reuse and
removes the statically futile signal resets. Successful
object resets below exclude the runtime's builtin reuse.

| Workload | Policy | Successful object resets | Failed object resets | Failed signal resets | Pointer increments | Pointer decrements |
|---|---|---:|---:|---:|---:|---:|
| Sparse dashboard | Eager | 7,168 | 7,168 | 2,048 | 273,344 | 421,824 |
| | Guided | 6,144 | 3,584 | 0 | 271,296 | 420,800 |
| | Hybrid | 7,168 | 7,168 | 0 | 271,296 | 419,776 |
| | Disabled | 0 | 0 | 0 | 271,296 | 426,944 |
| Dense dashboard | Eager | 482,304 | 544,768 | 65,536 | 3,850,688 | 6,190,144 |
| | Guided | 480,768 | 256,768 | 0 | 3,785,152 | 6,126,144 |
| | Hybrid | 482,304 | 544,768 | 0 | 3,785,152 | 6,124,608 |
| | Disabled | 0 | 0 | 0 | 3,785,152 | 6,606,912 |

Hybrid removes 114,688 failed signal resets and the corresponding
increments in dense map. Hybrid and guided have the same mixed
allocation and RC counts, but hybrid executes 640 more failed
object resets. It retains 28,672 more failed object resets than
guided in the list-heavy case and 288,000 more in dense dashboard.
These are the retained shared-list and Boolean sites. A single
observed refcount distribution is not a static ownership proof. Hybrid also misses guided's 96
additional successful reuses in web-frp. Retaining eager groups can
block alternative guided matches. We do not resolve the conflict
using a workload-specific guess.

The count result records the source and generated C hashes,
configuration, individual phase counts and exact archived comparison
in [bench-counts.json.gz](bench-counts.json.gz). Reproduce using the
active OCaml toolchain and a built compiler:

```sh
opam exec -- dune build
python3 experiments/hybrid-reuse/bench.py --output /tmp/hybrid-counts.json
```

The Council revision retains the complete Boolean reset groups
that the first prototype pruned. All 80 profiles passed again; 74
profiles are identical to the first run and six differ only in
failed object reset counts. The comparison covers both runtime
modes for mixed, sparse dashboard and dense dashboard. Generated
C for all historical compiler modes is unchanged. See
[council-count-comparison.txt](council-count-comparison.txt).
The first results remain at `7c0f5df`.

Do not infer a speedup from allocation or RC counts alone.

## Correctness checks

The compiler build and native suite passed 186/186 tests in each of
default, hybrid, and hybrid with Perceus both-stores. All three configurations
passed all 12 scheduler differential modes and the three
20,000-input sanitizer seeds. The original three reuse modes
generated byte-identical C to the pinned `eac2545` compiler for 21
successful source inputs each. Explicit CLI selection overrides the
environment, and the unconfigured mode is still eager.

The independent [regression](regression.py) compares the complete
ownership signatures and exact RC decisions for all four policies.
The 32 ASan/UBSan native runs cover scheduler 0 and 4, destination
off and on, and five- and six-field signal layouts. The controls
include unique and shared ordinary constructors, map with and without
pattern matching, stopping and continuing signals, lists, pair
reconstruction and branching immutable trees, type-known return
shapes, globals, borrowed and owned PAPs, structural equality, signal
retirement before a callback and cross-layout reuse. An incomplete
eager token group is inspected statically; the native control
executes the supported hybrid, guided and disabled policies only.
A second matrix covers all 24 combinations of hybrid with Perceus
off and both-stores, scheduler 0/3/4, destination off/on and both
signal layouts. Both matrices use the same final regression source.

Actual compiler-to-Wasm tests passed in three configurations:
hybrid with the default runtime, hybrid with scheduler 4 and
destination passing, and the latter with Perceus both-stores.
Each passed the Wasm ABI and spreadsheet oracles, 35 Chromium tests
and direct nested and Todo lifecycle checks. The lifecycle checks
return zero live signals or nodes. The two combined builds report
scheduler mode 4. Generated web C is byte-identical to the first
run. The separate compiler regression witness verifies that the
revised policy retains the Boolean groups.

Retained evidence: [native logs and hashes](native-verification.tar.gz),
[regression transcript](regression-verification.txt) and
[Wasm/browser logs and generated C comparisons](web-verification.tar.gz).

Reproduce the native entry points with the active toolchain:

```sh
opam exec -- dune runtest --force
RIZZO_REUSE_MODE=hybrid opam exec -- dune runtest --force
RIZZO_REUSE_MODE=hybrid opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/hybrid-reuse/regression.py
```

The representation and scheduler obligations are the same as for
eager and guided reuse. The hybrid-specific proof obligations are:
a complete token group has exactly one consuming reuse per successful
returning path; no token is used as a boxed value; any discarded group
restores the same source decrement at its original position; a
removed increment/reset pair has a distinct live ownership reference
throughout the sequence. The compiler retains complete Boolean reset
groups and does not depend on a singleton ownership invariant. It
does not change the runtime representation or inherited ownership
obligations of those groups.
The guided fill must retain its original drop location and capacity
constraints. These obligations are design arguments and empirical
checks, not a machine-checked semantic refinement proof.

## Serial timing

The native O3 timing run used 12 paired repetitions on CPU 4 after
all local correctness builds and the companion lane had finished.
Each of the 80 variants ran once per repetition, with rotated and
reversed order. The timed builds contain no allocation counters.
All counted results and generated C hashes match the earlier
count-only run exactly. Ratios compare the paired run mean per event;
less than 1 is faster. The nearest-rank p95 with 12 samples is the
largest observed ratio.

| Workload | Scheduler 4 hybrid/eager median (p95) | Combined hybrid/eager median (p95) | Combined hybrid/guided median | Combined hybrid/disabled median |
|---|---:|---:|---:|---:|
| mk-sparse | 1.021 (1.118) | 1.018 (1.049) | 0.981 | 0.987 |
| mk-dense | 1.001 (1.054) | 1.006 (1.045) | 1.000 | 1.011 |
| map-sparse | 0.987 (1.125) | 0.971 (1.028) | 0.986 | 0.994 |
| map-dense | 0.984 (1.177) | 0.990 (0.997) | 0.998 | 0.990 |
| mixed | 0.995 (1.049) | 0.985 (1.081) | 1.006 | 0.979 |
| list-heavy | 1.009 (1.026) | 0.985 (1.012) | 1.004 | 1.013 |
| dashboard-sparse | 0.975 (1.023) | 1.016 (1.133) | 1.017 | 0.986 |
| dashboard-dense | 1.007 (1.056) | 0.991 (1.009) | 1.000 | 0.965 |
| todo | 1.003 (1.687) | 0.986 (1.250) | 1.009 | 1.008 |
| web-frp | 0.989 (1.297) | 0.986 (1.408) | 1.014 | 1.014 |

The dense dashboard combined median is 0.9% lower than eager, but
the maximum measured ratio is 1.009. Sparse dashboard is 1.6% slower
at the median with the combined runtime. All 12 dense map combined
ratios are below one, with a 1.0% median reduction. Other workloads
and scheduler configurations show smaller or inconsistent changes.
Even the allocation-identical mk controls show variation. The small
Todo and FRP cases have particularly noisy tails. No consistent
general elapsed-time advantage is established.

The result is positive for allocation preservation and static
avoidance of unnecessary reset/RC operations, not for demonstrated
general speedup. Keep eager as the default and hybrid as a research
mode. The FRP and shared-list results show why the compiler cannot
select a universally superior policy from these measurements.

The raw samples are in [timing.json.gz](timing.json.gz). Reproduce
serially with an otherwise quiet machine:

```sh
python3 experiments/hybrid-reuse/bench.py --output /tmp/hybrid-timing.json --repetitions 12 --cpu 4
```

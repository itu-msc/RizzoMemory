# Perceus drop and reuse specialization

This experiment starts at local revision `9d09006`. The previous
frame-limited experiment changes *which* allocation pairs the compiler
selects. This experiment asks a different question: can a selected drop or
reset transfer owned constructor children without incrementing their
reference counts and then decrementing them again?

## Sources and baseline

Alex Reinking, Ningning Xie, Leonardo de Moura and Daan Leijen,
[Perceus: Garbage Free Reference Counting with Reuse](https://doi.org/10.1145/3453483.3454032),
PLDI 2021, [published paper](https://www.microsoft.com/en-us/research/wp-content/uploads/2021/06/perceus-pldi21.pdf).
Section 2.3 decomposes a drop into its unique and shared cases, then cancels
matched child duplication and destruction on the unique path. Section 2.4
applies the same idea to reset/reuse. Section 2.5 avoids stores to
unchanged fields. These are distinct transformations. The earlier
[Lorenzen and Leijen 2022 experiment](../frame-limited/README.md) selects
reuse after duplication and drop insertion instead.

[Rizzo issue #9](https://github.com/itu-msc/RizzoMemory/issues/9) describes
a concrete `Int -> Option Int` function whose borrowed integer argument
still gets an increment when placed into a constructor. It also mentions
static nullary constructors. In the current runtime, Int, Unit and Channel
values use an integer box, and literal strings use a non-owning static
character pointer in a distinct box kind, but
general strings may be heap objects. Bool uses static pointer boxes.
The never singleton has an exceptional integer-kind pointer box in
RZ_NEVER, and pointer-kind boxes in heap sentinels. Raw pointer RC does
not make either static counter immutable. List Nil and other ordinary
nullary constructors can be heap allocated. Omission based on the zero-field tag alone is not justified.

The current RC insertion already transfers a reference at its last owned
use. Its borrowing inference allows read-only callers to avoid ownership
transfer, and projections of borrowed owners are borrowed for their
lifetime. Owned projections still increment the child and subsequently
drop or reset the parent, which decrements all of its children if unique.
The compiler must distinguish these balanced operations from reference
counts for shared owners, because shared owners retain their children.

Rizzo signals are not ordinary two-field constructors. The signal
allocation also contains heap links and bookkeeping; debug builds have
six physical slots rather than five. Removing a signal must unlink it
before releasing its children. There is no proposal here to bypass that
logic or to treat signal tail/watch values as ordinary projections.

## Baseline opportunity

The pinned compiler produced 20 cases per reuse policy, including unique
and shared 64-node list workloads, record/tuple/tree transformations, a
borrow-then-swap control, and four compiled reactive workloads. The
[baseline data](baseline.json) includes generated RC snippets, exact
candidate C sites and counted dynamic operations. Counting is separate from
timing. Each candidate consists of contiguous owned projections and their
increments, followed by the parent's drop or reset. The profile observes
the runtime parent reference count and distinguishes pointer children,
immediates and shared parents. All value/shape oracles and digests match
across the three existing reuse policies.

Selected drop-guided baseline counts:

| Workload | Unique parent sites executed | Transferable pointer fields | Shared parent sites executed | Generated immediate RC calls |
|---|---:|---:|---:|---:|
| list map, unique | 64 | 128 | 0 | 0 |
| list map, shared | 0 | 0 | 64 | 0 |
| int list map, unique | 64 | 64 | 0 | 128 |
| int list map, shared | 0 | 0 | 64 | 128 |
| list append, unique | 64 | 128 | 0 | 0 |
| list reverse, unique | 64 | 128 | 0 | 0 |
| record swap, unique | 1 | 2 | 0 | 0 |
| tree, unique | 63 | 94 | 0 | 0 |
| mk signal | 0 | 0 | 0 | 10,752 |
| map signal | 0 | 0 | 0 | 25,088 |
| list-heavy signal | 0 | 0 | 57,344 | 175,616 |
| reactive mixed | 3,200 | 3,968 | 0 | 27,744 |

Each transferable pointer field represents one increment and one
decrement that can be eliminated. The dynamic immediate count is an
upper bound on generated no-op RC calls; it is not a static type proof.
Native optimization can already inline some of these calls or remove
their tag checks. The type-directed pass must not use these observed
values as facts at compilation time.

The unique list workloads justify a narrow prototype. Shared cases and
the mostly shared reactive workloads are negative controls. The list
append and reverse sites also forward the original head unchanged to the
reused constructor. That suggests up to one redundant field store per
unique Cons reset (64 in the positive control), but skipping stores is a
separate §2.5 transformation and is not required to eliminate the
balanced reference counts. It would require preserving proof of a
selected reset token and matching source/destination fields through
intervening code, including safe fallback for other source layouts.

## Prototype

Use the compiler flag `--perceus off|drop|immediate|both` or environment
variable `RIZZO_PERCEUS`. The default remains off and an explicit flag
takes precedence. The reuse and destination policy settings are independent.

### Ordinary constructor drop specialization

The backend recognizes the final RC sequence, after the selected reuse
policy and ownership inference. It accepts distinct field indices in
0..63 from one local parent, each with an immediately matching increment
if that field transfers ownership. It must end at a final drop or reset
of the same parent. Pure projections without an increment can occur in
the sequence, but at least one child increment is required. There can
be no intervening call, allocation, unrelated RC operation or branch.
The parent cannot occur later or name a global or function.

The generated code evaluates the projections and calls a runtime helper
at the original drop/reset site. The helper requires an ordinary object
with RC exactly one and validates its physical field count and transfer
mask. Each selected slot's existing owned reference becomes the projected
variable's reference. It drops the other slots in index order, then
frees the object or retains its shell as the existing reset token.
Complete field transfer avoids traversing the children. Shared owners,
signals, strings, PAPs, static nonpositive counters and unsupported field
counts use the original increments, in sequence, then the original
drop/reset. The original reset/reuse pairing and field writes remain
unchanged, including the destination passing fallback.

The representation and heap scheduler are unchanged. Selected slots are
identified by index rather than pointer identity, since two slots can
hold separate references to the same object. Extra increments for
multiple later uses of a projected variable are untouched. A discarded
signal child still retires at the original drop. A signal parent always
uses its original runtime operation, including scheduler unlinking.
No optimization crosses a callback or changes observable evaluation
order. The argument assumes well-formed Rizzo values and correct ownership
insertion; it does not establish functional equivalence for arbitrary C
hosts, allocation failure, debug allocator traces or malformed values.

### Immediate-value RC omission

Issue #9 is addressed by a separate post-RC pass. The compiler consults
typed source declarations only when the original lowered top-level name
tuple survives the later transformations by identity, and the function
parameter count and position agree with the final RC declaration.
No synthetic lifted annotation is trusted. Known builtin types seed
additional facts. Exact saturated calls, literals, known tuple projections
and signal head projections supply local facts. A local binding with
unknown representation masks an earlier fact of the same name. Only
known Int, Unit, Channel and literal-string boxes lose increment or
decrement instructions. Other values, including general strings, booleans,
nullary constructors, unknown polymorphic values and indirect results,
remain unchanged. Borrowing signatures, ownership wrappers, runtime ABI
and representation are unchanged.

The specialization is conservative: it does not preserve every original
typed local annotation through lambda lifting, inference or pattern
lowering, does not monomorphize polymorphic functions, and does not infer
all wrapper argument types. This leaves opportunities even on known
integer workloads. A proof of the transformation must establish that
each erased operation sees a nonpointer representation on every
execution, that each transferred field owns a distinct reference, that
the unique and shared paths have equivalent owned values and persistent
heap state, and that publication and effects occur in the original
order. The experiment supplies tests and counts, not a formal C or Lean
verification.

## Compiled immediate controls

The retained `immediate.rizz` fixture includes the issue #9 integer
argument, concrete call results, builtin results, Unit, channel IDs,
global values, tuple and signal projections. It also includes shadowed
globals, polymorphic and indirect results, Bool, allocated strings, Nil
and a function whose arity changes during lambda normalization. Run
`bash experiments/perceus/check-immediate.sh` in the active OCaml
environment. Each of the three reuse policies removes exactly 14
emitted RC operations in the nine positive functions and retains all RC
operations in the ten negative functions. All six fixture executables
compile and exit successfully.

## Counted comparison

[counts.json](counts.json) compares the four Perceus modes under eager
and drop-guided reuse, scheduler 4, destination disabled. All 160
case-policy pairs match the independent value oracles. All 40 off
profiles match the pinned pre-edit baseline, including generated C
and executed counters. Instrumented runs count the runtime helper's
actual unique and shared paths separately, not a predicted hit count.

Selected drop-guided results, event phase for reactive cases:

| Workload | Raw pointer RC calls, off | Raw pointer RC calls, drop | Generated immediate RC, off | Generated immediate RC, immediate |
|---|---:|---:|---:|---:|
| Unique map strings | 450 | 194 | 0 | 0 |
| Shared map strings | 386 | 386 | 0 | 0 |
| Unique map Int | 258 | 130 | 128 | 128 |
| Unique append | 258 | 2 | 0 | 0 |
| Unique reverse | 387 | 131 | 0 | 0 |
| Unique tree | 220 | 32 | 0 | 0 |
| mk signal | 68,096 | 68,096 | 10,752 | 10,752 |
| map signal | 146,944 | 146,944 | 25,088 | 21,504 |
| list-heavy signal | 670,208 | 670,208 | 175,616 | 175,616 |
| mixed | 256,640 | 248,192 | 27,744 | 26,528 |

The mixed run takes 3,200 unique paths, transfers 3,968 pointer slots
and eliminates 8,448 raw pointer RC operations (7,936 paired child
operations and 512 parent decrements replaced by direct frees).
The shared list-heavy run takes 57,344 shared fallbacks and no unique
paths. The combined mode reduces the integer map's generated immediate
calls by 64 through the drop helper, not through static type elimination.
The static immediate pass removes 3,584 generated no-op calls in
map-signal and 1,216 in mixed. It cannot make the polymorphic list
function monomorphic, and the known immediate calls observed in the
mk and list-heavy cases remain. The dynamic baseline's count of
immediate calls was an upper bound, not an estimate of what this
limited type analysis could remove.

Run the counted comparison in an active toolchain:

```bash
python3 experiments/perceus/bench.py --output /tmp/perceus-counts.json
```

The [combined count run](combined-counts.json) enabled destination
passing with drop-guided reuse and scheduler 4. All 16 reactive
case-mode pairs passed. The Perceus savings relative to destination
passing alone were identical: 8,448 raw pointer operations in mixed,
3,584 generated immediate operations in map-signal and 1,216 in mixed.
No new unique paths appeared in mk or list-heavy.

The [native regression](regression.py) checks the actual generated C
and runs 96 ASan/UBSan configurations with leak detection. It spans
all four Perceus modes, all three reuse policies, schedulers 0 and 4,
destination passing off and on, and both signal layouts. It checks
aliasing across physical slots, repeated projections and output
arguments, shared fallback, partial transfer and immediate signal
unlink before the next effectful callback, structural equality,
PAPs and globals. Every drop-enabled configuration observes 11
unique transfers, 11 shared fallbacks and four signal-parent
fallbacks. See [the transcript](regression-verification.txt).

## Actual entry-point verification

The [verification record](verification.json) records source and test log
hashes. All 186 native compiler tests pass under the default, Perceus both
and Perceus both plus drop-guided reuse. The existing differential and
ASan/UBSan scheduler suite passes all three configurations. All 180 traces
match byte for byte, including the three 20,000-input seeds. Default and
explicit off generated C match the pinned reference for all three reuse
policies. CLI and environment selection and invalid-value rejection were
checked.

The actual web compiler entry point passes in eager/Perceus both and in
drop-guided/Perceus both plus scheduler 4 and destination passing.
Both pass the Wasm ABI, 20,480 signed updates, 190 list transitions,
898 spreadsheet batches per engine variant and all 35 Chromium tests.
Cleanup assertions pass. Generated web C contains 16 and 18 guarded
specialization sites respectively. The immediate pass removes 47 emitted
increments and 25 emitted decrements in each configuration. These static
sites demonstrate activation, not unique-path hit frequency. Supplementary
nested-model checks pass ten two-instance lifetimes and zero live signals.

Commands in the active OCaml and Emscripten environments:

```bash
opam exec -- dune runtest --force
RIZZO_PERCEUS=both opam exec -- dune runtest --force
RIZZO_PERCEUS=both RIZZO_REUSE_MODE=drop-guided opam exec -- dune runtest --force
RIZZO_PERCEUS=both opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/perceus/regression.py
RIZZO_PERCEUS=both npm --prefix web test
RIZZO_PERCEUS=both RIZZO_REUSE_MODE=drop-guided RZ_HEAP_SCHEDULER=4 \
  EMCC_CFLAGS='-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1' npm --prefix web test
```

The combined browser test used an equivalent temporary EMCC wrapper that
passed the C defines to each invocation.

## Timing

[timing.json](timing.json) contains 12 paired, serial repetitions per
workload across all eight compiler variants, at `cde4c63`. Each variant
has the same allocation/output oracle and generated C hashes as the
count-only comparison. Uninstrumented GCC 14.2 `-O3` binaries ran on
CPU 5 of the Ryzen 5 8600G. The window was 21:34:45 to 21:35:28 CET on
December 2, 2026. The combined lane explicitly paused heavy work before
this window and was released after it. The pure workload batches 256
inputs, times only the compiled transformation and checks every output
and retained input outside the timed region. Each sample aggregates
1,024 transformations. The reactive driver times only `rz_step` for
the same sparse, dense, mixed and list-heavy cases used in the previous
destination experiment.

Paired median time ratios, each relative to off at the same reuse
policy. A value below 1.0 means faster. Full individual samples and p95
ratios are in the timing JSON. With 12 repetitions, the nearest-rank
p95 equals the largest observed paired ratio.

| Workload | Eager drop | Eager immediate | Eager both | Guided drop | Guided immediate | Guided both |
|---|---:|---:|---:|---:|---:|---:|
| Unique string map | 1.024 | 1.007 | 1.054 | 1.043 | 1.009 | 1.063 |
| Shared string map | 1.024 | 1.002 | 1.029 | 1.049 | 1.006 | 1.048 |
| Unique Int map | 1.156 | 0.987 | 1.170 | 1.158 | 1.009 | 1.161 |
| Unique append | 0.821 | 0.994 | 0.828 | 0.832 | 0.996 | 0.820 |
| Shared append | 1.068 | 0.985 | 1.024 | 0.972 | 0.958 | 0.969 |
| Unique reverse | 0.906 | 1.004 | 0.913 | 0.911 | 1.024 | 0.917 |
| Unique tree | 0.892 | 0.858 | 0.882 | 1.008 | 0.989 | 0.989 |
| mk sparse | 0.977 | 1.008 | 0.991 | 1.008 | 1.002 | 0.990 |
| mk dense | 1.002 | 1.006 | 1.017 | 0.999 | 1.009 | 0.988 |
| map sparse | 0.999 | 0.980 | 0.973 | 1.014 | 1.044 | 0.990 |
| map dense | 1.002 | 1.005 | 1.003 | 1.003 | 1.037 | 0.983 |
| mixed | 1.019 | 0.987 | 0.989 | 0.976 | 1.003 | 0.984 |
| list-heavy | 1.041 | 1.003 | 1.042 | 1.006 | 0.974 | 0.987 |

Unique append improves by roughly 17–18%, and reverse by 9%, under
either reuse policy. Both controls have positive unique paths, and their
drop/off p95 ratios remain below 1.0. Removing balanced operations does
not guarantee a time reduction. Unique Int map regresses by 15–16%,
string mapping also regresses, and shared controls vary. Guard overhead,
generated code layout and optimizer choices, especially on workloads
with small operations, can outweigh eliminated RC calls. The eager tree
immediate-only ratio improves despite unchanged measured RC counts, so
the measured speed difference cannot be attributed to that optimization.

The representative reactive workloads show little systematic improvement.
The guided mixed drop-only run improves by 2.4% with p95 ratio 0.989,
but the combined mode has a high outlier. Most other median differences
are small with p95 above 1.0. The type-directed reduction has no stable
runtime speedup demonstrated here. The conclusion is to retain both
experiments as opt-in, not change defaults or infer broad reactive gains.

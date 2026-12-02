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
values use an integer box, and literal strings use a nonpointer box, but
general strings may be heap objects. Bool and never are pointer constants;
their counters are not currently treated as immutable by the generic RC
operations. List Nil and other ordinary nullary constructors can be heap
allocated. Omission based on the zero-field tag alone is not justified.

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

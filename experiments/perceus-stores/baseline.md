# Pinned unchanged-field store opportunity

## Scope and reproduction

The compiler and runtime are pinned to `16bcd28cefac5f9456a43ad4cb9b48baab0654bf`.
[Perceus §2.5](https://www.microsoft.com/en-us/research/wp-content/uploads/2021/06/perceus-pldi21.pdf)
specializes in-place reuse when a field remains unchanged. Its map example
has no such field. Its red-black tree example preserves key, value and
subtree fields during updates. This transformation does not alter reference
counting or allocation decisions. See [the prior profiler](../perceus/profile.py)
and [its extension](../perceus/bench.py) for the counting mechanism used here.

In an active OCaml environment:

```bash
python3 experiments/perceus-stores/profile.py --output /tmp/perceus-stores-baseline.json
```

The script extracts the pinned compiler, runtime, standard library and
previous profiler from a Git archive into a temporary directory. It uses the
actual `rizzoc` CLI to emit RC IR and C for eager and drop-guided reuse, with
Perceus off, drop and both. Native C uses scheduler 4 and destination passing
off. The optional `--compiler` accepts only the compiler whose hash was
recorded in the previous pinned Perceus count run. No tracked compiler or
runtime file is changed. No elapsed times are collected.

[baseline.json](baseline.json) has input hashes, RC snippets, generated C
hashes, original C line numbers, exact projection/reset/reuse witnesses,
static masks, per-site attempts and executed counts. The generated C is
run twice, with and without store probes. The independent native oracles
construct inputs, verify output values and shapes, check every retained
shared input, and compare digests across policies and Perceus modes.
The reactive driver checks every output and update flag and asserts empty
scheduler state at teardown. The C cross-layout controls check both
retirement of a consumed signal and preservation of a retained shared signal.

## Eligibility and counts

The static scanner accepts a same-block projection sequence on the original
owner. It requires a reset with a private local token and one ordinary
reuse consumer. The only supported conditional inside the witness is the
existing Perceus reset specialization itself, including its fallback
increments and reset. No branch, other reset/reuse, owner use or token use
can intervene. A field qualifies only if the same projection variable
appears once, at its original index, without an intervening use or
rebinding. Calls that do not use the owner, token or retained projection
may intervene. The narrow mask is the intersection with the existing
Perceus reset transfer mask, which must fit the destination arity. This
is a conservative syntactic count on the emitted C, not a new compiler
analysis or a complete count of all possible specialization sites. The
scanner also requires the variable to occur exactly once among the
destination fields. The compiler itself only requires that its original
slot contains the same variable with no intervening use or rebinding.
This stricter baseline approximation agrees with actual reductions on
all measured fixtures.

At a matching reuse, the probe checks the token, ordinary object type,
RC exactly one, original tag and physical field count. Only after those
checks does it compare the old slot's box kind and active payload against
the exact projected variable. A disagreement aborts the executable.
Every call still executes the original reuse helper and every original
store. The counterfactual omitted-field count is the number of dynamically
executed selected slots; it is not a measurement of machine-level stores.
It excludes signal-origin tokens and null tokens.

The denominator is the number of generated ordinary RReuse operations
whose source token is a nonnull ordinary object. The corresponding
payload store denominator is the sum of their destination arities.
The runtime-wide reuse counters also include handwritten synchronization
code and are reported separately. Runtime allocations count calls through
`rz_malloc`, not unrelated host allocations. RC counts distinguish raw
pointer operations, box calls and generated operations, as in the previous
profiler. All 108 case-policy pairs have identical counts and digests in
the no-probe control and probe runs. This verifies that the measurement
does not alter baseline allocation or RC operations. It is not a measured
prototype comparison.

## Results

There are 16 generated ordinary reuse sites under eager and nine under
drop-guided reuse. Both policies emit the same five narrow syntactic
candidates in the drop and both modes: append, reverse, path-tree leaf
and branch, and a signal-to-record case. The last exercises the runtime
nonordinary fallback, not a store omission. Off mode has the same five
projected-variable witnesses but no specialized-reset candidates.

Selected drop-guided both-mode counts. Only the transformation executes
during each pure count; the mixed and list-heavy counts cover events
after setup. "Slots" counts baseline payload assignments on the generated
nonnull ordinary reuse path, and "omission" counts slots accepted by
the narrow proof and runtime guard.

| Workload | Candidate calls | Unique ordinary RReuse | Slots | Omission | Runtime alloc calls | Raw pointer RC calls |
|---|---:|---:|---:|---:|---:|---:|
| Append unique | 64 | 64 | 128 | 64 | 0 | 2 |
| Append shared | 64 | 0 | 0 | 0 | 64 | 194 |
| Reverse unique | 64 | 64 | 128 | 64 | 1 | 131 |
| Reverse shared | 64 | 0 | 0 | 0 | 65 | 323 |
| String map unique | 0 | 64 | 128 | 0 | 66 | 194 |
| Int map unique | 0 | 64 | 128 | 0 | 2 | 130 |
| String map shared | 0 | 0 | 0 | 0 | 130 | 386 |
| Path-tree unique | 6 | 6 | 28 | 22 | 0 | 2 |
| Path-tree shared | 6 | 0 | 0 | 0 | 6 | 28 |
| BST key update unique | 0 | 0 | 0 | 0 | 5 | 9 |
| Signal to record unique | 1 | 0 | 0 | 0 | 0 | 7 |
| Signal to record shared | 1 | 0 | 0 | 0 | 1 | 2 |
| Reactive mixed | 0 | 2,688 | 3,072 | 0 | 58,432 | 248,192 |
| Reactive list-heavy | 0 | 0 | 0 | 0 | 175,617 | 670,208 |

The path-tree update replaces the leftmost payload of a depth-five
persistent interval tree with 32 leaves. Each reconstructed internal
node retains four of five fields. The new leaf retains two of three.
Five branch updates and one leaf update omit 22 of 28 stores (79%) while
preserving the tree shape, separator keys, labels, metadata, unchanged
payloads and sibling subtrees. Its shared control copies all six visited
nodes and preserves the original tree. Append and reverse each omit
64 of 128 stores (50%) for 64 uniquely owned Cons cells. Their shared
controls have 64 null tokens and no omission.

The general binary-search-tree key update is a separate control. Eager
reuse produces five nonnull ordinary reuses with 25 field writes, but
the token crosses branches to multiple consumers. The narrow proof
rejects those sites. Drop-guided reuse selects no pair for that branching
update, so it has no nonnull ordinary reuse to specialize. The two
reactive cases have zero narrow hits. The list-heavy workload has no
unique ordinary reuse; mixed has 2,688, but none write back a selected
projected variable in its original slot. The unique signal-to-record
case has a nonnull signal-origin token and the shared case has a null
token. Both fail the ordinary-store guard.

These positive pure counts warrant a narrow opt-in prototype. They
establish no broad reactive opportunity, timing win or reason to change
defaults. The baseline's allocation and RC counts must remain exactly
unchanged in an actual prototype comparison.

# Frame-limited reuse experiment

The default compiler still uses eager reset/reuse. Select the experiment with
`rizzoc --reuse-mode drop-guided` or `RIZZO_REUSE_MODE=drop-guided`.
Explicit CLI selection overrides the environment. `--reuse-mode disabled`
is an ownership-preserving control, not a change to the runtime's allocator.
Destination passing remains a separate runtime opt-in.

## Attribution and baseline

This experiment follows Tobias's (git author `tjobi`) standalone
`origin/frame_limited` implementation, commit
`4ae9a206717d1d2670e657f8de9beb66ce392ec5`, in particular
`insert_dup_drop` followed by `run_drop_guided_reuse`. The histories
are unrelated; the standalone code was read and built from an archive, not
merged. The underlying algorithm is Anton Lorenzen and Daan Leijen,
[Reference Counting with Frame Limited Reuse](https://doi.org/10.1145/3547634),
ICFP 2022, sections 3.2 and 5.4. Rizzo's thesis and supervisor notes at
`6ef1314` identify the failed resets in signal maps, the stopping branch
of `stop`, and possible reuse outside a match. See [baseline-rc.txt](baseline-rc.txt)
for the exact pre-edit RC, standalone outputs, source references and
reproduction command.

The diagnostic pre-edit comparison disabled eager reuse before ownership
inference. This changed list ownership signatures. To isolate reuse policy
in the experiment, all three modes instead infer signatures using the
baseline eager representation. The non-eager modes insert increments and
drops, including owned PAP wrappers and parameter cleanup, into the
original reset-free program. The guided mode then replaces selected
drop/allocation pairs.

## Generated RC

Counts are static instructions in the named function, including failure
branches. Order is increment, decrement, reset, reuse.

| Function | Eager | Drop-guided | Disabled |
|---|---:|---:|---:|
| map_match | 3/2/1/1 | 2/2/0/0 | 2/2/0/0 |
| map_no_match | 2/0/0/0 | 2/0/0/0 | 2/0/0/0 |
| stop_case | 4/5/2/2 | 3/5/1/1 | 3/6/0/0 |
| list_reuse | 3/2/1/1 | 3/2/1/1 | 3/3/0/0 |
| signal_of_lists | 2/2/1/1 | 1/1/1/1 | 1/2/0/0 |
| type_known_outside_match | 2/1/0/0 | 2/0/1/1 | 2/1/0/0 |
| global_pair | 3/0/1/1 | 2/0/0/0 | 2/0/0/0 |
| Whole fixture | 29/31/6/6 | 25/29/4/4 | 25/33/0/0 |

The generated map transfers the owned source into its tail constructor.
The terminating stop branch can still reset its source; the continuing
branch transfers ownership into the new tail. The list append reset can
survive the recursive call as an empty allocation. The signal-of-lists
case can reuse a temporary list allocation for the two-field Later object,
rather than attempt to reset the retained signal. The pair example
demonstrates reuse outside a match with a proven direct callee result size.

Reproduce the new RC comparison with the existing compiler entry point:

```bash
for mode in eager drop-guided disabled; do
  opam exec -- dune exec rizzoc -- --reuse-mode "$mode" --print-ast:rc \
    -o "/tmp/frame-fixture-$mode" experiments/frame-limited/fixtures.rizz
done
```

## Eligibility and ownership

The pass needs an existing last-use decrement of a local owned reference
and a subsequent constructor with the same positive logical field count.
A local constructor, tagged match, or proven direct call result supplies
the size fact. The direct result summary must agree on every returning path;
unknown and indirect calls provide no size fact. General source type
annotations are erased before RC lowering, so this does not implement
arbitrary type-directed reuse. Unknown projections, PAPs, strings, zero-field
objects, immediates and globals do not supply new size facts.

The search stays in one straight-line sequence. It cannot carry a token into
a branch, a return, or an existing reset/reuse pair. It may pass an ordinary
call without passing the token to that callee. It retains at most one empty
allocation in the current sequence at any point. It does not move increments,
drops of other values, projections or calls. The reset takes the original
drop's position. Shared reset decrements once and produces a null token;
unique reset releases all old payload references at that position. A unique
signal unlinks immediately using the existing heap removal operation.
Only the allocation survives until the consuming constructor. Reuse
initializes and registers a new signal at the original allocation point.

Signals have five logical field slots and six physical slots with debug
info. Ordinary five-field allocations cannot supply a six-field debug
signal, so the existing runtime checks capacity, frees the shell and
allocates instead. A debug signal shell can hold an ordinary five-field
object. No layout or scheduler code changes in this experiment.

## Correctness obligations and limits

The argument relies on the existing RC insertion and calling convention
being correct. For every inserted reset, the compiler must prove that the
value is an owned constructor reference of compatible capacity, no subsequent
use needs the relinquished reference, and exactly one constructor consumes
the token on normal return. Borrowed aliases must have live owners. If the
reference is shared, the ordinary decrement and allocation behavior must
remain intact. If it is unique, releasing its payload and removing any
signal from the scheduler must occur at the original drop. The retained
allocation must be inaccessible to other Rizzo evaluations. The constructor
must receive the same owned payload and occur at the same point in
evaluation. The persistent heap order, updates, subscriptions, effects
and structural equality must agree after publication. The proof must also
account for debug capacity, PAP wrappers, globals, and the separately
opt-in destination result slot.

The paper establishes frame-limited reuse for its own calculus. These
local token restrictions do not establish a whole-program frame bound
for Rizzo's borrow analysis, exact allocator memory use or equal native
recursion depth. Allocation failure, raw addresses and allocation/debug
traces are outside the comparison. Tests are empirical evidence, not a
Lean proof or formal verification of the C runtime.

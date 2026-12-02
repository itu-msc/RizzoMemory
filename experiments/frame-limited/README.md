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

## Measurement

The implementation and benchmark revision is `def51e1`.
[native-results.json](native-results.json) records all 72 configurations
(6 workloads, 2 schedulers, 3 compiler policies, 2 destination flags),
source hashes, generated C hashes and 18 paired, serial timing samples.
The timing window was 21:01:56 to 21:02:38 CET on December 2, 2026.
The separate scheduler experiment explicitly paused heavy work for this
window. GCC 14.2 built uninstrumented binaries with `-O3`; the benchmark
pinned each process to CPU 5 on an AMD Ryzen 5 8600G. Repetitions rotate and
reverse variant order. Instrumented counts come from distinct binaries.
All outputs, update masks, survivor counts and allocation balances matched
the preserved destination benchmark oracle. The compiler-disabled control
still permits runtime reuse in Later sync. The profiler separates that
reuse from compiler-generated reuse.

Scheduler 4 event phase allocation counts, excluding setup and teardown:

| Workload | Eager malloc | Guided malloc | Disabled malloc | Guided + destination malloc | Pointer RC ops removed by guided | Compiler shared resets, eager / guided |
|---|---:|---:|---:|---:|---:|---:|
| mk-sparse | 17,920 | 17,920 | 17,920 | 14,336 | 0 | 0 / 0 |
| mk-dense | 573,440 | 573,440 | 573,440 | 458,752 | 0 | 0 / 0 |
| map-sparse | 39,424 | 39,424 | 39,424 | 32,256 | 7,168 | 3,584 / 0 |
| map-dense | 1,261,569 | 1,261,569 | 1,261,569 | 1,032,192 | 229,376 | 114,688 / 0 |
| mixed | 233,728 | 233,728 | 244,480 | 198,912 | 25,600 | 13,440 / 0 |
| list-heavy | 1,404,928 | 1,404,928 | 1,404,928 | 1,290,240 | 172,032 | 344,064 / 229,376 |

Guided removes 4.65% of pointer RC operations on the map workloads, 2.43%
on mixed and 3.11% on list-heavy, compared with eager. It preserves 10,752
successful compiler object reuses on mixed. The disabled compiler pays for
those additional allocations. The heavy workload's lists are shared and
all remaining compiler reset attempts there fail. Guided does not lower
malloc counts relative to eager on these six workloads. Destination
passing eliminates the same signal allocations with either reuse policy.
The new pair and unique-list reuse opportunities are verified by the native
regression, not represented by additional benchmark timings.

Paired median elapsed-time ratios (lower is better; 1.0 is unchanged):

| Workload | Scan guided / eager | Ready blocks guided / eager | Ready blocks guided + dest / eager + dest | Ready blocks guided + dest / eager |
|---|---:|---:|---:|---:|
| mk-sparse | 0.991 | 0.975 | 0.973 | 0.765 |
| mk-dense | 0.996 | 0.995 | 0.999 | 0.786 |
| map-sparse | 0.993 | 0.982 | 0.959 | 0.773 |
| map-dense | 0.985 | 0.981 | 0.968 | 0.787 |
| mixed | 0.988 | 0.974 | 0.981 | 0.865 |
| list-heavy | 0.983 | 1.014 | 0.999 | 0.941 |

The isolated median timing differences are small, including on the mk
controls where RC counts do not change. Some repetitions have large
outliers; every scheduler 4 guided/eager p95 ratio exceeds 1.0. The
list-heavy median regressed by 1.4% on scheduler 4. There is no material,
stable isolated speedup established by this run. The combined speedup
mostly comes from destination passing. Keep eager as the default and
drop-guided as a distinct research mode. The strong evidence is the
reduction in executed RC operations while preserving successful reuse.

Reproduction:

```bash
python3 experiments/frame-limited/bench.py --output /tmp/frame-counts.json
python3 experiments/frame-limited/bench.py --output /tmp/frame-timing.json --repetitions 18
```

## Verification

[verification.json](verification.json) records test results, source hashes
and cross-mode trace hashes.

- Default and drop-guided: all 186 compiler tests pass. The initial
  relocated runtime lookup test failed in both modes because of the
  temporary directory layout. Both passed with the corrected layout.
- All 12 scheduler modes pass the existing normal and ASan/UBSan tests in
  both compiler modes, including three seeds of 20,000 events each.
  The deterministic and three seeded traces match byte for byte across
  eager and drop-guided.
- The native regression goes through actual compiler-generated C. All 36
  ASan/UBSan combinations pass (three policies, schedulers 0/3/4,
  destination off/on, five/six-slot signal builds). It checks exact RC
  erasure, reset/reuse sites, allocation identity and actual allocation
  sizes under ASan, successful stop/list reuse, shared map, signal-of-lists,
  global/PAP ownership, immediate retirement before a callback, unlinking
  during heap advancement, later updates and cleanup.
- The web npm test entry point passes in guided mode alone and combined
  with destination plus scheduler 4. Each passes Wasm ABI, 20,480 signed
  updates, 190 list transitions, 898 spreadsheet batches per engine
  variant and all 35 Chromium tests. Guided Wasm uses the real compiler.
  Default and explicit eager generated C are byte-identical for all four
  web models.

Commands (after activating the OCaml and, for web, Emscripten environments):

```bash
opam exec -- dune runtest --force
RIZZO_REUSE_MODE=drop-guided opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
RIZZO_REUSE_MODE=drop-guided opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
experiments/frame-limited/run-native-regression.sh
RIZZO_REUSE_MODE=drop-guided npm --prefix web test
RIZZO_REUSE_MODE=drop-guided RZ_HEAP_SCHEDULER=4 \
  EMCC_CFLAGS='-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1' npm --prefix web test
```

The combined web verification used an equivalent temporary `EMCC` wrapper
that appends both C defines to every invocation. No runtime source was edited.

## Council hardening

The fresh-token name collision identified during review was fixed in
`205dba3`. The prior generated-C and runtime hashes, and every one of the 72
counted profiles, match the post-fix count run exactly. The timing
measurements remain those of `def51e1`. See [Council review](council-review.md)
and [post-fix verification](council-verification.json) for the reproduction,
additional tests and evidence.

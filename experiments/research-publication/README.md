# Local research publication candidate

This branch consolidates the independently reviewed Delay fusion, scalar
continuations and unique tail retention experiments. It is a local
research branch, not a release or a change to the published default.

## Integration and provenance

| Reference | Exact local commit |
|---|---|
| General research candidate and first parent | `7f8980f9f6bacd38d9bd1356e018d1415f64deb8` |
| Delay fusion reviewed history | `d6bd48ac531411d758e69d03b24de9c312fb5461` |
| Scalar continuations reviewed history | `0bb98410bead0d1cee9c32349e287b16160a2654` |
| Unique tail retention reviewed history and second parent | `07cd28629c216d8244e5d52abdb98ba15a521766` |
| Exact source/evidence consolidation | `f4dd6fb8c27714581bba07d07ad4a4d392cace8b` |

The new branch is `dot/rizzo-research-publication`. The consolidation
has first parent 7f8980f and second parent 07cd286, and its entire tree
is byte-identical to 07cd286. The retained source tree identity is
`9f7c450017fe9b513e2b1bf72b73a044ae791e86`. That preserves the historical
Git objects required by the experiment replay scripts as reachable
ancestors. The product candidate and all prior branch tips remain
unchanged. No published tracking ref, remote, PR or deployment changed.

Compared to 7f8980f, the source delta consists of eight files:
the compiler CLI, compilation pipeline, backend C emitter, scalar
recognizer, runtime heap header and three test files. There is no
change to the standard library, boxed value layout, function calling
convention, web frontend, host ABI or web build script. Only the
three reviewed continuation optimizations enter the product source
tree. The previous matched web evaluation and dense follow-up reports
remain as evidence. Their negative experiments are not integrated.

The rejected shared root dispatch and overhead alternatives at
`74ca09f9fbe24142d98cb51e60cf419164fb0581` and direct publication
at `90a4ada5a9126c4e49d4d0669614b88d9aaed416` remain separate local
branches. Neither is an ancestor of this consolidation. No A/B patch
or direct publication code is applied. B's limited incremental gain
and non-dense controls did not justify integration; direct publication
closed only a small part of the excess core time and regressed most
zero-hit ready Node medians.

## How to select a profile

The raw compiler/runtime defaults remain unchanged from 7f8980f:
eager reuse, Perceus off, typed backend off, list optimization off,
scalar continuations off, scan, destination off, higher-order
destination off, Delay fusion off and tail replacement off.
The general opt-in `ready` profile remains the existing lean
ready4 + destination + automatic higher-order destination policy.
Choose `dense` explicitly to enable the three new optimizations.

All four wrapper profiles use hybrid reuse, Perceus off, list
performance both, typed backend off and channel heads off unless
explicitly overridden.

| Profile | Scheduler | Destination | Defer blocks | Stable tail | HO auto | Scalar | Fusion | Retention |
|---|---:|---:|---:|---:|---:|---|---:|---:|
| ready | 4 | 1 | 1 | 2 | 1 | off | 0 | 0 |
| delta | 3 | 1 | 0 | 2 | 0 | off | 0 | 0 |
| scan | 0 | 1 | 0 | 0 | 0 | off | 0 | 0 |
| dense | 4 | 1 | 1 | 2 | 1 | int | 1 | 1 |

After installing the existing repository toolchain, build and run from
the repository root:

```sh
opam exec -- dune build src/bin/main.exe
P=experiments/research-candidate/profile-run.sh
"$P" ready _build/default/src/bin/main.exe examples/simple.rizz -o /tmp/rizzo-ready
"$P" dense _build/default/src/bin/main.exe examples/simple.rizz -o /tmp/rizzo-dense
# Local web bundle and test; no deployment.
"$P" dense bash -c 'cd web && npm test'
```

The compiler can take `--scalar-continuations int|off` explicitly.
The wrapper supplies `RIZZO_SCALAR_CONTINUATIONS`,
`RZ_HEAP_DELAY_FUSION` and `RZ_HEAP_TAIL_REPLACEMENT` to the child
environment. The C wrapper forwards the latter two as independent
defines. An inherited explicit environment value overrides a profile
default; explicit compiler CLI options or C defines retain precedence.
For example, disable retention while leaving scalar and fusion on:

```sh
RZ_HEAP_TAIL_REPLACEMENT=0 "$P" dense \
  _build/default/src/bin/main.exe web/spreadsheet.rizz -o /tmp/rizzo-no-retention
```

The wrapper is local to its child process. It creates temporary
GCC and Emscripten wrappers and does not change global shell settings
or install a new toolchain. Use `ready` for ordinary mixed interactive
applications unless measurements justify the dense profile. The
dense profile is not an adaptive scheduler and it does not build
an application-specific runtime. The compiler can reject a source
shape and fall back to ordinary lowering even with scalar=int.

## Compiler and runtime interaction

The three opt-ins have different eligibility conditions. They remain
separate so an application can choose or disable them independently.

- [Delay fusion](../continuation-allocation/README.md) recognizes an exact
  one-capture PAP-producing thunk or a certified forwarding chain in
  final RC. The emitted lookup uses the exact function pointer, not a
  name heuristic. Root advancement acquires the capture before releasing
  its owner, advances the argument in the established order, then calls
  the same all-owned boxed target. It leaves ordinary HO adapter
  forwarding and generic fallback intact. This removes a temporary PAP,
  not the escaping next tail.
- [Scalar continuations](../scalar-continuations/README.md) match the
  whole final RC wrapper, map, thunk and consuming caller. The existing
  typed integer analysis certifies original Int parameters and result
  and nonrecursive arithmetic-only bodies. The compiler clones the
  continuation to capture an immediate integer instead of a callback
  PAP, and invokes the exact formula. It reserves generated names against
  existing mangled bindings. The generic map remains available. This
  specialization is independent of raw typed arithmetic emission.
- [Unique tail retention](../tail-replacement/README.md) uses the
  separate thunk-to-formula certificate emitted only after successful
  scalar clone construction. The runtime verifies exact layouts and
  uniqueness of all four continuation shells, immediate old head,
  capture and source head, and a distinct live source updated in
  the current epoch. It evaluates the formula afresh, transfers the
  same owned tail through ordinary destination publication, then updates
  the existing epoch, registrations and notifications in the normal
  order. It does not cache results or infer recurrence from matching
  clock descriptors. A failed retention guard leaves every reference
  unchanged and takes the normal fusion, HO or ordinary advance path.

The implementation is the reviewed source, not a hand-written
spreadsheet fast path. See
[scalar recognition](../../src/lib/scalar_continuations.ml),
[typed eligibility](../../src/lib/typed_backend.ml),
[metadata emission](../../src/lib/backend_c.ml) and
[root advancement](../../src/runtime/heap.h).
The audit found no change to the all-owned function ABI or
representation. Ordinary printing exposes graph reference counts,
so independent uniqueness of each shell matters. A shared source
does not prevent a unique continuation from being eligible.
The earlier shared effectful Later still evaluates independently for
both owners. Generic dynamic clock changes, source retirement,
watch/sync behavior and effect order retain their original paths.

The proof boundary is valid typed programs, defined signed Int64
arithmetic, single-threaded synchronous advancement and successful
allocation. Signed overflow, allocation failure equivalence, debug
pointer addresses and allocator diagnostics are outside this finite
evidence. Not every reuse/Perceus/typed combination has an eligible
final RC shape. Safe rejection is expected; it is not a measured
optimization hit. The runtime flags default to zero. With scalar off,
the new compiler may emit guarded Delay metadata in raw C. Inactive
preprocessed code, not the raw generated file, is the relevant
default compatibility comparison. Diagnostic source locations can
differ.

## Historical resource and performance evidence

The archived measured large dense workbook has 13 effective global
writes and 16,640 dependent formula calls at 1,280 rows. The exact
native/Wasm counts for ready4 agree on these event totals:

| Configuration | Allocations | RC writes |
|---|---:|---:|
| Original candidate ready | 83,252 | 316,368 |
| Delay fusion | 66,599 | 266,409 |
| Scalar + fusion | 66,599 | 199,849 |
| Scalar + fusion + unique retention | 39 | 169 |

The scalar clone also removes 1,280 setup callback PAP allocations.
Retention keeps the four escaping continuation shells alive and
removes their replacement allocations, without changing the number
of formula evaluations. The historical 07cd286 run found large dense
ready core ratios of 0.389/0.394 native, 0.441/0.442 Node and
0.440/0.467 Chromium versus original ready. It still took 5.16/5.50
times matched JS core in Node. These are historical, same-workload
ratios, not a new result.

Non-dense controls did not justify enabling retention generally.
The original tail-on experiment slowed 47 of 48 zero-hit Node
medians versus its scalar+fusion control. The later held-out profile
study at 74ca09f found a coarse preselected eligibility rule within
1% of the offline best on its fixed cases, but did not establish
an advantage over always-on or a universal cutoff. A direct
publication follow-up at 90a4ada closed only 6 to 7% of the
excess dense Node core time over JS and still regressed 15 of 16
non-dense ready medians. Those separate research branches remain
available locally. Do not enable their patches in this profile.

## Reproducing evidence

The previous reports and archives are preserved byte for byte
in this consolidation, including exact compiler, runtime, stdlib,
generated C, executable, Wasm, frontend and per-fixture hashes.
They contain raw samples, controls and reproduction scripts:

- [Matched original web evaluation](../web-research-evaluation/README.md)
- [Dense scheduler and allocation diagnosis](../spreadsheet-dense-followup/README.md)
- [Delay fusion evidence](../continuation-allocation/README.md)
- [Scalar continuation evidence](../scalar-continuations/README.md)
- [Tail retention evidence](../tail-replacement/README.md)

These reports are records of their own revisions and toolchain,
not measurements newly attributed to this branch. The local merge
preserves all required historical revisions. To rebuild an older
experiment, first materialize its pinned Git tree in a disposable
directory and rebuild the compiler with the recorded OCaml and
Dune versions. Several original scripts also read the exact earlier
compiler binaries, prior scratch archives and pinned Emscripten,
Node and Chromium paths under /tmp. Those paths are not guaranteed
on a fresh machine. Their retained archives and manifests identify
the inputs; recovering a missing local dependency or building a
source-identical replacement is a separate replay step, not a claim
of byte-identical binaries. Read the relevant preparation report
before replaying an historical script. Use fresh output locations
and verify the original checksums; never overwrite retained samples.
The new branch's verification and benchmark reports record the
current integrated compiler and artifacts separately.

## Fresh profile and correctness checks

The [profile switch test](profile-tests.sh) passes 25 mock/
argument-forwarding checks. The [real profile check](profile-real.sh)
uses the fresh integrated compiler and actual spreadsheet source.
GCC and Emscripten agree on the ready and dense preprocessor flags.
The dense generated C contains retention metadata; ready does not.
Both the explicit CLI and inherited environment scalar-off overrides
produce byte-identical C to ready, and explicit opt-ins on ready
produce byte-identical C to dense. The archive and hashes are in
[profile-real-evidence.tar.gz](profile-real-evidence.tar.gz) and
[profile.sha256](profile.sha256).

The fresh compiler SHA-256 is
`2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`.
The fresh baseline compiler SHA-256 is
`7d13ed53df1d423b49fcb5bfa8e3ca8f17b763a8b4ac50e1fd08e3b1f6f1045a`.
Both were built in isolated directories from the exact recorded
Git trees, with the same local compiler dependencies. The
[benchmark preparation](benchmark/README.md) uses those actual
binaries, all three profiles and the identical previous frontend.
Both integrated profiles pass the full web test suite, including
35 browser tests each, Wasm ABI and spreadsheet core tests.
All 60 native production/counted workbook cases pass, and the
Node production/counted and Chromium full workbook oracles pass.
The representative 500-row Todo checks pass in both renderers
across all three builds.

The [native verification report](native-verification/README.md) records
all 194 Dune cases under the raw defaults and a separate stress
configuration with scalar Int, raw typed Int, Perceus both-stores
and the dense runtime flags. Both prior reference compilers pass
187 cases. The standard scheduler runner passes all 108
default/stress, production/sanitizer configurations with each
of the three 20,000-input seed traces and exact archived effect
and deterministic hashes. The standard fixtures have no tail
replacement certificate, so these checks cover compatibility,
not active retention.

The three historical focused fixtures pass 64 native sanitizer
and 64 Node Wasm runs with their independent oracles. An extension
checks active typed-Int retention for all five native schedulers,
HO off/on/auto and representative fusion off/on cases, plus seven
representative Wasm cases. All 27 active extension rows record
38 retention hits. The combined total is 84 native and 71 Node
Wasm focused runs. These include independent shell sharing,
boundary values, downstream notification, switching, escaping
callbacks, ordered effects and retirement. The Windows console
test remains a no-op on Linux. No universal refinement or
allocation-failure equivalence claim follows from these tests.

Across 172 old/new raw generated C comparisons, eight are exact
and the other 164 differ only in the guarded fusion metadata
blocks. Removing those blocks gives byte identity in all pairs.
The 688 flag-off preprocessor comparisons match after the
diagnostic-only normalization (48 already byte-identical).
These distinguish inactive product compatibility from the
compiler's newly emitted guarded metadata.

## Fresh benchmark measurements

The [benchmark preparation](benchmark/README.md) archive preserves
699 exact file members and all three source/artifact manifests.
The timing compares the actual original 7f8980f lean-ready
compiler/runtime, the integrated ready profile with all three
new options off, and the integrated dense profile. All profiles
run ready4 and identical source, host and frontend. The fresh
baseline and integrated builds use the same compiler toolchain,
not a comparison to earlier elapsed measurements.

The two serial blocks use opposite mode orders. Each
spreadsheet case has 21 warm samples on the original 128 and
1,280-row dense, sparse, switch, churn and diamond traces.
The native core interval excludes host collection; Node and
Chromium record core, bridge, total and outer intervals in
separate fields. These are not browser paint times. Matched JS
uses the same workbook and rendering path. The 500-row Todo
control uses the same Rizzo Wasm model with either DOM or React
rendering, and is not a model-engine comparison with React.
The Todo run has four warmup and twelve retained cycles per
action per renderer, in each order, so its tail estimates have
limited resolution.

Large dense core medians in milliseconds:

| Target | Order | Original ready | Integrated ready | Integrated dense |
|---|---|---:|---:|---:|
| Native | Forward | 1.9882 | 2.0054 | 0.7526 |
| Native | Reverse | 2.0036 | 2.0010 | 0.7448 |
| Node | Forward | 3.0583 | 3.0991 | 1.3707 |
| Node | Reverse | 3.1801 | 3.1347 | 1.3786 |
| Chromium | Forward | 3.315 | 3.230 | 1.435 |
| Chromium | Reverse | 3.315 | 3.305 | 1.400 |

The [spreadsheet timing analysis](results/spreadsheet/README.md)
validates all 699 prepared member hashes, 13 raw reports and 860
warm-sample distributions. The dense/ready core ratios are 0.375/0.372 native, 0.442/0.440
Node and 0.444/0.424 Chromium. Integrated ready is close to
the original candidate on the large dense trace. Flag-off
semantic evidence establishes compatibility; finite timing
similarity is a separate observation, not a guarantee of
identical instruction layout or elapsed time. The largest short-case ready/lean Node adverse core median is 1.143
and short-case outer p95 reaches 2.003. Large dense ready/lean ratios
remain near one in both orders; this is not statistical equivalence.
The large Node dense core remains about 5.35 times matched JS. The paired
large dense Chromium core is about 9 times JS, with short
browser timing spans subject to timer resolution.

The large Node sparse, switch, churn and diamond controls
have mixed dense/ready ratios across the two orders, while
large Chromium churn regresses in both. This supports an
independent opt-in rather than a general default change.
The retained historical evidence includes a more detailed
zero-hit comparison against scalar+fusion alone.

The [Todo control](results/todo/README.md) passes all 12 measured
case state digests and six pre-timing verification cases. The
integrated dense DOM edit update ratios versus integrated ready
are 1.167/1.077, while React filterAll microtask ratios are
0.852/0.937. Update, transfer, persistence, subscriber publication
and render scheduling are separate measurements, so the latter
does not establish an isolated compiler speedup. There is no
consistent application speedup in either integrated profile.
The Todo replay identifies the bundled and generated Wasm by
hash but does not record the fetched response hash; the report
does not substitute an archive hash for that missing observation.
Spreadsheet verifies actual fetched Wasm separately.

The additional [exact wrapper profile suites](profile-suite/README.md)
each pass all 194 integrated Dune tests using the actual `ready` and
`dense` wrapper selections, with 30 recorded GCC invocations per
profile. This closes the distinction between the earlier stress
suite and the recommended hybrid/off/both, typed-off profiles.
Both preserve the Windows-only test limitation.

## Replay safety follow-up

The first independent Council found three reproduction issues:
browser report name collisions on a fresh outer output path,
missing executable pins in a new benchmark archive and an
unenforced shell metadata assertion. The
[replay corrections](replay-fixes/README.md) fix all three.
A fresh full preparation and correctness replay passed and
produced a separately archived 698-member manifest. Four
collision-free preflights against the used original scratch
and the occupied-output rejection passed. The real profile
replay matches the earlier generated code, and a negative
metadata mock is rejected. The original raw timing and
prepared artifacts remain unchanged. No new timing ran.

## Independent Council approval

Astra and Sol reviewed `154b149046ba02449b83a82c8bb513b3b6225380`
and returned 9.1/10 and 9.6/10 respectively. Astra found the
three replay defects described above, with no compiler/runtime
blocker. The corrected revision
`4f16eaac222882c18b21d7dc907fd455f4096cb4` received 9.8/10 from
each reviewer, with no material blockers. Both independently
verified the 698-member fresh archive, compiler pins, unchanged
original evidence, replay preflights and negative assertion.
Both support the general ready profile and explicit dense opt-in.

Remaining limits are the Windows-only Linux no-op, finite valid
program coverage, missing Todo fetched-response Wasm hash,
machine-specific toolchain paths and the lack of an independent
process-overlap trace or statistical equivalence study. No
new measurements or compiler/runtime changes accompany this
approval record.

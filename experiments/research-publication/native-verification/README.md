# Integrated compiler and runtime verification

This directory records fresh correctness checks of local revision
`07cd28629c216d8244e5d52abdb98ba15a521766`. The integrated merge
`f4dd6fb8c27714581bba07d07ad4a4d392cace8b` has the same Git tree,
`ce90a8c9ca7467a846617f5b8e74c2d1ba83dfbc`. The workspace source
hashes match the archived source. The compiler, test runner and earlier
reference compilers were built in separate scratch archives of their exact
revisions. No shared Dune build directory, product source change, remote
operation or benchmark was used.

## Compiler suites

| Revision | Compiler and runtime configuration | Cases passed |
|---|---|---:|
| 07cd286 | Defaults | 194/194 |
| 07cd286 | Dense compiler and runtime flags | 194/194 |
| 7f8980f | Defaults | 187/187 |
| 966f97f | Defaults | 187/187 |

The 187 test names in both previous suites are present in the integrated
suite. One new destination backend test checks exact Delay fusion
certification. Six new scalar continuation tests cover specialization,
wrong maps/thunks, rejected certificates, distinct formulas and mode
selection. No test was filtered out. The Windows console runtime test is a
no-op on Linux in all four suites. Its Windows behavior has not been tested.

The dense suite uses hybrid reuse, Perceus both-stores, list both, typed Int
and scalar Int. The GCC wrapper adds scheduler 4, destination, deferral,
stable tail 2, channel heads off, conditional HO, Delay fusion and tail
replacement. The 30 actual C compiler invocations are in
`dense-cc.log`.

## Native scheduler differential

The standard `src/test/run_scheduler_tests.sh` checks all 27 named
scheduler/destination configurations, deterministic traces, exact ordered
effect bytes, nested-step rejection, channel-head and stable/singleton
probes, and three seeded churn streams of 20,000 inputs per mode. The
derived runner adds SHA-256 output hashes before the next trace overwrites
the files. Its Dune shim calls the immutable integrated compiler instead
of rebuilding Dune.

The default and dense compiler modes each ran production `-O3` and
ASan/UBSan with leak detection. There are 108 scheduler configuration
runs, each with deterministic and three seeded differential trace checks.
Production traces do not enable heap stats; the destination/effect fixtures
use stats as required by the original standard script. Dense scheduler
runs enable the new runtime flags and the HO auto header, with scheduler
and destination selection still controlled by the original mode table.
Both generated dense scheduler fixtures have Delay fusion metadata and
neither has scalar tail-replacement metadata. The focused tests below
exercise active tail replacement.

All deterministic, effect and seeded output hashes match the archived
966f97f scheduler verification, as checked by `verify-evidence.py`.

## Focused compiled regressions

All three existing valid fixtures were rerun against the newly built
integrated compiler/runtime, on native with ASan, UBSan and leak detection
and on Node Wasm with Emscripten assertions.

| Fixture | Native | Node Wasm |
|---|---:|---:|
| Certified root Delay fusion | 16 | 16 |
| Automatic scalar continuations, typed off/Int | 16 | 16 |
| Tail replacement with destination/fusion/scalar controls | 32 | 32 |
| Extended active typed-Int indexed retention | 20 | 7 |

The first three fixtures use their unchanged Rizzo programs, C drivers
and original independent oracles. The original execution matrix is divided
by target rather than repeated as a combined run. All 128 output hashes
match their previously accepted corresponding rows. The updated
scalar shape check restricts the fusion certificate lookup to its own
function so the new tail replacement certificate cannot mask it.
Native and Wasm report exact compiler and runtime arguments, source,
generated C and artifact hashes, stdout and stderr. All commands exit
successfully with empty stderr. The fusion hit checks, scalar clone/typed
helper checks and retention hit checks pass.

The tail replacement fixture covers each shared App/Delay/thunk/Tail
shell, live identities, stable reference counts, repeated/equal inputs,
signed integer boundaries, dynamic source switching, downstream
dependents, escaped and nested callback fallbacks, HO and ordered effects.
The indexed extension uses the same fixture and oracle with typed Int and
tail replacement active. It extends only the host assertions, not the
program or runtime: indexed schedulers check exact live edges, source
subscription masks and reverse links, index availability, drained queue,
owner order, and absence of transition state for schedulers 3/4. Every
scheduler 0 through 4 runs with HO off, on and auto and fusion on, plus
an auto/fusion-off control. The seven Wasm cases include scheduler 1/2/3
and representative HO choices. Each of the 27 extended rows records
exactly 38 retention hits and matches the original complete stdout
oracle. The generated C includes the raw Int formula and the exact
tail replacement certificate. No rejected experimental runtime patch
is used.

## Flag-off compatibility

The reference compiler source/runtime is archived independently at
`7f8980f9f6bacd38d9bd1356e018d1415f64deb8` and
`966f97f9eb490d6582877c2b299e084f88e9c874`. The integrated compiler
uses scalar off. Ten shared valid program inputs include the actual
spreadsheet and Todo, simple/reuse examples, scheduler and destination
models, Perceus regression, scalar regression, tail regression and Delay
fusion regression. The tests vary list performance and typed backend,
and cover all four reuse and six Perceus modes on the scalar fixture.

Of 172 raw old/new C pairs, eight are byte-identical. The other 164
differ only in the exact guarded Delay fusion metadata definition and
lookup function. Removal of those guarded blocks yields byte-identical
raw C for all 172 pairs. Preprocessing with all new flags off yields
688 comparisons across default, explicit off, ready and scan
configurations. 48 are byte-identical without normalization. The other
640 match after normalizing only assertion and diagnostic source line
numbers. No semantic C differences remain. The raw and normalized hashes
are in `compare.json.gz`.

## Provenance and replay

The exact scratch directory is in `scratch-path.txt`. The fresh compiler
and runner hashes for all three revisions are in `compiler-pins.sha256`.
The toolchain uses OCaml 5.3.0, Dune 3.20.2, GCC 14.2.0, Emscripten
4.0.10 and Node 24.21.0, with executable pins and package versions
recorded. The source manifests cover each archived `src` tree.
The toolchain environment scripts identify the local pinned switch and
Emscripten installation.

The scripts in this directory record the commands used. For a fresh
replay retain the original evidence, use an empty evidence directory at
the same relative path in a disposable checkout, and set
`scratch-path.txt` to a newly created empty temporary directory. Run
`build.sh`, `suites.sh`, `scheduler.sh`, `focused.sh`,
`focused-wasm.sh`, `compare.py`, `retention-indexed.py` and
`retention-indexed-wasm.py` in that order or with independent steps
parallelized. Before running the Python scripts activate the pinned
local toolchain and Emscripten environment from the shell scripts; for
indexed Wasm set `EM_CACHE` to the scratch `emscripten-cache` created by
`focused-wasm.sh`. Run `collect-pins.sh` to recreate the toolchain, suite
and compiler pin manifests. The saved derived runners identify the exact modifications
to the historical fixtures and standard scheduler script. The archived
compiler/runtime, not the publication wrapper, are the subject of these
checks. `verify-evidence.py` checks the full suite membership, historical
trace/output hashes, sanitizer status, C compatibility and compiler pins.
`SHA256SUMS` verifies the retained evidence.

These checks establish compatibility for the tested finite valid programs,
not universal correctness of all compiler transformations or runtime
states. No performance or allocation-failure comparison is claimed.

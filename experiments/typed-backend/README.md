# Typed integer backend baseline

This experiment tests the existing boxed C ABI at compiler commit
`e03ba81b77f95180d3f58a2ba7ea7d5fa29ca87e`, with eager reuse and
Perceus off or immediate. It does not change the compiler or runtime.
No performance samples have been collected.

## Reproduce

From the repository root, with the local toolchain:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
python3 experiments/typed-backend/run.py --raw --output /tmp/typed-backend-static.json
```

The runner builds a Git archive of the pinned compiler in a temporary
directory. It compiles the unchanged Rizzo model separately in each mode
with the archived stdlib. It compiles the generated C with GCC `-O3`,
using the archived runtime headers and default runtime options. It
disassembles the linked native model and counts instructions inside each
symbol's size from `nm`, including internal padding and error paths but
excluding padding between functions. These are static instruction counts,
not execution counts. Calls and external jumps retain their exact
disassembly, so indirect dispatch, cold error paths, and ordinary calls can
be distinguished.

The native oracle is a separate executable that includes the generated C.
It runs each workload on 128 inputs or channel steps and checks the
results against independent formulas and ownership invariants. It checks
fresh and shared mixed records, borrowed managed strings, negative and
zero recursion inputs, repeated channel values, idle events, update flags
and signal heap teardown. The digests agree across the six variants. The
runner also computes independent Python digests for chain, direct and wide.

The optional `--raw` creates two separate copies of each generated model in
the temporary directory. The `-raw` copy replaces only `rizz_tb_direct` with
`raw-direct.c.inc`. The `-raw-wide` copy replaces only `rizz_tb_wide_call`
with `raw-wide.c.inc`. Both have checked boxed entry points that call
inline `int64_t` helpers. They keep the public ABI, borrowed argument
convention, first failing integer kind checks and original arithmetic
order. The original boxed callee definitions remain available. The copies
are valid where all original signed arithmetic operations are defined.
Neither is compiler output or evidence for a general typed lowering.

The optional `--timing --pairs 9 --iterations 100000 --cpu N` runs serial
alternating pairs, first off versus immediate, then, with `--raw`, each
baseline versus its separate direct and wide copies on the corresponding
case. Choose an allowed CPU from `os.sched_getaffinity(0)`. Without
`--cpu`, the runner records the inherited CPU affinity mask.

For chain, direct and wide, a native monotonic clock surrounds only the
loop of calls through the selected boxed entry point and result stores.
The driver selects the target and prepares varying boxed arguments before
the clock. It validates each result and its digest after the clock. The
ordinary oracle run checks this same loop without reading the clock.
The Python runner checks the count and independent expected digest. The
`oracle_o3` evidence includes the instrumented kernel and the three
entry points in the actual oracle executable. The measured interval
includes loop overhead, indirect calls and result stores, not just
arithmetic. All other cases retain end-to-end oracle process wall time,
including startup and validation. Each sample records its scope.

Timing must run only after timing coordination. Use `--timing-smoke`
instead of `--timing` to exercise each comparison at one iteration and
one pair without keeping durations or claiming performance results.

## Static results

GCC 14.2.0, Linux x86-64. Each pair in the table is off / immediate.
Instructions cover the named function only, not the callees. The full
generated C function bodies, disassembly, call sites, hashes and oracle
digests for the original four variants are in the historical
`evidence.json`. The reproduction command above writes fresh six-variant
evidence without overwriting that file.

| Function | C builtin calls | C direct calls | C RC increments / decrements (off) | C RC increments / decrements (immediate) | O3 instructions |
|---|---:|---:|---:|---:|---:|
| chain | 6 | 0 | 0 / 5 | 0 / 0 | 28 / 28 |
| affine | 2 | 0 | 0 / 1 | 0 / 0 | 26 / 26 |
| direct | 1 | 2 | 0 / 2 | 0 / 0 | 45 / 35 |
| recursive | 4 | 1 | 1 / 5 | 0 / 2 | 499 / 442 |
| wide | 7 | 0 | 0 / 6 | 0 / 0 | 83 / 83 |
| wide_call | 6 | 1 | 0 / 6 | 0 / 0 | 47 / 47 |
| mixed | 1 | 1 | 2 / 2 | 2 / 2 | 330 / 543 |
| closure | 0 | 1 | 0 / 0 | 0 / 0 | 20 / 20 |
| poly | 1 | 1 | 0 / 1 | 0 / 0 | 24 / 24 |
| poly_box | 0 | 1 | 0 / 0 | 0 / 0 | 10 / 10 |
| reactive (construction) | 0 | 3 | 3 / 0 | 2 / 0 | 123 / 114 |

### Which costs survive O3?

- **Local chains.** The generated chain has six boxed builtin calls and
  five reference count decrements with Perceus off. GCC eliminates all
  six calls and all five decrements. Both modes have the same 28
  instructions, of which 16 are on the successful straight-line path.
  Input kind tests and argument loads survive. The two static calls are
  `fprintf` and `exit` in invalid-input paths. There is no integer
  heap allocation.
- **Direct calls.** Off retains one call to `rizz_tb_affine`, stack
  argument array construction, and a return-kind test. Immediate inlines
  both affine calls but retains stack stores, loads and a repeated kind
  test. The raw copy is 28 instructions in both modes, with 17 on the
  successful path, no internal user call, and only the two input kind
  tests. The raw copy removes the internal boxed argument arrays; the
  boundary remains boxed.
- **Recursion.** Both modes retain a recursive call, boxed argument
  array, comparisons through the runtime Boolean object, and reference
  count work on that Boolean. Immediate removes the integer RC sites
  but retains the two Boolean decrements. The large static instruction
  count includes generic destruction and error paths, not the per-step
  cost. The Boolean uses a static object, not an allocation per comparison.
- **Wide calls.** GCC removes intermediate RC and builtin calls inside
  the eight-argument arithmetic body. The caller still reserves
  136 bytes of stack and populates a 128-byte array of eight boxes in both
  modes; it invokes `rizz_tb_wide`. The manual wide copy has 34
  instructions in both modes instead of 47 in the boxed caller. It
  inlines the raw helper and retains the two outer kind checks, without
  the internal boxed array or user call. These are static counts, not
  elapsed time.
- **Mixed and polymorphic controls.** A mixed record retains
  projection, RC, reset/reuse and its affine boundary. Even in immediate
  mode the integer field projection has generic RC. A polymorphic
  identity needs a generic RC increment for its managed-string use,
  but GCC eliminates that operation and the identity call when the
  caller provides a known integer result. Closure creation retains
  `malloc` and a tail jump to `rz_apply1`. These controls should
  not be interpreted as evidence for removing their generic ownership
  or dispatch semantics.
- **Reactive path.** The source signal maps a calibrated integer and
  then a derived score through two monomorphic arithmetic callbacks.
  GCC inlines affine into the first lifted callback (19 instructions).
  The second lifted callback retains a call to chain (12 instructions
  including the boxed argument setup). The scheduler invokes the
  all-owned callback wrappers. The score wrapper retains a kind guard,
  a generic RC slow path and the call to chain in both modes. Immediate
  does not remove that wrapper RC operation. Signal setup and update
  machinery remain distinct from the arithmetic itself.

Static code size changes on mixed paths and all-owned wrappers can result
from GCC's global inlining choices even when their generated C is the same.
They do not prove a regression in executed work. In particular, the score
wrapper has 215 / 541 instructions, mostly generic RC slow-path code.
The experiment supports a narrower question: where can a typed internal
call boundary remove residual argument materialization and checks?
Local arithmetic chains alone are weak evidence for a new backend, since
the C optimizer already removes most of their apparent costs.

## Measured feasibility

The serial feasibility run used 12 alternating pairs, 1,000,000
inputs per sample, GCC O3 and CPU 4. All semantic digests matched.
The pure integer kernels time the call and output-store loop only.
Other workloads use the documented process timing scope. Ratios
are medians of paired sample ratios, less than 1 is faster.

| Kernel | Compared to | Median ratio | Maximum ratio |
|---|---|---:|---:|
| chain, immediate | off | 1.047 | 1.146 |
| direct, immediate | off | 0.321 | 0.345 |
| wide, immediate | off | 1.004 | 1.059 |
| direct, manual raw | off | 0.298 | 0.313 |
| direct, manual raw | immediate | 0.887 | 0.950 |
| wide, manual raw | off | 0.208 | 0.216 |
| wide, manual raw | immediate | 0.202 | 0.209 |

The existing immediate pass already helps direct calls, because
its C shape changes the compiler's inlining decisions. The manual
raw copies retain a material advantage on both direct and wide
kernels against immediate. The reactive process comparison between
off and immediate has a median ratio of 1.003; it provides no
evidence of a reactive gain. The manual copies do not modify that
workload.

The raw timing record is [feasibility-timing.json.gz](feasibility-timing.json.gz).
It justifies a narrow compiler prototype, rather than general
representation changes. Restrict helpers to proven original Int
signatures and straight-line primitive arithmetic and saturated
calls to other eligible helpers. Keep all other paths boxed, with
the original entry point available for closure use and a fallback
for non-integer boxes. No Boolean, generic equality, effectful,
recursive branch, constructor or signal layout change is required.

## Compiler prototype

The compiler prototype starts at `d78decf`. Select it with
`--typed-backend int` or `RIZZO_TYPED_BACKEND=int`. The default
is `off`; explicit CLI or API selection overrides the environment.
The mode is independent of reuse and Perceus settings.

The analysis in [typed_backend.ml](../../src/lib/typed_backend.ml)
uses the existing declaration provenance checks to establish
exact `TInt` parameter and return types on original functions.
It does not treat the earlier Perceus `Immediate` classification
as an integer representation proof. It rejects duplicate names,
unproven declarations and local names that could denote functions
or global values. The RC body must consist of integer constants,
locals, pure saturated add/sub/mul, calls to previously proven
helpers, integer-only RC operations and a return. Starting the
selection fixed point with no helpers excludes direct-call cycles.
No branches, closures, projections, managed values, generic
equality or unknown calls qualify.

The C backend emits private static `int64_t` helpers. Raw calls
inside those helpers pass raw integers and return an integer.
They retain the original RC instruction order of evaluation and
omit only no-op RC operations on proven integer values. Integer
constants and arithmetic operands use explicit 64-bit types.
Every public generated function retains the original boxed
signature and body. The integer entry guard checks arity and box
kind before calling the helper and boxing its result. The
unchanged original body is the fallback. The helper proof is
restricted to defined integer arithmetic; no overflow semantics,
division diagnostics or Boolean runtime behavior changes.

All calls outside eligible helper bodies keep the boxed ABI,
including higher-order values, partial applications, polymorphic
functions, signal continuations and mixed constructors. An
eligible function called through the boxed ABI can still take
its guarded raw path. The fallback and helper both preserve
the body's result on valid source inputs. No new heap
allocation or representation change is involved.

Remaining obligations include proving the declaration identity and
actual arity correspondence through future lowering changes, raw
local facts at every use, the boxed entry guard, integer operation
equivalence, and no observable allocation, effect, RC or heap
publication difference. These are compiler design arguments, not
a machine-checked proof of arbitrary program semantics.

### Generated-code comparison

The actual compiler emits five raw helpers for the model:
`tb_chain`, `tb_affine`, `tb_direct`, `tb_wide` and
`tb_wide_call`. It retains the boxed recursive, closure,
polymorphic, mixed and reactive functions. GCC inlines all five
raw helpers. Both backend-off generated C hashes match the
original pinned compiler. All nine workload digests match across
four backend and Perceus choices.

| Variant | Generated C bytes | Linked text bytes | Raw helpers |
|---|---:|---:|---:|
| Off, Perceus off | 20,819 | 28,900 | 0 |
| Int, Perceus off | 24,943 | 27,524 | 5 |
| Off, Perceus immediate | 19,838 | 43,428 | 0 |
| Int, Perceus immediate | 23,962 | 43,332 | 5 |

The guarded helper does not remove the fallback body. The
full symbols for direct and wide-call have 72 and 83 static
instructions in the prototype, compared with 35 and 47 for
Perceus immediate with the backend off. The fast paths avoid
the internal boxed argument arrays. The larger symbol counts
include the unused fallback path on the well-typed inputs.
Whole-binary text size also depends on GCC's other inlining
decisions.

Reproduce the generated C and O3 evidence:

```sh
python3 experiments/typed-backend/prototype.py --count-only --output /tmp/typed-backend-prototype.json
```

The [compressed static record](prototype-counts.json.gz) includes
actual generated C bodies, assembly, code sizes, helper names,
oracle digests and source hashes.

### Correctness checks

All four native compiler configurations passed 186/186 tests:
default, typed int, typed int with Perceus both-stores, and that
combination with hybrid reuse. Both isolated and Perceus combined
typed modes passed all 12 scheduler variants normally and under
ASan/UBSan with three 20,000-input seeds. All 36 compiled entry
checks match across backend settings. CLI and environment
precedence and invalid-value checks passed.

The independent [regression](regression.py) verifies exact helper
selection, arities, preserved fallback bodies and unchanged
noneligible C. It checks negative controls for branches, recursion,
division/modulo, equality, polymorphism, shadowing and mixed
types. Valid inputs exercise borrowed and owned partial
applications, dynamic managed strings, structural equality,
ordered effects, reactive updates and cleanup. All 16 ASan/UBSan
configurations passed across backend off/int, Perceus
off/immediate, scheduler 0/4 and destination off/on. All returned
the same digest and effect trace.

The actual web test pipeline passed twice, default with typed int
and combined with hybrid reuse, both-stores, scheduler 4 and
destination passing. Each run passed 35 Chromium tests, 20,480
signed ABI updates, spreadsheet oracles with 898 batches per
engine variant, and zero-node cleanup. Both generated spreadsheet
C files contain five typed helpers and the corresponding boxed
wrapper calls. A separate compiler-to-Wasm Node test passed all
nine representative oracles in both modes, including reactive
heap teardown. The combined modules report scheduler mode 4.

Retained verification:
[native logs](native-verification.tar.gz),
[regression transcript](regression-verification.txt),
[regression C and commands](regression-evidence.tar.gz), and
[Wasm/browser logs and witnesses](web-verification.tar.gz).

Reproduce with the active toolchain:

```sh
opam exec -- dune build
RIZZO_TYPED_BACKEND=int opam exec -- dune runtest --force
RIZZO_TYPED_BACKEND=int opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/typed-backend/regression.py
```

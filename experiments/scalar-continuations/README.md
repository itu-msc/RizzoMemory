# Scalar continuation investigation

The experiment starts at `d6bd48a` on a separate local branch.
The candidate `7f8980f` and all earlier experiment branches remain
unchanged. The existing typed backend and Delay fusion are independent
opt-in controls.

## Question and baseline

The previous [continuation allocation study](../continuation-allocation/README.md)
eliminated the fresh temporary PAP in each eligible root advance.
Large dense ready4 now issues 66,599 allocation requests and 266,409
actual RC mutations for 16,640 formula evaluations and 13 input advances.
All remaining event allocations construct the next retained tail.

Integers already occupy immediate boxes with a signed 64-bit payload.
The arithmetic itself does not allocate a heap box. The prior
[typed backend experiment](../typed-backend/README.md) supports
guarded raw integer helpers for exact pure straight-line integer bodies.
It does not change the generic function ABI or continuation representation.
We will measure its effect on the actual spreadsheet rather than repeat
its arithmetic microbenchmarks.

The dense formula is `sheet_dependent_value row global = global + row`.
The generated caller constructs a saturated-on-next-argument PAP with
the row capture once per dependent signal. The generic map retains that
PAP in its next Delay thunk. Each advance obtains a managed callback
reference, calls it via retained application, and captures it again in
the new thunk. The callback has one immediate capture. Its ownership
operations are separate from the temporary PAP already eliminated by
Delay fusion.

## Narrow feasibility question

A statically known pure binary integer callback may not require a
heap callback object at all. A monomorphic map continuation can
capture the immediate integer directly, call the exact formula,
and reconstruct its own tail. The existing boxed ABI and general map
remain unchanged. The proposed source-generated feasibility clone
has the same code shape as an exact monomorphic specialization:

```rizzo
fun sheet_dependent row global =
    match global with
    | x :: xs ->
        sheet_dependent_value row x :: (sheet_dependent row |> xs)
```

This is a scratch experiment, not an authorized general source
transformation or a compiler optimization. Its output needs independent
verification. The expected gains are the setup allocation of the
callback PAP and its event-region RC operations. The four escaping
replacement allocations still exist per dense dependent update.
We will compare typed off and int, with and without Delay fusion,
and only consider automatic compiler specialization if the measured
incremental benefit warrants it.

Any automatic version must prove the exact original map shape, pure
integer formula and immediate capture, including the all-owned calling
convention. It must preserve evaluation order, sharing, equality,
ordinary closure escape and fallback behavior. Signed operations
must have the same representation, order and defined input domain.
This experiment does not define new overflow behavior.

## Measured feasibility counts

The [typed comparison](measurement/README.md) verifies all 40
target/fusion/case pairs. It changes no allocator requests, PAP
counts, actual RC mutations or fusion hits. Dense changes no
no-op decrement counts either. The [linked code study](static/README.md)
shows the dense formula wrapper still copies two boxes, calls the formula,
and decrements both immediate arguments.

The [source clone](clone/README.md) passes all eight native and Wasm
workbook configurations. The existing Delay fusion recognizes its new
thunk. The exact large dense event counts are:

| Source | Fusion | Allocations | RC mutations |
|---|---:|---:|---:|
| Generic map | 0 | 83,252 | 316,368 |
| Scalar clone | 0 | 83,252 | 216,528 |
| Generic map | 1 | 66,599 | 266,409 |
| Scalar clone | 1 | 66,599 | 199,849 |

Typed off and int give identical counts. The clone eliminates four actual
RC writes per dependent update with fusion and six without it. The setup
saves 1,280 persistent callback PAP allocations, 40,960 requested bytes
and 2,560 actual RC mutations. Dense allocation counts in the event
interval do not change. Non-dense cases do not update the dense global
input and their event counts remain unchanged. The shared global control
also passes repeated equal values and positive and negative updates.

The hypotheses are therefore narrower than a scalar representation
change. A direct specialized continuation can remove the generic callback's
heap object and ownership operations, but it does not remove the
remaining four escaping continuation objects. Timings will determine
whether the code-generation complexity is justified.

## Automatic compiler specialization

The source-clone [timings](results/README.md) show a dense gain in all
48 matched comparisons. That justified the independent compiler mode
`--scalar-continuations int` or `RIZZO_SCALAR_CONTINUATIONS=int`.
It defaults to off. It uses the existing typed backend analysis as
a proof of formula type and purity, but does not enable raw arithmetic
unless the separate typed backend is selected.

The [final RC pass](../../src/lib/scalar_continuations.ml) accepts only a
two-parameter caller whose entire body constructs a fresh one-capture
PAP of an all-owned wrapper, transfers it directly into the exact
map body, and returns that result. The wrapper must directly invoke a
certified two-parameter integer formula and release both borrowed
arguments. The map and its thunk must match the complete constructor,
projection, ownership and return sequence. All emitted binding names
must be distinct and stable. The pass rejects extra uses of the PAP,
additional computation, nonterminal calls, different map or thunk
shapes and formulas without the integer certificate.

The pass clones the exact map and thunk with the immediate row as the
owned capture. The cloned map retains the source head, constructs the
same Tail, calls the borrowed formula directly, releases the head and
transfers the capture into the replacement thunk. The generic map and
callback wrapper are unchanged. The new thunk returns a PAP of the
cloned map with the capture; the existing Delay fusion certificate
recognizes it. Destination calls and signal publication use existing
backend analyses. No runtime files, object layouts or public function
signatures change.

The cloned continuation does not require a unique source signal,
Later App, Delay or thunk. Those objects use ordinary sharing and
retirement paths. The original callback PAP is never externally
observable at an accepted caller. Shared or escaping callbacks,
managed captures, effectful formulas and unknown functions stay
generic. The compiler proof relies on valid source typing and final RC
ownership invariants. It is not a proof for arbitrary host-created
objects or arbitrary hand-written RC.

Arithmetic remains signed 64-bit add, subtract and multiply in the
original order, with the same boxed Int representation at boundaries.
The original C builtins and typed backend already have a defined
signed-arithmetic domain. The new pass preserves that domain rather than
introducing wrapping or narrower arithmetic.

The [actual compiler counts](automatic/README.md) reproduce all 80
source-clone event and setup predictions on unchanged workbook source,
including all 16,640 dependent fusion hits with immediate captures.
The [automatic regression](automatic-regression/README.md) passes all
32 valid native sanitizer and Node Wasm configurations, with defined
INT64_MIN and INT64_MAX boundary values, sharing, effects, equality,
escape and retirement. It verifies 56 flag-off generated C comparisons
against the previous compiler and 18 valid CLI/environment combinations.
The [native integration](integration/README.md) passes 175 selected
ordinary tests per scalar flag, including the four new recognition
tests. Both [source clone browser verification](clone/browser/README.md)
and [automatic browser verification](automatic/browser/README.md)
pass the full DOM oracle on all eight factorial bundles.

## Automatic timings and decision

The compiler-generated version reproduces the dense direction on
all three targets. For the fused large dense trace, with typed
arithmetic off, the two Node core median ratios are 0.882 and 0.870.
Chromium ratios are 0.836 and 0.861. Native reverse measures 0.872.
The first native control has an anomalous median of 3.843 ms
against 1.620 ms in reverse, so its 0.383 ratio is not a reliable
effect-size estimate. Native typed-int and unfused comparisons
also improve dense. No samples have been discarded or pooled.

The automatic fused typed-off Node core median is 2.323 ms and
2.431 ms, compared with matched JS at 0.254 ms and 0.263 ms.
The remaining dense gap is about 9.1–9.3x. Large sparse Node
ratios stay near unity. Small and large sparse browser controls
have mixed outcomes, including a fused 1.118x large sparse
result in reverse. Raw typed arithmetic remains a separate
setting without a repeatable independent dense gain.

Retain the automatic scalar mode as a local opt-in experiment.
It removes real persistent PAP allocation and RC work while
preserving the ordinary representation and generic fallbacks.
The dense event allocation gap remains: four objects per formula
construct the next tail. Avoid further representation changes
without a separate lifetime proof and actual application evidence.
Keep the prior product candidate and default settings unchanged.

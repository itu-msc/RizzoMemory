# Higher-order destination auto policy

The experiment is opt-in. Add this force-include to the C compiler
invocation, before compiling the generated C:

```sh
-include "$PWD/experiments/ho-auto-policy/ho-auto.h"
```

The header defines `RZ_HEAP_DESTINATION_HO` only if it is absent.
The automatic value is 1 when `RZ_HEAP_DESTINATION` is defined and
nonzero and `RZ_HEAP_SCHEDULER` is defined and equal to 4. Otherwise
the automatic value is 0. An explicit `-DRZ_HEAP_DESTINATION_HO=0`
or `=1` always wins, including explicit enable under scheduler 0.
The header does not define destination or scheduler, or modify the
existing runtime defaults.

The C backend can emit the adapter marker before `#include "rizzo.h"`.
The force-include makes the effective macro visible to that marker.
An include after the marker would be too late. On an adapter-free
generated program, the backend omits the marker and predicate.
Even if the effective HO flag is 1, the runtime omits HO forwarding
when destination is disabled or the marker is absent.

## Reproduce

From the repository root, with the compiler built and on the supplied
toolchain:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
EMSDK_QUIET=1 source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 experiments/ho-auto-policy/check.py \
  --compiler _build/default/src/bin/main.exe \
  --cc gcc --emcc emcc \
  --output experiments/ho-auto-policy/evidence.json
```

Omit `--emcc emcc` for the native-only check. The checker puts a
temporary `gcc` wrapper at the front of the compiler invocation's
PATH. The wrapper applies `-Werror=undef` and the relevant policy
flags to the C compiler that rizzoc calls. No compiler or runtime
source changes are needed. All generated C and executables go in a
temporary directory.

The checker covers these combinations for both the existing higher-order
regression fixture and the adapter-free direct destination fixture here:

- Destination: omitted, 0, 1, 2 (a nonzero value other than 1).
- Scheduler: omitted, 0, 1, 2, 3, 4.
- HO: omitted, 0, 1.

For each case, the checker generates and links C with the policy and
again with the explicit effective HO flag and no policy header.
It compares both raw generated sources with the stock source.
For native and Emscripten compilers it compares `-E -P` output byte
for byte and verifies the relevant macro values with `-E -dM`.
It also checks that the forwarding helper and adapter predicate are
present exactly when destination, effective HO and adapter metadata
are all active. For inactive cases it compares the complete preprocessed
C with the stock configuration without the HO flag or policy header.
Thus the inactive policy adds no runtime C statements, including no
extra checks or branches.

Representative Emscripten links cover default flags, automatic enable
on scheduler 4, explicit disable on scheduler 4, and explicit enable
on scheduler 0. Native and Emscripten comparisons and links use
`-Werror=undef`. The checker records other diagnostics separately.
It does not run performance measurements or change runtime behavior
through new C functions.

## Results

At `5bb255b`, GCC 14.2.0 and Emscripten 4.0.10 both passed all
144 cases. All 288 policy/reference preprocessing comparisons
and relevant macro checks matched. All 288 native policy/reference
links and 16 representative Wasm links succeeded. Neither compiler
reported diagnostics.

The adapter fixture activated forwarding in 14 of its 72 cases.
The adapter-free fixture never activated forwarding. All 130 inactive
cases matched stock preprocessed C on both toolchains. Every native
compiler invocation emitted the same generated C for a given fixture
regardless of policy flags. [evidence.json](evidence.json) records
the generated C hashes, per-case preprocessor hashes, resolved
macros, link results, and toolchain identities.

## Native and Wasm execution

The [native verification report](native.md) records 561 native test passes
across three compiler configurations, 144 scheduler/effect configurations,
480 managed-list/map-scan count runs, 180 dashboard count runs, and
sanitized regression, churn, managed-list and dashboard checks.
Omitted HO matches explicit 0 on schedulers 0 to 3 and explicit 1 on
scheduler 4 when destination passing is enabled. The regression includes
double-adapter and shared-return fallback, effect order, recursion and
signal retirement. All output and cleanup checks pass.

The [Wasm report](wasm-verification.md) records four actual npm test
runs (35 Chromium tests each) and 264 compiled Node cases. Auto and
explicit 1 have identical Wasm for scheduler 4 with destination enabled;
auto and explicit 0 have identical Wasm under scan and with destination
disabled. The web applications and the archived dashboard have no
eligible HO adapters. They test compatibility, not active forwarding.
The compiled higher-order managed-list fixture tests positive forwarding.
The original web artifacts were restored with matching hashes.

## Timing results

All samples were taken serially on CPU 4 in an agreed quiet window.
GCC O3 native runs use adjacent AB/BA pairs. Ratios are median paired
elapsed time relative to explicit HO=0. The scan repeat uses 24 pairs;
the other comparisons use 12. Every sample passes the fixture's oracle.
The complete commands, raw samples, pair orders, hashes and logs are in
[timing-results.tar.gz](timing-results.tar.gz). No earlier samples were
overwritten.

| Native workload and configuration | Auto / explicit 0 | Explicit 1 / explicit 0 |
|---|---:|---:|
| Scan, adverse stock map/scan sparse, both-stores/off | 1.004 | 1.955 |
| Scan, managed-list sparse, both-stores/off | 0.997 | 1.012 |
| Scan, managed-list dormant, both-stores/off | 0.997 | 1.029 |
| Ready4, managed-list sparse, both-stores/both | 0.867 | same effective flag |
| Ready4, managed-list dense, both-stores/both | 0.882 | same effective flag |
| Ready4, managed-list active-only, both-stores/both | 0.887 | same effective flag |
| Ready4, managed-list dormant, both-stores/both | 0.997 | same effective flag |
| Ready4, managed-list sparse, Perceus off/list both | 0.879 | same effective flag |
| Ready4, managed-list dense, Perceus off/list both | 0.876 | same effective flag |
| Ready4, stock map/scan sparse, both-stores/off | 0.932 | same effective flag |
| Scan, double-adapter fallback | 0.992 | 0.963 |
| Scan, shared-return fallback | 1.006 | 0.995 |
| Ready4, double-adapter fallback | 0.966 | 0.959 |
| Ready4, shared-return fallback | 0.954 | 0.952 |
| Ready4, dense dashboard, both-stores/both | 1.011 | same effective flag |

The adverse forced-HO scan regression reproduces, while the automatic
policy leaves scan neutral. There is no difference in the inactive
preprocessed program, so the observed deviation around 1.0 is timing
variation rather than extra policy work. Ready4 still benefits after list
optimization, without relying on Perceus. Dense managed lists avoid
65,536 temporary signals. The dashboard and real web models have no
eligible adapters, so their generated runtime paths are unchanged.
The fallback controls do not establish a general speedup but show
no measured regression when the policy is effective.

The Wasm O3 Node pairs use the verified ready4 binaries. The first
12-pair run uses 64 events. Sparse samples vary substantially, including
a 1.285 ratio for combined stock map/scan. A 1,024-event repeat for
sparse cases checks the first 64 per-event digests against the counted
reference, the full trace against every other sample and the original
per-event oracle across the entire run.

| Wasm workload | Default compiler auto/0 | Combined compiler auto/0 |
|---|---:|---:|
| Managed list dense, 64 events | 0.908 | 0.923 |
| Managed list sparse, 1,024 events | 0.861 | 0.960 |
| Stock map/scan sparse, 1,024 events | 0.997 | 1.015 |
| Stock map/scan dense, 64 events | 1.011 | 0.965 |
| Adjusted-argument dense fallback, 64 events | 1.006 | 1.048 |

The combined compiler uses hybrid reuse, both-stores, typed integers
and list both. The longer sparse medians are 23 to 32 ms, but individual
pairs still vary. The short sparse stock regression does not reproduce
at the longer duration. The adjusted-argument control has no forwarding
hits and remains an adverse timing control. These results support the
conditional policy for local evaluation; they do not establish a
universal speedup or justify a published default change.

Reproduce the native pairs using the commands in [native.md](native.md).
The actual scan run adds `--pairs 24 --case list-sparse --case list-dormant4064`.
For Wasm, prepare with `wasm-timing-prepare.sh`, then run
`python3 experiments/ho-auto-policy/wasm-timing.py --cpu 4 --pairs 12 --output /tmp/ho-wasm.json`.
For the longer repeat add
`--events 1024 --case list-sparse --case map-scan-sparse`
and use a new output path. The prepared binary hashes must match the
manifest before timing. This script uses Node, not browser timing.

## Non-Perceus alternatives

The existing list optimization flags already apply with Perceus off.
Prior actual compiler timings, from the independent off/off versus
off/both comparisons, show unique integer map ratios of 0.577 and
0.565 in the two original linked fixtures, list-heavy 0.853 and dense
dashboard 0.865. The large gains come from removing owned field RC
pairs and retained closure increment/decrement pairs, and avoiding
intermediate PAP allocations. These require a proof of the specific
operation at the site, not a general Perceus transformation or a
new boxed calling convention.

The [non-Perceus probe](non-perceus.md) also evaluates two independent
traditional runtime alternatives in disposable runtime copies, with all
compiler optimization flags off. Positive shared reset directly decrements
a proven count greater than one. Small saturated application uses fixed
stack argument arrays for zero or one capture. Both preserve the original
consuming application/ownership semantics. All 153 count cases passed,
and the repeat at O3 passed 57 counted cases and 57 native oracle checks.
The changes do not remove any allocation or raw RC operation.

| Native workload, all compiler optimization flags off | Shared reset / original | Small application / original |
|---|---:|---:|
| Append unique | 1.004 | 1.014 |
| Append shared | 0.964 | 1.007 |
| Reverse unique | 1.001 | 0.994 |
| Reverse shared | 0.996 | 0.986 |
| Integer map unique | 1.001 | 0.966 |
| Integer map shared | 0.958 | 1.060 |
| String map unique | 0.984 | 0.968 |
| String map shared | 0.953 | 0.988 |
| List-heavy | 0.965 | 0.960 |
| Dashboard sparse | 0.993 | 0.979 |
| Dashboard dense | 0.978 | 0.974 |

These are 12 adjacent AB/BA pairs for each independent variant, using
the original Perceus fixture composition and the real dashboard driver.
The shared-reset candidate yields modest gains with the shared inputs
and no meaningful unique improvement. It has zero hits in the original
higher-order event region. Small application gains a few percent on
some cases but adds a larger helper and a 6% slowdown on shared
integer map. Neither approaches the prior independent list-mode gains.
Neither can eliminate temporary signals or scheduler insertion/removal.
Do not extend the production runtime based on these measurements.
The shared-reset change remains a narrow candidate for separate
cross-target evaluation; the small-app change is not compelling.
[Preparation and commands](non-perceus-timing.md) preserve the proof
and tradeoffs. No compiler or runtime files changed.

## Scope

The experimental build policy is validated. It resolves omission
without overriding either explicit setting, and without changing
inactive runtime code. Keep it local. Earlier compiler and runtime
defaults and prior experiment histories remain intact. The scope
remains well-formed values and finite successful reactions rather than
general productivity, allocation-failure equivalence or uniform
resource bounds.

## Council follow-up

The initial independent reviewers scored 9.3 (Astra) and 9.4 (Sol).
They confirmed the policy and all 69 paired timing medians. Astra found
a replay blocker: the prepared count reference pinned the original Git
revision and rejected later evidence-only commits even when compiler
and runtime hashes matched. Astra also found an incomplete restoration
path if the supplemental browser backup failed after its first move.

The timing runner now checks the relevant compiler, runtime, generated
code and fixture hashes rather than exact checkout revision. It
records the count reference and preparation revisions separately.
A fresh preparation on `2f72878` against the archived `5bb255b`
count reference passes all 57 O3 counts and 57 zero-clock native
oracles. The new verification-only command checks all 143 prepared
file hashes successfully on the later `9cef807` checkout.
The original timing manifest remains unchanged as historical evidence;
a fresh preparation uses the updated script.

The supplemental browser script installs recovery before moving the
first path and records absent originals. Recovery uses an on-filesystem
backup and preserves unprocessed paths if a move fails. The permanent
[recovery test](recovery-test.py) verifies both paths present, one
absent, and failure on the second move in disposable directories.
All three checks pass. The previous successful real browser runs
are unchanged.

[council-followup.tar.gz](council-followup.tar.gz) records the
preparation, hash verification and recovery evidence. No fresh timing
samples were taken. Native timing records retain commands, input
hashes, orders and samples, but not every executable hash or every
sample's oracle output. Positive HO execution is verified in Node
Wasm, not Chromium.

Final independent re-review of `4df418a`: Astra 9.7/10, Sol 9.6/10.
Both confirmed the replay and recovery fixes and found no remaining
blocker for local experimental use. Both independently recomputed
all 69 paired timing medians. The compiler and runtime remain
unchanged from `5bb255b`.

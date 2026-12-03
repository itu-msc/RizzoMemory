# Lifecycle and same-binary guard controls

The earlier counted lifecycle replay uses the six archived profile modules.
It checks every actual workbook and reset batch against the independent
oracle. Fresh and reused modules each run the ten original fixture cases,
with 24 repetitions per case. The raw results in `lifecycle.json.gz`
contain all 2,880 iterations. No timers run.

The same-binary gate experiment enables certified tail retention at compile
time in the ready4 fused configuration. The patch adds a volatile runtime
flag immediately before the existing preflight. A zero flag bypasses the
preflight and forces the ordinary fallback. A one executes the original
preflight. Both settings use the same native or Wasm binary. The original
compiled tail-off mode is a separate control.

The Node runner sets the gate once per module before the first workbook
setup. It does not change the gate during a workbook lifetime or between
lifetimes of a reused module. Fresh mode starts one independent module per
case and engine. Reused mode preserves the module across the original
case order, including dense before non-dense. Both policies run three
precondition replays and 21 subsequent replays of each case. Timing measures
only the trace, not reset, setup or disposal. It uses the production
workbook store and engine wrappers.

The same-binary experiment changes compilation layout and introduces one
volatile load and branch. The difference between gate off and gate on
does not estimate the exact overhead of the original compile-time flag.
Comparing the gate-off executable with the original tail-off executable
estimates the combined effect of layout and the added gate, not layout alone.

## Verification

All 40 native gate, build-type and fixture checks passed. The Node
verification checked 120 lifetimes and 2,880 replay/reset iterations:
three modes, production and counted builds, fresh and reused policies,
both sizes and all five workloads. It checks every full workbook, effective
action count and visible notification, with matched oracle digests across
all modes and lifecycles. Disposal checks require no live nodes or
attachments; counted disposal also requires no index edges. The capacity
was 16,908,288 bytes throughout.

The first native build failed because the production host did not
include assert.h. The revised scratch patch includes the header and
the successful verification used an independent scratch directory.

Source and binary hashes are in `manifest.json`. The gate production
Wasm SHA-256 is
`896212ed94932cd8734c03c09fb3022f0128402557d9fc9c20d2a44dde8c5a08`.
The original tail-off production Wasm SHA-256 is
`147d2655e49e1f6f424badc5343023c4f8de28c63eab403f160bbf8541319c4b`.
The verified trace SHA-256 is
`fb9a6f4b362db30af59ebb92a78280318a275beed12a9b3fee8ff657af5aa236`.

The gate archive preserves the exact production and counted artifacts,
native driver, commands and native verification. The separate Node
verification archive binds both artifact types and every trace. No
product or shared automatic build was edited. No elapsed samples were
collected during this preparation.

## Run

Use the archived automatic experiment and the pinned toolchain. The
verified gate scratch path is in `scratch-path.txt`.

Run timing only after coordinating the quiet window:

```sh
D=experiments/tail-retention-overhead/locality
S=$(cat "$D/scratch-path.txt")
CONTINUATION_QUIET_WINDOW=confirmed "$D/timing.sh" \
  /tmp/rizzo-tail-automatic.MVgMNq "$S" \
  "$(mktemp -u /tmp/rizzo-gate-timing.XXXXXX)"
```

The script runs four serial Node processes. Forward runs fresh then
reused, and reverse runs reused then fresh. Both orders rotate the three
engine modes by case and replay index. The raw output retains every
warm batch and core, bridge, total and outer durations. Each process
checks the exact artifact, frontend, trace, and verification hashes.
The timing script requires a fresh output directory and a confirmed quiet
window.

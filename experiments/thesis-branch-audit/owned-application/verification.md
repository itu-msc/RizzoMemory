# Native sanitizer and Node Wasm verification

All 24 rows passed: six fixtures, two compiler/runtime policies and two
targets. Each row has four executions, baseline and transfer, plain
and counted. All 96 executions returned zero and matched independent
expected stdout byte for byte. All 207 commands returned zero with
empty stderr. The 192 resource snapshots passed the existing corpus
cleanup checks.

| Fixture | Default RC mutations saved | Lean RC mutations saved |
|---|---:|---:|
| Capture | 432 | 384 |
| Pure string | 382 | 88 |
| Pure structures | 108 | 0 |
| Reactive history | 754 | 671 |
| Reactive switch | 424 | 407 |
| Output HO | 12 | 6 |

The native ASan/UBSan builds use fatal diagnostics and leak detection.
The instrumented native snapshots match every corresponding earlier
native count snapshot exactly. The instrumented Wasm snapshots match
the same configuration, logical counts, histogram and heap statistics
at every checkpoint. Requested byte counts depend on target layout.
Both targets have zero live requested bytes, signals, index edges
and wait heads at teardown. Allocation/free counts, requested byte
balance and PAP allocation/free counts pass. Lean pure structures
records 32 shared applications and no unique applications.
Lean output HO records two destination attempts, one hit and two
HO forwards, so the shared fallback and fresh destination paths both
occur. Capture exercises unique partial and saturated application
with managed captures.

The compiler pin is `966f97f9eb490d6582877c2b299e084f88e9c874`.
The compiler SHA-256 is
`b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`.
The verifier checks the archived compiler and complete pinned sources
against the existing manifest. It reconstructs the same four runtime
copies from the count experiment and verifies their hashes against
the original evidence. It also regenerates the unmodified C models
and matches the hashes from that evidence. The hosts call the actual
generated functions with the same ABI. They rename generated main
to a separate symbol and use scoped initialization and cleanup, as
in the existing corpus. Only the counted models add the existing
direct-RC counter instrumentation.

This is finite ordinary-program evidence. No generated main startup,
arbitrary host callbacks, whole-language refinement or timing is
tested here. Product code and original count artifacts remain unchanged.

## Replay

From the repository root, use the original local toolchains and archives:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
d=$(mktemp -d /tmp/rizzo-owned-verify.XXXXXX)
python3 experiments/thesis-branch-audit/owned-application/verify.py \
  --archives /tmp/rizzo-research-candidate-build.RfXRJI \
  --work "$d/work" --output "$d/result.json.gz"
```

The retained run used `/tmp/rizzo-owned-verify.x8esY3`, GCC 14.2.0,
Emscripten 4.0.10 and Node v24.21.0. The compressed evidence
[verification.json.gz](verification.json.gz) records exact command
arguments, working directories, sanitizer environment, output,
resource records and compiled artifacts' hashes. The file is a copy
of the run's result. [verification.sha256](verification.sha256)
identifies this evidence and its runner.

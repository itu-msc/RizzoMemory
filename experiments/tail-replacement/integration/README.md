# Tail replacement integration

The actual baseline compiler at `0bb9841` and the candidate compiler and
test runner are pinned in binaries-and-inputs.sha256. The scratch archive
uses the baseline source tree for both versions. The candidate replaces
only the runtime heap header and uses the candidate binaries. No shared
Dune build or product edit took place.

- Scalar off: 28 byte-identical generated C pairs. Seven valid fixtures,
  list performance off/both and typed backend off/int, default reuse and
  Perceus settings.
- Scalar int: the spreadsheet and tail replacement regression model
  both have generated tail replacement metadata with hybrid reuse,
  Perceus off and list performance both. The
  360-pair preprocess comparison across both fixtures uses schedulers 0 through 4, higher-order
  destination off/on/auto, fusion off/on, and destination on with tail
  omitted or zero, or destination zero with tail one. GCC and Emscripten
  preprocess with `-Werror=undef` and heap stats enabled. The comparison
  normalizes only assertion/report source line numbers.
- Native selected valid suites: 177 tests passed per scalar setting
  (off and int). The selection matches the historical scalar suite,
  with the two new scalar tests. The Windows test is a no-op on Linux.
- Scheduler differential: the 27 standard scheduler modes, scalar
  off/int and tail flag zero/one, all 108 configurations passed with deterministic traces, one
  20,000-event seed and seeded cursor effect output. Standard scheduler
  and destination fixtures do not emit the new scalar-tail metadata, so
  these are ordinary path compatibility checks. No nested-step
  invocation, malformed inputs, or allocation-failure probes were added.
- Real `npm test`: scalar int, fusion one, scheduler 4, destination one,
  higher-order auto, defer one, stable tail 2, heads zero. Tail zero and
  one both passed Wasm ABI smoke, four spreadsheet-core modes, and all
  35 Playwright tests. The generated spreadsheet C contains metadata.

## Reproduction

From the repository root, use the pinned binaries and toolchain:

```sh
base=experiments/tail-replacement/integration
scratch=/tmp/fresh-tail-integration
bash "$base/prepare.sh" "$scratch"
python3 "$base/compare.py" "$scratch" > "$scratch/compare.log" 2>&1
bash "$base/native.sh" "$scratch/new" > "$scratch/native.log" 2>&1
bash "$base/scheduler.sh" "$scratch/new" > "$scratch/scheduler.log" 2>&1
bash "$base/web.sh" "$scratch/new" > "$scratch/web.log" 2>&1
```

The retained actual scratch root is recorded in scratch-path.txt. The
comparison JSON records commands, exit codes, diagnostic output and both
raw and normalized C SHA256 hashes. The native, scheduler and web logs
include commands. web-build.args records the exact Emscripten flags,
and web-0.sha256 / web-1.sha256 identify the produced artifacts. The
first compatibility attempt used default reuse, so the spreadsheet did
not emit metadata; that setup assertion prompted the explicit hybrid
configuration. The second attempt exposed a diagnostic normalization
difference: Emscripten expands stderr as `(stderr)`. The initial logs
and the diagnostic-only diff are retained. Neither attempt showed a
semantic C difference.

No timings were collected or remote operations performed.

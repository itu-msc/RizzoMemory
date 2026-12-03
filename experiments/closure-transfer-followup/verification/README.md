# Ordinary fixture verification

All 224 executions passed. The matrix covers seven existing compiler-generated
fixtures, two profiles, four runtime designs, native ASan/UBSan/leak checks
and Node Wasm, with plain and counted builds on each target. All 112 counted
comparisons passed at every snapshot. No command wrote to stderr. No timing
binary was run.

The runner verified the compiler SHA256 at `966f97f`, the complete pinned source
set, each plain and instrumented runtime hash against the count matrix and
the regenerated driver hashes. Capture, pure structures and HO controls also
match the matrix's generated C hashes. The four designs run the same generated
C for a given fixture and profile.

The pure and reactive corpus hosts check their recorded independent expected
stdout byte for byte. The existing HO control host checks signal values,
updated bits, shared return identity and ordinary partial application. The
runner derives the control digest from the expected values and checks it
independently of the matrix. Counted runs balance requested bytes, allocations,
PAPs, signals and the corpus's edge counts. The runner compares the exact
logical RC deltas and application histograms using the matrix's comparison
function. Native and Wasm logical counts match, excluding byte sizes that
depend on the target. The capture and pure structures phases match the
4096-repeat count matrix after accounting for the repeated calls and
the constant setup and release costs. HO controls match the matrix directly.

Native builds use `-O0`, `-fsanitize=address,undefined`,
`-fno-sanitize-recover=all` and `-no-pie`, with leak detection and halt on
error enabled. Wasm uses Emscripten 4.0.10 at `-O1`, Node and explicit exit
runtime. The purpose is correctness, not optimized code performance.

## Full lifetime count results

The native and Wasm logical counts agree. Retained has the same savings as
blanket. Fallback counts are the sum of the two retained callback fallback
counters. Destination attempts and hits are from the events snapshot before
the heap resets its statistics.

| Profile | Fixture | Baseline RC | Blanket saved | Captured saved | Retained fallbacks | Destination attempts / hits |
|---|---|---:|---:|---:|---:|---:|
| Default | Capture | 984 | 432 | 432 | 0 | 0 / 0 |
| Default | Pure structures | 1596 | 108 | 108 | 0 | 0 / 0 |
| Default | Pure string | 2548 | 382 | 374 | 0 | 0 / 0 |
| Default | Reactive history | 5429 | 754 | 754 | 0 | 0 / 0 |
| Default | Reactive switch | 3652 | 424 | 424 | 0 | 0 / 0 |
| Default | Output HO | 43 | 12 | 10 | 0 | 0 / 0 |
| Default | HO controls | 27 | 8 | 7 | 0 | 0 / 0 |
| Ready-both | Capture | 808 | 384 | 384 | 0 | 0 / 0 |
| Ready-both | Pure structures | 1077 | 0 | 0 | 32 | 0 / 0 |
| Ready-both | Pure string | 1694 | 88 | 80 | 27 | 0 / 0 |
| Ready-both | Reactive history | 4456 | 671 | 671 | 72 | 118 / 118 |
| Ready-both | Reactive switch | 3016 | 407 | 407 | 10 | 103 / 95 |
| Ready-both | Output HO | 42 | 6 | 4 | 0 | 2 / 1 |
| Ready-both | HO controls | 27 | 5 | 4 | 0 | 1 / 0 |

The captured variant deliberately does not transfer unique empty closures.
Both profiles exercise eight such applications in pure string, two in output
HO and one in HO controls. Captured saves exactly one fewer mutation per
unique empty application. The capture fixture tests 32 unique nonempty partial
applications in both profiles and 80 default or 32 ready-both unique nonempty
saturated applications. Ready-both pure structures tests 32 retained
fallbacks and no transfer opportunity. The retained counted runtime's
known-shared assertion holds on those calls and on the other ordinary
retained fallback paths. Ready-both output HO and HO controls exercise
destination forwarding twice and once, respectively.

## Replay

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
root=$(mktemp -d /tmp/rizzo-closure-verification.XXXXXX)
python3 verify.py /tmp/rizzo-research-candidate-build.RfXRJI \
    "$root/work" "$root/verification.json.gz" --jobs 5 > "$root/run.log" 2>&1
```

The retained work directory is `/tmp/rizzo-closure-verification.IulpmA/work`.
[verification.json.gz](verification.json.gz) contains the tool versions,
input and binary hashes, commands, exact stdout, stderr, exit codes,
all snapshots and all computed comparisons. [run.log](run.log) records
the successful execution of every row.

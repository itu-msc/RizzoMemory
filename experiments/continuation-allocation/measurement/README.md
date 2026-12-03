# Continuation allocation measurement preparation

This preparation uses the exact spreadsheet artifacts from the prior dense
follow-up. The measurement scripts change no product source, host, workbook,
or JS engine.
The base repository revision is `922f536`. The archived generated C and
runtime are at the prior compiler pin `966f97f`.

## Verified baseline

Scratch: `/tmp/rizzo-continuation-measurement.hmBCwL/archive`.

The preparation checked the original manifests before copying each archive,
checked the copies, and compared the previous combined verification report
with the committed compressed report. The prior Wasm and JS verification
matches the exact copied production and counted module hashes. It has 970
operations and 20 lifetimes per engine with the same full-workbook digest.
The prior browser verification has 344 batches per engine and the same
rendered digest. The preparation did not rerun the old browser or Node matrix.

| Mode | Production Wasm SHA-256 | Counted Wasm SHA-256 |
|---|---|---|
| lean-scan | dcd17e0de1e9164ed0fad62e197bf115e0e374129c43918d6df3e376d00fd7f9 | 12f7efa28b1ac276f285f13ad2b057dd8205ec9aab864b5eb5b9f9744276cae9 |
| lean-ready | 102fd56a647c8b593def026051d0266218fa948cc8530005f19a3a656e649b03 | 9ec725401a7cc9e9884de7b38ab1a41d6af8d7a764e4295a417e8c6446058a3b |
| lean-delta | da976923855b17473b5d232b56338b2c9d2b9d24801de6d333a219852c51d47e | 5edeb9a4605eeda085616da1250cae2a5d60f9e8e95a56698616b9d6602e722f |

The native driver compiled the actual archived `spreadsheet-host.c` with
the actual generated C and runtime for each scheduler. The 60 baseline
checks cover both sizes, five scenarios, three schedulers and production
and counted builds. Each check matches every cell and effective action
count against the independent workbook oracle before the trace, after
each batch, after each reset batch and after reset completion. Disposal
leaves zero live nodes and attachments, plus zero edges for counted
builds. Startup is checked but not timed.

The allocation profiler also passed all ten cases on each scheduler in
both native and Wasm. The profiler is an adaptation of the previous
allocation study, not the production counted module. Large dense event
counts reproduce the earlier scan and ready results:

| Mode | Target | Allocator requests | Requested bytes | PAP allocations | RC writes |
|---|---|---:|---:|---:|---:|
| lean-scan | native and Wasm | 83,252 | 2,530,944 | 33,306 | 316,368 |
| lean-ready | native and Wasm | 83,252 | 2,530,944 | 33,306 | 316,368 |
| lean-delta | native | 83,260 | 2,563,584 | 33,306 | 316,368 |
| lean-delta | Wasm | 83,256 | 2,546,304 | 33,306 | 316,368 |

See scratch `native-baseline-verification.json`, each
`native/MODE/build.json`, `native/MODE/verification.json`,
`profile-MODE/metadata.json`, `profile-MODE/native-counts.json`
and `profile-MODE/wasm-counts.json`. The profiles include source-site
counts, the compiled artifact hashes, and exact build commands. Requested
bytes exclude the allocator prefix and host buffers.

## Prepare or import a variant

Run from the repository root. To prepare another baseline, use a new
directory that does not yet exist.

```sh
M=experiments/continuation-allocation/measurement
S=/tmp/rizzo-continuation-measurement.hmBCwL/archive
# To reconstruct, use a different directory:
# S="$(mktemp -d /tmp/rizzo-continuation-measurement.XXXXXX)/archive"
# "$M/prepare.sh" "$S"
```

A variant worker supplies a directory with these exact source and module
inputs:

- `src/runtime/`: the isolated runtime that produced its Wasm.
- `web/.build/{spreadsheet.c,spreadsheet-counted.c}`: actual emitted C,
  with only the usual formula instrumentation in the counted C.
- `web/src/generated/{spreadsheet,spreadsheet-counted}.{mjs,wasm}`: both
  module pairs from that source with the same scheduler and compiler
  options as the named reference.
- The unchanged `web/spreadsheet-host.c`, `web/spreadsheet.rizz`,
  `web/spreadsheet.html` and `web/src/spreadsheet/`.

Retain the original compiler and Emscripten commands, source and module
hashes with the variant. The registration script imports the module pairs,
checks the frontend identity and builds the unchanged production bundle.
It compiles native against the same supplied source and lean scheduler
flags. Its last argument explicitly identifies the value of
`RZ_HEAP_DELAY_FUSION` used to build the Wasm; it does not infer that
value from the mode label. If the implementation uses other build flags,
adapt the native and profile commands to match before comparison. Do not
compare an enabled Wasm module with a disabled native build.

```sh
"$M/run.sh" "$S" register thunk-ready lean-ready /path/to/exact-archive 1
```

Use distinct mode names for each isolated build, including a new compiler
with fusion disabled if needed. Registration verifies the new Node
production/counted modules against JS, verifies the browser bundle, and
compiles and verifies native production/counted against the ten fixtures.
It does not rerun baseline oracles. It refuses to replace prior artifacts.

## Counts

The production binaries are never profiled. Generate an independently
counted module pair for each variant from its exact raw generated C and
runtime. The adapted profiler fails on unexpected source shapes rather
than guessing allocation-site mappings. If new provenance or allocation
paths change the textual instrumentation anchors, review those anchors
and the RC mutation coverage before counting. The probe can count the
optional `RZ_HEAP_DELAY_FUSION_HIT()` hook; it does not change the
production ABI or the timing build. Compare source-site labels, not numeric
site identifiers across distinct generated C files.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 "$M/profile.py" "$S/profile-thunk-ready" \
  --archive "$S/thunk-ready" --profile lean-ready --delay-fusion 1
python3 "$M/profile-run.py" "$S" "$S/profile-thunk-ready"
```

The native profile checks the same batch outputs as the ordinary native
verifier. The Wasm profile checks the full workbook, projection,
publication and disposal against the oracle and instrumented JS. Both
record the event region, excluding setup, reset and disposal. The runner
checks allocation-site totals against allocator totals and native formula
and step counts against Wasm. Compare requested bytes within each target;
pointer and scheduler storage layouts can differ.

## Timing only after parent confirmation

No performance samples have been collected by this preparation. Do not
launch timing while any worker is compiling, verifying, profiling or
running another benchmark. When the parent confirms the quiet window,
run:

```sh
CONTINUATION_QUIET_WINDOW=confirmed "$M/run.sh" "$S" time \
  "$S/comparison-first" lean-scan lean-ready lean-delta \
  fusion-lean-scan-1 fusion-lean-ready-0 fusion-lean-ready-1 fusion-lean-delta-1
```

Include all distinct variant modes in the requested order. The wrapper
requires all three lean controls and at least one variant and refuses
existing output paths. It merges exact prior and variant verification
reports, rechecks module/bundle manifests, and runs native, Node, then
browser serially. Browser output names use the fresh directory basename;
choose a new basename for each repetition. Repeat with reversed variant
order if requested, using another fresh output directory. Do not combine
historical and new raw timing distributions.

Native records 21 warm replays after three untimed preconditioning replays
by default. Only the actual `sheet_apply` call is timed with
`CLOCK_MONOTONIC`. Packing, checks, collection, reset, startup, JSON
output and disposal are outside that interval. The driver checks initial
and final full-workbook outputs and every effective batch count.
Production and counted binaries have independent verification reports,
and only production is timeable. A process executes all warm samples for
one mode/case; the mode order rotates between cases. These are not paired
native samples between different binaries.

The existing Node and browser runners measure the same traces and reset
edits, with 21 warm samples and no cold Node trials. Node rotates engine
order each sample. Each browser bundle has its own paired JS/Wasm
samples, and the bundles run serially in the given order. Browser and
Node core include host apply but not Wasm packing. They record bridge,
total and outer time as well. Browser is not a paint measurement.

The native output contains the binary hashes and fixture
hashes, plus raw per-batch nanoseconds and summary core milliseconds.
Node and browser output include actual module hashes. The Node runner
checks the production Wasm digest against the merged oracle report;
browser checks the binary actually fetched. No counted module enters
the timing paths.

## Verified isolated fusion modules

The parent supplied the compiler executable
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`
with the emitter source hash
`d983a06fadc8787c671ad8331bf59033ce86545acf5b2eb78a3cf579d08c3819`
and runtime heap header hash
`595705f526b78b5f1c8019664dbe8efd978fa0cd521b551af132dae946a57df7`.
The inputs are retained at `/tmp/rizzo-continuation-fusion-input.0q8iC6`.
The copied compiler runs from its expected `_build/default/src/bin/main.exe`
layout with the matching archived runtime. All variants use the prior
compiler options, same host, model, and frontend, and named lean flags.

The three opt-in modules and the new-compiler ready disabled control
passed 80 native production/counted case checks, the complete Node
production/counted workbook oracle and browser verification. Every checked workbook cell and effective action count matches the
independent oracle. All modules passed disposal checks. No startup or timing
samples were taken.

| Mode | Production Wasm SHA-256 | Counted Wasm SHA-256 |
|---|---|---|
| fusion-lean-scan-1 | 502ed9c9def8184796bee04b89a29bd4718d35ac3d5c1b594edfb43bc5b57ab2 | f5f5523f1c8a1efa83eed07a5dd71f4f5620d25a22f553e44f127e2a41607107 |
| fusion-lean-ready-0 | b7bcea7de805b6aa3065dc7277dd414efe0c3ed40a5392b3083d2559b5173ff7 | cdbd341a627fd3be294ad8df0a03e454e6ed66cf4c21ae4f7e30f3b6955c4a26 |
| fusion-lean-ready-1 | 7e53fb477822c6f4b40fd45c0ebcae9a9788d4384c50a1a396f054cc008b5578 | cb19cc51ddc4c270719827653cfaa5a7f47cdf6c2d8baf1bc5087809890b312d |
| fusion-lean-delta-1 | 4b583612a134869570c9d4e9241cea12df509db46f6234062d5824e2402a1716 | 3690d3d49b7efee0dcf28c7c3fd4284005c2d9284e33301d4cc5b333f9b4841d |

All three on/off pairs have byte-identical generated and counted C.
All three off pairs have the prior loader bytes but different Wasm hashes.
The full hash record is `$S/fusion-off-comparison.json`. Include
`fusion-lean-ready-0` in timing as the same-compiler reference.
The scan and delta disabled modules remain in the input directory and
are not registered for timing. The ready disabled control matches
the earlier ready profile in all ten native and Wasm event counters.

On all three enabled schedulers and both targets, the large-case savings
are identical to the proof prediction:

| Scenario, 1,280 rows | Fusion hits | Allocator requests removed | Requested bytes removed | RC writes removed |
|---|---:|---:|---:|---:|
| Dense | 16,653 | 16,653 | 532,896 | 49,959 |
| Sparse | 168 | 168 | 5,376 | 504 |
| Switch | 128 | 128 | 4,096 | 384 |
| Churn | 116 | 116 | 3,712 | 348 |
| Diamond | 192 | 192 | 6,144 | 576 |

In large dense the enabled lean scan and ready profiles have 66,599
requests, 1,998,048 requested bytes, 16,653 PAP allocations and
266,409 RC writes. Enabled lean delta has 66,607 requests and
2,030,688 requested native bytes, or 66,603 requests and 2,013,408
Wasm bytes. Delta's PAP and RC counts match the other modes. The
target-specific scheduler storage explains the differing request
totals; all same-target savings are the same. Counts establish the
eliminated operations, not their elapsed cost.

Use `build-fusion.sh` to reproduce with a fresh input directory containing
the same compiler/runtime layout and the source hashes. It builds and
registers a single profile. Its optional last argument `build-only`
leaves the emitted module pairs in that input directory without
registration. The scratch retains exact source and module manifests,
compiler/emcc arguments, independent native/Node/browser reports and
all raw count JSON per mode.

The first copy of the compiler executable used the wrong directory
layout and could not find the runtime. The first ready profile attempt
also lacked Emscripten in its shell PATH. Both are preserved as setup
failures, not product test failures. The successful fresh builds used
the expected compiler layout and sourced the Emscripten environment.

No performance samples were collected during this task. Timing requires
the parent's explicit quiet-window confirmation.

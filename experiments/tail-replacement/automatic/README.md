# Automatic tail replacement: exact spreadsheet matrix

Scratch: `/tmp/rizzo-tail-automatic.MVgMNq`.

The new compiler emitted the unmodified spreadsheet from `d6bd48ac531411d758e69d03b24de9c312fb5461`. Its SHA-256 is `26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769`. The runtime heap header SHA-256 is `5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc`. The exact same emitted C, SHA-256 `e88375ef6a23735cdf1703a46001046a3808c13697094be5fa2d767a9b39f039`, is present in all six new configurations. It contains the compiler-emitted metadata:

```c
static rz_fun *rz_tail_replacement_formula(rz_fun *fn) {
    if (fn == rizz_map_SCALAR_CONTINUATION_THUNK0) return rizz_sheet_dependent_value;
    return NULL;
}
```

No patch was applied to the generated production C or runtime. The counted C has the ordinary formula-call counters from the workbook build script. The separate profile builds have disposable counter instrumentation and are not timing artifacts.

The product baseline uses the exact archived Wasm, C and runtime at source `7f8980f9f6bacd38d9bd1356e018d1415f64deb8`, compiler `966f97f9eb490d6582877c2b299e084f88e9c874`. The old compiler SHA-256 is `b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`. The preparation checked the old generated C and Wasm against the old manifests, the runtime against the earlier profiler hashes and source files against Git. Native production and counted binaries were built against those same archived inputs. The product configurations have no scalar optimization or delay fusion.

All new configurations use reuse=hybrid, perceus=off, list=both, scalar=int, typed=off, and destination=1. The name encodes delay fusion (f) and tail replacement (t). The ready scheduler has flags 11 (defer=1, stable=2). The scan scheduler has flags 1 (defer=0, stable=0).

## Results

Large dense event counts are identical in native and Node Wasm:

| Mode | Allocation calls | RC writes | Tail replacement hits |
|---|---:|---:|---:|
| product-ready | 83,252 | 316,368 | 0 |
| product-scan | 83,252 | 316,368 | 0 |
| ready-f1-t0 | 66,599 | 199,849 | 0 |
| ready-f1-t1 | 39 | 169 | 16,640 |
| scan-f1-t0 | 66,599 | 199,849 | 0 |
| scan-f1-t1 | 39 | 169 | 16,640 |
| ready-f0-t0 | 83,252 | 216,528 | 0 |
| ready-f0-t1 | 52 | 208 | 16,640 |

With fusion on, every replacement removes four allocation and free calls and 12 RC writes. With fusion off, every replacement removes five allocation and free calls and 13 RC writes. The 128-row dense case has 1,664 hits. All four other scenarios have zero hits and unchanged event metrics. Setup records are equal with the tail flag off and on, including all setup allocation and RC sites. Outside the scalar continuation and its runtime operations, all allocation sites, generated site hits, unrelated counter values, work and disposal records match. The profiler counts actual pointer increments, decrements, and direct zero writes. It attributes explicit generated inc/dec calls to their source sites and other runtime-owned mutations to their actual core write site. The per-site RC counts sum to the aggregate metric for every setup and event case.

The native driver passed all 160 mode/size/scenario/production-or-counted checks against the exact prior binary fixtures. Node production and counted verification passed 970 events and 20 lifetimes per mode, with the same JS oracle SHA-256 `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. The profile replay also passed all cases for both targets. The graph driver checked sharing and retained graph identity on six ordinary workbook lifetimes per new mode. With replacement on, it called the emitted metadata and checked the exact formula function, app/delay/PAP/tail identities, owner head, capture, global reference count, and disposal. The shared global equality trace passed both targets, both sizes and both build types across all eight modes.

## Reproduction and timing artifact contract

Run these scripts in a fresh scratch directory with the pinned compiler and prior archive present:

```sh
D=experiments/tail-replacement/automatic
S=$(mktemp -u /tmp/rizzo-tail-automatic.XXXXXX)
"$D/prepare.sh" "$S"
"$D/build.sh" "$S" > "$S/build.log" 2>&1
"$D/profile.sh" "$S" > "$S/profile.log" 2>&1
"$D/graph.sh" "$S" > "$S/graph.log" 2>&1
python3 "$D/check.py" "$S" > "$S/check.json"
E=$(mktemp -d /tmp/rizzo-tail-archive.XXXXXX)/evidence
"$D/archive.sh" "$S" "$E"
```

The production binary for each mode is `$S/native/$mode/production`. The native verification report pins its hashes, source inputs and exact fixture hashes. Node production and counted modules are `$S/$mode/web/src/generated/spreadsheet{,-counted}.{mjs,wasm}`. The mode-specific `$S/$mode.inputs.sha256` pins the module bytes. `$S/modes.txt` lists the eight modes. Each `$S/$mode/mode.json` records scheduler and flags. Register the exact modules with the unchanged prior lean-ready frontend. Use `$S/native-verification.json` and `$S/node-verification.json` to gate timing. The native measurement driver accepts the eight mode names with its normal `time` command. No elapsed samples were collected by this preparation. The separate timing matrix is documented in results/.

The retained `evidence.tar.gz` includes exact compiled production and counted artifacts, generated C, source/runtime inputs, fixtures, metadata, graph and profile artifacts, raw per-site reports, build commands and verification logs. `evidence.sha256` covers each member, and `archive-check.log` records the extraction hash check. `runners.sha256` pins the repository scripts used by this experiment. `check.json` records the checked comparisons.

The original archive command is retained as archive-original.sh with the
hash recorded in runners.sha256. The revised archive.sh requires a fresh
output directory, so replay cannot replace the reviewed records. The
change affects evidence packaging only; production inputs and archived
measurements are unchanged.

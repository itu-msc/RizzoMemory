# Automatic tail replacement browser verification

All eight production bundles passed 344 DOM oracle batches per engine,
5,504 batch checks in total. Each JS and Wasm report has the expected digest:

`3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.

The existing Chromium replay asserts that JS fetches no Wasm and that
Wasm fetches exactly one module with the registered production SHA-256.
The production and counted modules both match the completed Node oracle
reports. The preflight also checks the native binary hashes, native
per-mode reports, fixture hashes and all eight input manifests.

The registration script copies the exact production and counted module
pairs into isolated frontends. Each input's spreadsheet source, HTML,
package files, Vite configuration and non-generated frontend source
match the prior verified lean-ready frontend. The registration script
builds Vite bundles without compiling Wasm. Each bundle keeps the
original scheduler and flags, either `[4,11]` or `[0,1]`.

The registered artifacts remain in
`/tmp/rizzo-tail-automatic.MVgMNq/browser`. Dependencies are copied into
this browser scratch directory. No shared web files changed.
Chromium 159.0.8154.6, Node 24.21.0 and Vite 8.4.0 were used.

[evidence.tar.gz](evidence.tar.gz) retains the exact browser bundles,
source manifests and their inputs, native binaries, fixtures, oracle
reports, runner hashes, toolchain hashes and verification logs.
[evidence.sha256](evidence.sha256) covers all 948 archive members.
Extraction, hash verification and oracle report checks passed.
[prepare.sh](prepare.sh), [check-inputs.py](check-inputs.py) and
[archive.sh](archive.sh) record the procedure.

## Timing

All browser build and verification jobs have stopped. No elapsed
benchmark samples were collected. Run the wrapper only in the parent
thread's confirmed quiet window:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed
S=/tmp/rizzo-tail-automatic.MVgMNq
B=experiments/tail-replacement/automatic/browser
"$B/timing.sh" "$S" "$S/browser-forward" forward
"$B/timing.sh" "$S" "$S/browser-reverse" reverse
```

The wrapper checks the runner, toolchain, bundle and frontend hashes,
and binds the native, Node and DOM oracle reports to the inputs.
It uses the existing paired JS/Wasm runner serially, with 21 samples
per engine and case by default, all five scenarios and both 128 and
1280 rows. Each invocation records mode order and writes distinct
output files. Do not run browser timing alongside native or Node
timing.

Forward mode order: product-ready, product-scan, ready-f1-t0,
ready-f1-t1, scan-f1-t0, scan-f1-t1, ready-f0-t0, ready-f0-t1.
Reverse mode order is the exact reverse.

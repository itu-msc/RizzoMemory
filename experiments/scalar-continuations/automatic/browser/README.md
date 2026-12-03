# Automatic scalar continuation Chromium verification

All eight production bundles passed 344 DOM oracle batches per engine,
5,504 batch checks in total. Every JS and Wasm digest matched the existing
oracle:

`3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.

The existing browser replay checked that JS fetched no Wasm and that Wasm
fetched exactly one module with the registered production SHA-256.

The eight bundles compare original and automatic scalar continuations,
typed off/int and delay fusion off/on. The preflight checked the native
binaries and fixture hashes, Node oracle module hashes, exact input
manifests, and the unchanged spreadsheet source in both fusion roots.
The source frontend matches the prior verified lean-ready frontend. The
registration script copied all eight production and counted loader/module
pairs into isolated frontends and built production Vite bundles without
recompiling Wasm. All bundle, frontend and imported artifact hashes passed.
The pinned versions were Chromium 159.0.8154.6, Node 24.21.0 and Vite 8.4.0.

The registered artifacts remain in
`/tmp/rizzo-scalar-automatic.gWXlg0/browser/fusion-1` and
`/tmp/rizzo-scalar-automatic.gWXlg0/browser/fusion-0`.
Dependencies were copied into the automatic browser scratch root. The
prior reference and clone evidence were read only.

[evidence.tar.gz](evidence.tar.gz) retains the eight production bundles,
sources, loaders, modules, build logs, browser verification reports,
input manifests, native and Node oracle reports, and toolchain hashes.
[evidence.sha256](evidence.sha256) covers all 574 archive members.
Extraction and verification passed. [prepare.sh](prepare.sh),
[check-inputs.py](check-inputs.py), and [archive.sh](archive.sh) record
the procedure.

## Timing

All browser builds and verification jobs have stopped. No elapsed
benchmark samples were collected. The timing wrapper requires a confirmed
quiet window. Run serially, with fresh output paths:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed
S=/tmp/rizzo-scalar-automatic.gWXlg0
B=experiments/scalar-continuations/automatic/browser
"$B/timing.sh" "$S" 1 "$S/browser-comparison-on-first" forward
"$B/timing.sh" "$S" 1 "$S/browser-comparison-on-reverse" reverse
"$B/timing.sh" "$S" 0 "$S/browser-comparison-off-first" forward
"$B/timing.sh" "$S" 0 "$S/browser-comparison-off-reverse" reverse
```

The wrapper checks the immutable bundle, frontend and runner hashes and
binds the Node and DOM oracle reports to the registered modules. It uses
the existing paired JS/Wasm browser runner, 21 samples per engine and
case by default, and all five scenarios at 128 and 1280 rows. Do not run
multiple timing processes concurrently.

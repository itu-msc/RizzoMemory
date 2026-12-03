# Clone Chromium verification

All eight production bundles passed 344 DOM oracle batches per engine, 5,504
batch checks in total. The JavaScript and Wasm digests matched the existing
oracle in every bundle:
`3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.
The browser runner checked that JS fetched no Wasm and Wasm fetched exactly
one module whose SHA-256 matched the registered production module.

The eight bundles compare original and clone with typed off/int and fusion
off/on. The checked frontend matches the source clone and the previously
verified lean-ready frontend. The baseline registration script copied each
exact production and counted loader/module pair into an isolated frontend,
then built the production Vite bundle. It did not recompile Wasm. Its full
bundle manifest and the original clone input manifest passed their checks.
The existing Node verification report also matches every registered Wasm and
the unchanged JS engine. The browser, Node and Vite versions were
159.0.8154.6, 24.21.0 and 8.4.0 respectively.

The artifacts remain in
`/tmp/rizzo-scalar-clone.xWs9Sc/browser/fusion-1` and
`/tmp/rizzo-scalar-clone.xWs9Sc/browser/fusion-0`. The isolated dependency
copy is under the browser scratch root. No shared frontend was edited.

[Evidence archive](evidence.tar.gz) retains the eight exact production
bundles, sources, loaders, Wasm, build logs, browser verification JSON,
verification stderr, input checks, Node reports and toolchain hashes.
[evidence.sha256](evidence.sha256) covers all 546 archive members.
Extraction and verification passed. [prepare.sh](prepare.sh) records the
registration and verification procedure.

## Timing

All build and verification jobs have stopped. No elapsed benchmark samples
were collected. Use the unchanged baseline browser runner, serially, after
the parent confirms the quiet window. This command compares the four modes
with fusion enabled and includes paired JS controls for each mode:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed
S=/tmp/rizzo-scalar-clone.xWs9Sc
B=experiments/scalar-continuations/clone/browser
"$B/timing.sh" "$S" 1 "$S/browser-comparison-on-first" forward
"$B/timing.sh" "$S" 1 "$S/browser-comparison-on-reverse" reverse
```

Each run checks the exact module, bundle, frontend and runner hashes against
the retained manifests and binds the existing Node/DOM oracle reports to
the artifacts. It creates a fresh output directory and uses 21 retained
samples per engine and case, with three precondition replays. The output
covers both row sizes and all five scenarios. Use fusion argument `0` and
distinct output paths to compare the no-fusion bundles if needed. Do not
run multiple timing processes simultaneously.

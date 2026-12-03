# Shared root dispatch verification

The experiment uses the production and counted workbook artifacts in
`/tmp/rizzo-tail-overhead.agnsXw` and the prior reference artifacts in
`/tmp/rizzo-tail-automatic.MVgMNq`. No product sources changed. No elapsed
benchmark samples were collected.

## Regression

[regression.py](regression.py) reuses the unchanged
[regression driver](../../tail-replacement/regression/driver.c), model,
command runner and independent oracle. It regenerates both source
variants with the pinned compiler and requires byte equality with the
historical generated C before any transformation. It applies the exact
feasibility B runtime patch and requires byte equality with the workbook
B heap.h. The combined table reads the original fusion and replacement
maps and uses exact function pointer comparisons in fusion order. It
does not infer eligibility from symbol names or assume a cardinality.
It requires the certified formula targets to be a subset of the fusion
targets. The scalar-off source lacks replacement metadata and remains
unchanged. The generator also reproduces the exact feasibility workbook
B C byte for byte.

All 64 execution rows passed, with 32 native ASan/UBSan/leak runs and
32 Node Wasm assertion runs. The original matrix crosses scalar off/Int,
scheduler 0/4, destination off/on, fusion off/on and tail replacement
off/on. All 133 commands exited successfully with empty stderr.

| Rows | Replacement hits per row | Total hits |
| --- | ---: | ---: |
| 4 B active (Int, destination, fusion, retention) | 38 | 152 |
| 4 Int retention with fusion disabled (A preflight) | 38 | 152 |
| 56 other configurations | 0 | 0 |

The unchanged driver verifies each of the four independently shared
shells, subsequent eligible graph retention, signed boundary values,
dynamic upstream switching with downstream dependents, exact counts and
scheduler subscriptions, equality and graph print output, managed and
effectful fallbacks, and ordered random effects. Each row's output hash
and hit count match the corresponding historical report. The common
stdout oracle SHA-256 is
`20d40c8296230f846f4ed364b9e90b2687e5696d46d5d3783aa290f595ebb5bb`.

The result checks these valid generated programs only. It does not
establish arbitrary-program correctness or product compiler integration.
The 60 inactive rows exercise configuration controls, not shared
dispatch. The regression records binary hashes but does not preserve
the disposable binaries themselves, as in the original driver.

## Production browser

Four new production Vite bundles use the verified prior frontend and
the exact production/counting Wasm and loaders from the feasibility
experiment. All four pass 344 DOM oracle batches per JS and Wasm
engine, 2,752 fresh batch checks. The replay asserts zero Wasm fetches
for JS, exactly one Wasm fetch for Wasm, and equality of that response
body hash with the registered production Wasm. Chrome 159.0.8154.6,
Node 24.21.0 and Vite 8.4.0 match the prior toolchain.

| Bundle | Fetched production Wasm SHA-256 |
| --- | --- |
| ready-f1-a | `c5d13bd2f816fb66d3e52ed5f5fb29ad8eb3da5f5d479e51efcf0d54111e1a3d` |
| ready-f1-b | `110d37494a65a3983563ed6053e1632892c167deb9e67c700fb1a529626ac513` |
| scan-f1-a | `a167a884844c87dbef1e49b24b5fbfc0ebc12e3ede3786d084d4bb0a184e23e8` |
| scan-f1-b | `5d90dc160e266f39e0a0abafe65675e38629184ed33fd1691e16f13b4fd498e6` |

The common DOM digest is
`3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.
Five preverified control bundles (product scan and ready/scan original
tail off/on) were copied and hash-checked, not replayed. Across the
nine registered bundles the reports account for 6,192 batch checks.
The checker binds the exact browser Wasm to the native and Node
workbook verification inputs and verifies the production/counting
Node oracle. Browser verification uses production only.

The browser evidence archive contains 969 hash-checked members,
including the registered source and dist bundles, prior anchor frontend,
oracle reports and input manifests. The dependency installation and
original native/Wasm build evidence remain in the prior scratch and
feasibility archives.

## Replay

For regression correctness with fresh evidence:

```bash
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
V=experiments/tail-retention-overhead/verification
E=$(mktemp -d)/regression
python3 "$V/regression.py" --compiler /tmp/rizzo-tail-automatic.MVgMNq/compiler.exe --evidence "$E"
python3 "$V/regression-check.py" "$E"
```

[browser-prepare.sh](browser-prepare.sh) records initial browser
registration and verification. It requires the scratch browser
directory not to exist. To recheck the existing registration without
launching Chromium:

```bash
python3 "$V/browser-check.py" /tmp/rizzo-tail-overhead.agnsXw
```

## Timing replay

The subsequent [DOM timing results](../results/dom/README.md) use this wrapper. Only run in the coordinator's confirmed quiet window, serially:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed
S=/tmp/rizzo-tail-overhead.agnsXw
V=experiments/tail-retention-overhead/verification
"$V/browser-timing.sh" "$S" "$S/browser-B-forward" forward
"$V/browser-timing.sh" "$S" "$S/browser-B-reverse" reverse
```

The forward order is product-scan, ready-f1-t0, ready-f1-t1,
ready-f1-b, scan-f1-t0, scan-f1-t1, scan-f1-b. Reverse uses the
exact reversed mode order. Every bundle has its paired JS engine,
and the original timer alternates JS/Wasm order by replay. The wrapper
checks the registered artifacts and oracle reports again, then uses
21 warm samples per engine and case by default. Both 128 and 1280 rows
and all five scenarios are included. A is verified but excluded from
this requested timing comparison. Browser timing must not overlap
native or Node timing.

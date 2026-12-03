# Spreadsheet web research

Three actual production bundles passed the production grid checks. The completed measurements are summarized in [results.md](results.md). The local archives remain at `/tmp/rizzo-sheet-web-research.h3f5rt`.

## Build matrix

| Mode | Source revision | Compiler pin | Compiler settings | Spreadsheet scheduler |
| --- | --- | --- | --- | --- |
| published-scan | c299016 | c299016 | defaults | published default scan |
| published-ready | c299016 | c299016 | defaults | ready blocks (4) |
| lean-ready | 7f8980f | 966f97f | hybrid reuse, Perceus off, list both, typed off | ready blocks (4), defer 1, singleton stable tail 2, destination 1, channel heads 0, HO auto |

The published compiler uses the original eager reset/reuse implementation without the candidate optimization switches. The candidate compiler source, dune project and opam file have no diff between 966f97f and 7f8980f. All builds use their respective archive stdlib and runtime. The HO auto header selects HO destination only for scheduler 4 with destination passing enabled. The build logs retain the exact compiler and Emscripten invocations. No production timing uses the counted Wasm module.

The published and candidate archives have identical `web/src/spreadsheet/`, `web/spreadsheet.html`, `web/spreadsheet.rizz`, browser benchmark, and lock file. The web diff is limited to Node benchmark introspection, build exports, host introspection and core test options. The grid renderer, formulas, JS engine, Wasm adapter and shared store are unchanged. The archives use symlinks to the existing dependencies. No changes to the active web bundle or remote.

## Reproduction

Run at repository root. The toolchain already exists locally; no installation or network is needed.

```sh
scripts=experiments/web-research-evaluation/spreadsheet
scratch=/tmp/rizzo-sheet-web-research.h3f5rt
# To rebuild in a fresh directory:
# scratch=$(mktemp -d /tmp/rizzo-sheet-web-research.XXXXXX)
# "$scripts/prepare.sh" "$scratch"
"$scripts/run.sh" "$scratch" verify
```

Verification has already completed on this scratch directory. The recorded hashes and build arguments are under `verification/`. The valid-input verifier uses the repository oracle and production adapters. It checks the full workbook, 96-cell projection, effective action count, publications and disposal for every seeded batch, then repeats with individual edits. Both production and counted modules pass 970 operations over 20 lifetimes per mode. Reset edits restore the full initial workbook. The shared full-output digest is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.

The Chromium verifier loads each archive's production `dist` via Vite preview, checks the visible DOM values, projection, selector, attachment and global controls after every batch, and hashes the actual fetched Wasm binary to match the generated artifact. JS fetches no Wasm. Each browser engine and build passes 344 batches with identical rendered-output digest `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`. The existing eight spreadsheet Playwright cases also pass on each bundle. They verify real trusted edits, switches, child lifetimes, pagination and replay. No new malformed-input or security tests are run.

## Quiet-period measurements

Do not run alongside other benchmarks, builds or browser jobs. Recommended minimum is three modes, both sizes, all five existing scenarios, 21 warm samples and seven cold Node samples. Use the existing browser runner unmodified, with 21 warm samples, 21 trusted Enter trials per input and a separate 500 ms profile per engine. Browser mode order is baseline scan, published ready control, candidate. If time permits repeat with reverse order to test drift. Each mode has its own paired JS measurements. Node rotates all four engines between samples.

```sh
"$scripts/run.sh" "$scratch" node 21 7
"$scripts/run.sh" "$scratch" browser 21 21 500
# Optional reverse-order browser replication:
# "$scripts/run.sh" "$scratch" browser 21 21 500 reverse
```

Raw output resides in `$scratch/node-timings.json` and `$scratch/{published-scan,published-ready,lean-ready}.browser-first.json`. Copy only completed raw reports to this experiment directory after the quiet period. Browser user agent, clock resolution, OS, CPU and sample counts are recorded by the existing runner. Node records its version, V8, CPU, OS, artifact hashes, seed, modes and counts. The verification manifests pin the artifacts. The Node timing path uses the same adapter, store, trace, reset, warm iteration count and timing API as the existing Node runner, with a rotating four-engine comparison that avoids the existing runner's malformed-input and extended experimental workloads. The measured results use this path. For a full replay with new outputs, prepare a fresh scratch directory as documented above.

## What the measurements mean

The workbook has 128 or 1,280 rows, two integer inputs, a diamond, a selected-branch formula, one globally driven formula and an optional child per row. Every measurement uses the same fixed 12-row by eight-column projection and seed 0x9b3472a1. Sparse uses 64 batches; dense uses 12; switch, churn and diamond use 32 each. Dense means a global-input fanout, not arbitrary many-cell edits. Switch changes a row's source; churn attaches or detaches a child. JavaScript and Wasm implement the same workbook, not a general spreadsheet parser or a general arbitrary graph. Both publish only the settled projection after each ordered batch.

- Node core is the duration of engine execution inside `store.js:measure`. Wasm includes C host validation and dispatch; JavaScript directly invokes its incremental graph after JS validation. Wasm input packing is outside core. Bridge is total minus core, which includes packing, projection collection and comparison, callback and timer overhead. Node has one no-op subscriber and no DOM.
- Browser core is the same engine metric. Browser bridge also includes the shared synchronous DOM callback, global input and row control updates. Total sums per-batch transaction durations. Outer times the complete replay, which includes creation of timing records and loop overhead but excludes untimed input reset, verification and paint. Browser timestamps can round short transactions to zero; outer is more useful for those cases.
- Trusted Enter trials measure the handler through the second requestAnimationFrame callback. This is a frame opportunity proxy, not paint completion, keyboard-to-photon latency, or OS input dispatch. Browser startup and navigation are not timed by the existing browser runner. Browser verification confirms that the production bundle starts and fetches the correct Wasm, not how fast it starts.
- Node cold samples use a fresh process. Load includes engine adapter import and Wasm module import, file read and instantiation. Common imports, trace preparation, process launch and disposal are outside the interval. Setup includes graph creation, initial projection and subscriber registration. First is the first transaction. Through-first sums these phases. This is not browser fetch, navigation or render startup.
- The separate CDP renderer profile includes resets and profiler overhead, not just core. Do not combine its samples with elapsed-time samples.
- The verifier records actual production Wasm linear-memory capacity at startup, after replay and after disposal. Every mode has 16,908,288 bytes of linear capacity at every sampled point, including after disposal. This is reserved capacity, not used heap or allocation traffic. The counted scheduler index reports 464,272 bytes at 1,280 rows before replay for both ready variants, 464,528 after child churn, and 32,768 reserved bytes after disposal with zero live edges. This is runtime-reported index storage, not JS memory, browser RSS, or all allocations. No comparable JS retained heap measurement is available. The asset size manifests list uncompressed on-disk Wasm, loader, JS and CSS separately, not downloaded network bytes or heap size.

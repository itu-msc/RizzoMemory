# Typed-int ready4 workbook preparation

Base d6bd48ac531411d758e69d03b24de9c312fb5461. The compiler is the exact existing executable, SHA-256 5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b. No Dune rebuild. The current runtime and stdlib match the archived inputs. The original and copied compiler, backend source and heap header hashes passed their post-build check.

Fresh native, Node production/counting Wasm, Chromium production and native/Wasm allocation-count checks passed for typed=int with fusion=0 and fusion=1. Each native mode checks production and counted across ten cases. Each Node mode checks the full oracle. Chromium rendered 344 batches per engine and matched digest 3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31 in both modes. Timing binaries are the production builds, not the allocator or formula counted builds.

The emitted C for both typed-int modes has SHA-256 718d3dad075b3e30e5e2765a777ef5bc79b02f97aa87d9309b2961e6298ff638. The typed-off control has SHA-256 3635b034f16d38f11e69a918c4d33e7715e48511e568aa0142de7645af0c25e9. The generated diff shows five guarded raw int64 formula functions and their existing boxed fallback bodies. The continuation metadata, PAP creation and callback wrappers are unchanged. The selected formula stays boxed. Both typed modes use reuse=hybrid, perceus=off, list=both, typed=int, scheduler=4, destination=1, defer=1, stable-tail=2, channel-heads=0 and the unchanged HO auto policy. The only runtime flag difference is delay fusion. See inputs/*.args for exact compiler and emcc commands.

The prior typed-off production and counted controls were copied from /tmp/rizzo-continuation-measurement.hmBCwL/archive and their module/bundle manifests verified. Their full prior allocation count records were copied from /tmp/rizzo-delay-fusion-counts.Hn1sPu/archive after checking committed member hashes. Compare typed-vs-off-counts.json. Both targets and both fusion values show identical event metrics except box_dec_calls and their corresponding noop_box_dec. Dense has no difference. Sparse removes 112 no-op decrements at both row sizes. All fusion target counts, actual RC mutations, allocator requests/bytes and PAP counts match typed-off. For large dense, fusion removes 16,653 requests/PAP allocations, 532,896 bytes and 49,959 RC mutations regardless of typed setting. These are counts, not elapsed measurements.

## Timing instructions (parent quiet-window confirmation required)

All builds and count jobs have stopped. No elapsed samples have been collected. Use the existing native, Node and browser runners serially. Run this from the repository root after all other workloads stop. The first five lines configure the four same-compiler modes. The standard continuation measurement wrapper requires the three historical lean controls, so below invokes the same subcommands with only the four factorial modes and the same verification gates.

```bash
set -euo pipefail
S=/tmp/rizzo-scalar-typed.xIC4aq/archive
M=experiments/continuation-allocation/measurement
B=experiments/spreadsheet-dense-followup/baseline
modes=(fusion-lean-ready-0 fusion-lean-ready-1 typed-int-lean-ready-0 typed-int-lean-ready-1)
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
out="$S/typed-comparison-first"
mkdir "$out"
for mode in "${modes[@]}"; do
  (cd "$S/$mode/web" && sha256sum -c "$S/$mode.sha256") >/dev/null
done
python3 "$M/merge-verification.py" "$S" "$out/verification.json" "${modes[@]}"
python3 "$M/check-verification.py" "$S" "$out/verification.json" "${modes[@]}"
export SHEET_VERIFICATION="$out/verification.json"
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
python3 "$M/native.py" "$S" time "$out/native.json" "${modes[@]}" --samples 21
"$B/run.sh" "$S" node 21 0 "$out/node.json"
"$B/run.sh" "$S" browser 21 "$(basename "$out")"
for mode in "${modes[@]}"; do
  cp "$S/$mode.browser-$(basename "$out").json" "$out/$mode.browser.json"
done
```

Repeat with a fresh output directory and reverse mode order, if appropriate. Do not overlap those commands with builds or other timing runs.

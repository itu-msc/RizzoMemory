#!/usr/bin/env bash
set -eo pipefail
out=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$out/../../.." && pwd)
pins=${PINS:-$(cat /tmp/rizzo-research-candidate-build.latest)}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_EMCC=$(command -v emcc)
export HO_AUTO_HEADER="$out/../../ho-auto-policy/ho-auto.h"
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
export PLAYWRIGHT_PORT=43883
scratch=$(mktemp -d /tmp/rizzo-wasm-merged-web.XXXXXX)
echo "$scratch" > "$out/wasm-web-scratch.txt"
hash_current() {
  cd "$root"
  find web/.build web/src/generated web/dist web/test-results -type f -print0 | sort -z | xargs -0 -r sha256sum
}
hash_current > "$out/wasm-web-original.sha256"
trap 'hash_current > "$out/wasm-web-final.sha256"; cmp "$out/wasm-web-original.sha256" "$out/wasm-web-final.sha256"' EXIT
cat > "$scratch/emcc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
flags=()
if [[ $HO_MODE != default ]]; then
  flags=(-include "$HO_AUTO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0)
  if [[ $HO_MODE != auto ]]; then flags+=("-DRZ_HEAP_DESTINATION_HO=$HO_MODE"); fi
fi
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$HO_LOG"
printf '\n' >> "$HO_LOG"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
cat > "$scratch/rizzoc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$HO_LOG"
printf '\n' >> "$HO_LOG"
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
chmod +x "$scratch/"{emcc,rizzoc}
export EMCC="$scratch/emcc" RIZZOC="$scratch/rizzoc"
{
  node --version
  "$REAL_EMCC" --version
  sha256sum "$HO_AUTO_HEADER"
} > "$out/wasm-web-environment.txt"
for rev in 966f97f c299016 9faacb6; do
  mkdir "$scratch/$rev"
  git -C "$root" archive "$rev" | tar -x -C "$scratch/$rev"
  cmp "$scratch/$rev/web/package-lock.json" "$root/web/package-lock.json" || echo "LOCK DIFF $rev" >> "$out/wasm-web-environment.txt"
  cp -a "$root/web/node_modules" "$scratch/$rev/web/node_modules"
  sha256sum "$pins/$rev/_build/default/src/bin/main.exe" >> "$out/wasm-web-environment.txt"
  git -C "$root" rev-parse "$rev" >> "$out/wasm-web-environment.txt"
done
status=0
for row in 966f97f:default:default 966f97f:default:auto 966f97f:default:0 966f97f:hybrid:auto 966f97f:hybrid:0 966f97f:all:auto 966f97f:all:0 c299016:default:default 9faacb6:default:default; do
  IFS=: read -r rev config mode <<< "$row"
  export ARCHIVE="$scratch/$rev" PIN="$pins/$rev/_build/default/src/bin/main.exe" HO_MODE="$mode"
  unset RIZZO_SCHEDULER RZ_HEAP_SCHEDULER RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR
  if [[ $config != default ]]; then
    export RIZZO_REUSE_MODE=hybrid RIZZO_LIST_PERFORMANCE=both RIZZO_PERCEUS=off RIZZO_TYPED_BACKEND=off
    if [[ $config == all ]]; then export RIZZO_PERCEUS=both-stores RIZZO_TYPED_BACKEND=int; fi
  fi
  if [[ $mode != default ]]; then export RZ_HEAP_SCHEDULER=4; fi
  label="$rev-$config-$mode"
  export HO_LOG="$out/wasm-web-$label.args"
  : > "$HO_LOG"
  cd "$ARCHIVE"
  echo "START $label"
  if (cd web && npm test) > "$out/wasm-web-$label.log" 2>&1; then
    echo "PASS npm test $label"
  else
    echo "FAIL npm test $label"; status=1; continue
  fi
  sha256sum web/.build/*.c web/src/generated/*.wasm > "$out/wasm-web-$label.sha256"
  grep -l RZ_DESTINATION_HO_ADAPTERS web/.build/*.c > "$out/wasm-web-$label.adapters.txt" || true
  if [[ $mode != default ]]; then
    if node web/tests/spreadsheet-core.mjs '{"wasmDirectory":"web/src/generated","schedulerMode":4,"experimentFlags":11}' --json > "$out/wasm-web-$label-scheduler.json" 2>> "$out/wasm-web-$label.log"; then
      echo "PASS scheduler $label"
    else
      echo "FAIL scheduler $label"; status=1
    fi
    # Test scheduler exports and live edge count using matching archive modules.
    mkdir -p experiments/ho-auto-policy
    cp "$out/../../ho-auto-policy/wasm-web-scheduler.mjs" experiments/ho-auto-policy/
    if node experiments/ho-auto-policy/wasm-web-scheduler.mjs "$ARCHIVE/web/src/generated" > "$out/wasm-web-$label-cleanup.jsonl" 2>> "$out/wasm-web-$label.log"; then
      echo "PASS cleanup $label"
    else
      echo "FAIL cleanup $label"; status=1
    fi
  fi
done
cd "$root"
for config in default hybrid all; do
  a="$out/wasm-web-966f97f-$config-auto.sha256" b="$out/wasm-web-966f97f-$config-0.sha256"
  if cmp "$a" "$b"; then echo "IDENTICAL auto/0 $config"; else status=1; fi
done
exit "$status"

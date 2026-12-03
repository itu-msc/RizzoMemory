#!/usr/bin/env bash
# Register verified production and counted modules without rebuilding Wasm.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
base="$repo/experiments/spreadsheet-dense-followup/baseline"
measure="$repo/experiments/continuation-allocation/measurement"
scratch=$(realpath "${1:?Automatic scratch root}")
prior=$(realpath "${2:?Prior verified browser fusion-1 directory}")
dst="$scratch/browser"
python3 "$here/check-inputs.py" "$scratch"
mkdir "$dst"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
mapfile -t modes < "$scratch/modes.txt"
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
exec > >(tee "$dst/prepare.log") 2>&1
(cd "$repo" && sha256sum "${base#"$repo/"}"/{register.sh,replay.mjs,browser.mjs,run.sh} "${measure#"$repo/"}"/check-verification.py) > "$dst/runners.sha256"
{
  node --version
  "$PLAYWRIGHT_CHROMIUM_EXECUTABLE" --version
  sha256sum "$(command -v node)" "$PLAYWRIGHT_CHROMIUM_EXECUTABLE"
  (cd "$prior/lean-ready/web" && node_modules/.bin/vite --version)
} > "$dst/toolchain.txt"
(cd "$prior/lean-ready/web" && sha256sum -c "$prior/lean-ready.sha256") > "$dst/reference-check.log"
cp -a --reflink=auto "$(realpath "$prior/lean-ready/web/node_modules")" "$dst/node_modules"
cp -a "$prior/lean-ready" "$dst/lean-ready"
cp "$prior/lean-ready.sha256" "$dst/lean-ready.sha256"
rm "$dst/lean-ready/web/node_modules"
ln -s "$dst/node_modules" "$dst/lean-ready/web/node_modules"
cp "$scratch"/{modes.txt,node-verification.json,native-verification.json} "$dst/"
for mode in "${modes[@]}"; do
  echo "Register $mode"
  cp "$scratch/$mode.inputs.sha256" "$dst/$mode.inputs.sha256"
  (cd "$scratch/$mode" && sha256sum -c "$dst/$mode.inputs.sha256") > "$dst/$mode.input-check.log"
  for name in spreadsheet.rizz package.json spreadsheet.html package-lock.json vite.config.js; do
    cmp "$scratch/$mode/web/$name" "$dst/lean-ready/web/$name"
  done
  diff -rq --exclude=generated "$scratch/$mode/web/src" "$dst/lean-ready/web/src"
  read -r scheduler flags < <(python3 -c 'import json,sys; print(*json.load(open(sys.argv[1])))' "$scratch/$mode/mode.json")
  "$base/register.sh" "$dst" "$mode" "$scratch/$mode" "$scheduler" "$flags"
  web="$dst/$mode/web"
  cmp "$scratch/$mode/mode.json" "$dst/$mode/mode.json"
  cp "$scratch/$mode/web/spreadsheet.rizz" "$web/spreadsheet.rizz"
  (cd "$web/src/generated" && sha256sum -c "$dst/$mode.imported.sha256") > "$dst/$mode.import-check.log"
  (cd "$web" && sha256sum -c "$dst/$mode.sha256") > "$dst/$mode.bundle-check.log"
  cp "$base/replay.mjs" "$web/bench/dense-baseline-replay.mjs"
  cp "$base/browser.mjs" "$web/bench/dense-baseline-browser.mjs"
  (cd "$web" && find src -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum spreadsheet.rizz spreadsheet.html package.json package-lock.json vite.config.js bench/dense-baseline-{replay,browser}.mjs ../mode.json) > "$dst/$mode.frontend.sha256"
  node "$web/bench/dense-baseline-replay.mjs" verify-browser > "$dst/$mode.browser-verification.json" 2> "$dst/$mode.browser-verification.stderr"
  cat "$dst/$mode.browser-verification.json"
done
python3 "$here/check-inputs.py" "$scratch" > "$dst/input-oracle-check.log"
python3 "$measure/check-verification.py" "$dst" "$dst/node-verification.json" "${modes[@]}" | tee "$dst/oracle-check.log"
echo "All registered bundles passed. No elapsed samples collected."

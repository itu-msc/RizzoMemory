#!/usr/bin/env bash
# Register the already verified production and counted Wasm modules. No timing.
set -euo pipefail
repo=$(git -C "$(dirname "$0")" rev-parse --show-toplevel)
base="$repo/experiments/spreadsheet-dense-followup/baseline"
measure="$repo/experiments/continuation-allocation/measurement"
scratch=$(realpath "${1:?Clone scratch root}")
prior=$(realpath "${2:?Reference archive with lean-ready web frontend}")
browser="$scratch/browser"
mkdir "$browser"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
modes=(original-off original-int clone-off clone-int)
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
exec > >(tee "$browser/prepare.log") 2>&1
(cd "$repo" && sha256sum "${base#"$repo/"}"/{register.sh,replay.mjs,browser.mjs,run.sh} "${measure#"$repo/"}"/check-verification.py) > "$browser/runners.sha256"
{
  node --version
  "$PLAYWRIGHT_CHROMIUM_EXECUTABLE" --version
  sha256sum "$(command -v node)" "$PLAYWRIGHT_CHROMIUM_EXECUTABLE"
  (cd "$prior/lean-ready/web" && node_modules/.bin/vite --version)
} > "$browser/toolchain.txt"
(cd "$prior/lean-ready/web" && sha256sum -c "$prior/lean-ready.sha256") > "$browser/reference-check.log"
# Copy dependencies once so Vite cannot write into the shared web tree.
cp -a --reflink=auto "$(realpath "$prior/lean-ready/web/node_modules")" "$browser/node_modules"
for fusion in 1 0; do
  inputs="$scratch"
  if [[ $fusion == 0 ]]; then inputs="$scratch/no-fusion"; fi
  dst="$browser/fusion-$fusion"
  mkdir "$dst"
  cp -a "$prior/lean-ready" "$dst/lean-ready"
  cp "$prior/lean-ready.sha256" "$dst/lean-ready.sha256"
  rm "$dst/lean-ready/web/node_modules"
  ln -s "$browser/node_modules" "$dst/lean-ready/web/node_modules"
  for mode in "${modes[@]}"; do
    echo "Fusion $fusion, $mode"
    (cd "$inputs/$mode" && sha256sum -c "$inputs/$mode.inputs.sha256") > "$dst/$mode.input-check.log"
    diff -rq --exclude=generated "$inputs/$mode/web/src" "$dst/lean-ready/web/src"
    cmp "$inputs/$mode/web/spreadsheet.html" "$dst/lean-ready/web/spreadsheet.html"
    cmp "$inputs/$mode/web/package-lock.json" "$dst/lean-ready/web/package-lock.json"
    cmp "$inputs/$mode/web/vite.config.js" "$dst/lean-ready/web/vite.config.js"
    "$base/register.sh" "$dst" "$mode" "$inputs/$mode" 4 11
    web="$dst/$mode/web"
    (cd "$web" && sha256sum -c "$dst/$mode.sha256") > "$dst/$mode.bundle-check.log"
    cp "$base/replay.mjs" "$web/bench/dense-baseline-replay.mjs"
    cp "$base/browser.mjs" "$web/bench/dense-baseline-browser.mjs"
    (cd "$web" && find src -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum spreadsheet.html package.json package-lock.json vite.config.js bench/dense-baseline-{replay,browser}.mjs) > "$dst/$mode.frontend.sha256"
    node "$web/bench/dense-baseline-replay.mjs" verify-browser > "$dst/$mode.browser-verification.json" 2> "$dst/$mode.browser-verification.stderr"
    cat "$dst/$mode.browser-verification.json"
  done
  cp "$inputs/node-verification.json" "$dst/node-verification.json"
  python3 "$measure/check-verification.py" "$dst" "$dst/node-verification.json" "${modes[@]}" | tee "$dst/oracle-check.log"
done
echo "All registered bundles passed. No elapsed samples collected."

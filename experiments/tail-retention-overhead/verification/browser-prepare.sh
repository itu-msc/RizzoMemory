#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
base="$repo/experiments/spreadsheet-dense-followup/baseline"
measure="$repo/experiments/continuation-allocation/measurement"
s=$(realpath "${1:?Scratch path}")
prior=/tmp/rizzo-tail-automatic.MVgMNq
p="$prior/browser"
dst="$s/browser"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
mkdir "$dst"
(cd "$p/lean-ready/web" && sha256sum -c "$p/lean-ready.sha256") > "$dst/reference-check.log"
sed -n '3,4p' "$p/toolchain.txt" | sha256sum -c -
cp "$p/toolchain.txt" "$dst/"
cp -a "$p/lean-ready" "$dst/"
cp "$p/lean-ready.sha256" "$dst/"
# The prior dependency symlink resolves to the unchanged pinned installation.
(cd "$repo" && sha256sum "${base#"$repo/"}"/{register.sh,replay.mjs,browser.mjs,run.sh} "${measure#"$repo/"}"/check-verification.py) > "$dst/runners.sha256"
controls=(product-scan ready-f1-t0 ready-f1-t1 scan-f1-t0 scan-f1-t1)
variants=(ready-f1-a ready-f1-b scan-f1-a scan-f1-b)
printf '%s\n' "${controls[@]}" "${variants[@]}" > "$dst/modes.txt"
printf '%s\n' product-scan ready-f1-t0 ready-f1-t1 ready-f1-b scan-f1-t0 scan-f1-t1 scan-f1-b > "$dst/timing-modes.txt"
for m in "${controls[@]}"; do
  (cd "$p/$m/web" && sha256sum -c "$p/$m.sha256" && sha256sum -c "$p/$m.frontend.sha256") > "$dst/$m.prior-check.log"
  cp -a "$p/$m" "$dst/"
  for f in sha256 frontend.sha256 imported.sha256 imported-path.txt browser-verification.json browser-verification.stderr inputs.sha256; do
    cp "$p/$m.$f" "$dst/"
  done
done
for m in "${variants[@]}"; do
  echo "Register $m"
  cp "$s/$m.inputs.sha256" "$dst/"
  (cd "$s/$m" && sha256sum -c "$dst/$m.inputs.sha256") > "$dst/$m.input-check.log"
  for name in spreadsheet.rizz package.json spreadsheet.html package-lock.json vite.config.js; do
    cmp "$s/$m/web/$name" "$p/lean-ready/web/$name"
  done
  diff -rq --exclude=generated "$s/$m/web/src" "$p/lean-ready/web/src"
  read -r scheduler flags < <(python3 -c 'import json,sys; print(*json.load(open(sys.argv[1])))' "$s/$m/mode.json")
  "$base/register.sh" "$dst" "$m" "$s/$m" "$scheduler" "$flags"
  web="$dst/$m/web"
  cmp "$s/$m/mode.json" "$dst/$m/mode.json"
  cp "$s/$m/web/spreadsheet.rizz" "$web/spreadsheet.rizz"
  (cd "$web/src/generated" && sha256sum -c "$dst/$m.imported.sha256") > "$dst/$m.import-check.log"
  (cd "$web" && sha256sum -c "$dst/$m.sha256") > "$dst/$m.bundle-check.log"
  cp "$base/replay.mjs" "$web/bench/dense-baseline-replay.mjs"
  cp "$base/browser.mjs" "$web/bench/dense-baseline-browser.mjs"
  (cd "$web" && find src -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum spreadsheet.rizz spreadsheet.html package.json package-lock.json vite.config.js bench/dense-baseline-{replay,browser}.mjs ../mode.json) > "$dst/$m.frontend.sha256"
  node "$web/bench/dense-baseline-replay.mjs" verify-browser > "$dst/$m.browser-verification.json" 2> "$dst/$m.browser-verification.stderr"
  cat "$dst/$m.browser-verification.json"
done
python3 "$here/browser-check.py" "$s"

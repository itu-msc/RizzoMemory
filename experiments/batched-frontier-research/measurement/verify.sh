#!/usr/bin/env bash
set -eo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared scratch}")
base="$here/../../spreadsheet-dense-followup/baseline"
publication="$here/../../research-publication/benchmark"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
set -u
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
mapfile -t modes < "$here/modes.txt"
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
# Derive the complete existing Node workbook oracle, adding counted-only
# runtime snapshots after every batched edit; no changes to its assertions.
python3 "$here/derive-replay.py" "$base/replay.mjs" "$scratch/lean-ready/web/bench/frontier-replay.mjs"
python3 "$publication/native.py" "$scratch" verify "$scratch/native-verification.json" "${modes[@]}"
node "$scratch/lean-ready/web/bench/frontier-replay.mjs" verify-node > "$scratch/verification.json"
for mode in "${modes[@]}"; do
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
  web="$scratch/$mode/web"
  cp "$base/replay.mjs" "$web/bench/dense-baseline-replay.mjs"
  node "$web/bench/dense-baseline-replay.mjs" verify-browser > "$scratch/$mode.browser-verification.json"
done
python3 "$here/../../continuation-allocation/measurement/check-verification.py" "$scratch" "$scratch/verification.json" "${modes[@]}"
python3 "$here/validate-counts.py" "$scratch"

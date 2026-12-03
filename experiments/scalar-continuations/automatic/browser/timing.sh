#!/usr/bin/env bash
# Browser-only timing via the existing paired JS/Wasm runner. Do not build.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
  echo "Wait for the parent's quiet window." >&2; exit 2;
}
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Automatic scratch root}")
fusion=${2:?Fusion state 0 or 1}
[[ $fusion == 0 || $fusion == 1 ]]
out=$(realpath -m "${3:?Fresh output directory}")
order=${4:-forward}
case "$order" in
  forward) modes=(original-off original-int automatic-off automatic-int) ;;
  reverse) modes=(automatic-int automatic-off original-int original-off) ;;
  *) exit 2 ;;
esac
dst="$scratch/browser/fusion-$fusion"
base="$repo/experiments/spreadsheet-dense-followup/baseline"
measure="$repo/experiments/continuation-allocation/measurement"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_VERIFICATION="$dst/node-verification.json"
samples=${SHEET_SAMPLES:-21}
suffix=$(basename "$out")
(cd "$repo" && sha256sum -c "$scratch/browser/runners.sha256") >/dev/null
for mode in "${modes[@]}"; do
  (cd "$dst/$mode/web" && sha256sum -c "$dst/$mode.sha256" && sha256sum -c "$dst/$mode.frontend.sha256") >/dev/null
  test ! -e "$dst/$mode.browser-$suffix.json"
done
python3 "$measure/check-verification.py" "$dst" "$SHEET_VERIFICATION" "${modes[@]}"
mkdir "$out"
"$base/run.sh" "$dst" browser "$samples" "$suffix"
for mode in "${modes[@]}"; do
  cp "$dst/$mode.browser-$suffix.json" "$out/$mode.browser.json"
done

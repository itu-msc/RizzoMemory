#!/usr/bin/env bash
# Run only the verified production browser bundles, serially.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
  echo "Wait for the parent's quiet window." >&2; exit 2;
}
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Automatic scratch root}")
out=$(realpath -m "${2:?Fresh output directory}")
order=${3:?forward or reverse}
dst="$scratch/browser"
base="$repo/experiments/spreadsheet-dense-followup/baseline"
measure="$repo/experiments/continuation-allocation/measurement"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
mapfile -t modes < "$dst/modes.txt"
case "$order" in
  forward) ;;
  reverse) mapfile -t modes < <(tac "$dst/modes.txt") ;;
  *) exit 2 ;;
esac
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_VERIFICATION="$dst/node-verification.json"
samples=${SHEET_SAMPLES:-21}
[[ $samples =~ ^[0-9]+$ && $samples -ge 1 && $samples -le 101 ]]
suffix=$(basename "$out")
test ! -e "$out"
exec 9>"$dst/timing.lock"
flock -n 9 || { echo "Another browser timing run is active." >&2; exit 2; }
(cd "$repo" && sha256sum -c "$dst/runners.sha256") >/dev/null
sed -n '3,4p' "$dst/toolchain.txt" | sha256sum -c - >/dev/null
python3 "$here/check-inputs.py" "$scratch"
for mode in "${modes[@]}"; do
  (cd "$dst/$mode/web" && sha256sum -c "$dst/$mode.sha256" && sha256sum -c "$dst/$mode.frontend.sha256") >/dev/null
  test ! -e "$dst/$mode.browser-$suffix.json"
done
python3 "$measure/check-verification.py" "$dst" "$SHEET_VERIFICATION" "${modes[@]}"
mkdir "$out"
printf '%s\n' "${modes[@]}" > "$out/modes.txt"
"$base/run.sh" "$dst" browser "$samples" "$suffix"
for mode in "${modes[@]}"; do
  cp "$dst/$mode.browser-$suffix.json" "$out/$mode.browser.json"
done

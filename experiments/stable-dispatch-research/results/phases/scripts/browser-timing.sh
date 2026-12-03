#!/usr/bin/env bash
# Only execute after the coordinator confirms the quiet window.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || { echo "Wait for the coordinator's quiet window." >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
base="$repo/experiments/spreadsheet-dense-followup/baseline"
scratch=$(realpath "${1:?Scratch root}")
out=$(realpath -m "${2:?Fresh output directory}")
order=${3:?forward or reverse}
dst="$scratch/browser"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
mapfile -t modes < "$dst/timing-modes.txt"
case "$order" in
  forward) ;;
  reverse) mapfile -t modes < <(tac "$dst/timing-modes.txt");;
  *) exit 2;;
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
python3 "$here/browser-check.py" "$scratch"
for m in "${modes[@]}"; do test ! -e "$dst/$m.browser-$suffix.json"; done
mkdir "$out"
printf '%s\n' "${modes[@]}" > "$out/modes.txt"
"$base/run.sh" "$dst" browser "$samples" "$suffix"
for m in "${modes[@]}"; do cp "$dst/$m.browser-$suffix.json" "$out/$m.browser.json"; done

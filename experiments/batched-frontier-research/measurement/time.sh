#!/usr/bin/env bash
# Explicit parent authorization required. Serial production-only replay.
set -eo pipefail
[[ ${FRONTIER_QUIET_WINDOW:-} == confirmed ]] || { echo 'No confirmed quiet window' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared archive}")
out=$(realpath "${2:?Fresh results directory}")
test ! -e "$out"
order=${3:?forward or reverse}
mapfile -t modes < "$here/modes.txt"
case "$order" in
  forward) ;;
  reverse) mapfile -t modes < <(tac "$here/modes.txt");;
  *) exit 2;;
esac
base="$here/../../spreadsheet-dense-followup/baseline"
publication="$here/../../research-publication/benchmark"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
set -u
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_VERIFICATION="$scratch/verification.json"
suffix="frontier-$(printf '%s' "$out" | sha256sum | cut -c1-24)"
for mode in "${modes[@]}"; do
  test ! -e "$scratch/$mode.browser-$suffix.json"
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
done
cmp "$here/prepared.sha256" "$scratch/prepared.sha256"
(cd "$scratch" && sha256sum -c "$scratch/prepared.sha256") >/dev/null
python3 "$here/../../continuation-allocation/measurement/check-verification.py" "$scratch" "$SHEET_VERIFICATION" "${modes[@]}"
mkdir "$out"
printf '%s\n' "${modes[@]}" > "$out/modes.txt"
printf '%s\n' "$suffix" > "$out/browser-suffix.txt"
if [[ ${FRONTIER_PREFLIGHT_ONLY:-0} == 1 ]]; then
  echo 'Preflight passed; no benchmark executed.'
  exit 0
fi
python3 "$publication/native.py" "$scratch" time "$out/native.json" "${modes[@]}" --samples 21
"$base/run.sh" "$scratch" node 21 0 "$out/node.json"
"$base/run.sh" "$scratch" browser 21 "$suffix"
for mode in "${modes[@]}"; do
  cp "$scratch/$mode.browser-$suffix.json" "$out/$mode.browser.json"
done

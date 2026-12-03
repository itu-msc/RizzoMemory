#!/usr/bin/env bash
# The parent must explicitly confirm the quiet period. All timing is serial.
set -euo pipefail
[[ ${PUBLICATION_QUIET_WINDOW:-} == confirmed ]] || { echo 'No confirmed quiet window' >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared archive}")
out=$(realpath "${2:?Fresh results directory}")
test ! -e "$out"
modes=(lean-ready integrated-ready integrated-dense)
order=${3:-forward}
case "$order" in
  forward) ;;
  reverse) modes=(integrated-dense integrated-ready lean-ready);;
  *) echo "Expected forward or reverse" >&2; exit 2;;
esac
samples=${SHEET_SAMPLES:-21}
baseline="$here/../../spreadsheet-dense-followup/baseline"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_VERIFICATION="$scratch/verification.json"
# The browser runner writes reports inside scratch. Use the complete fresh
# output path rather than its basename so independent forward/reverse
# runs do not collide with retained reports.
suffix="publication-$(printf '%s' "$out" | sha256sum | cut -c1-24)"
for mode in "${modes[@]}"; do
  test ! -e "$scratch/$mode.browser-$suffix.json"
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
done
python3 "$here/../../continuation-allocation/measurement/check-verification.py" "$scratch" "$SHEET_VERIFICATION" "${modes[@]}"
mkdir "$out"
printf '%s\n' "${modes[@]}" > "$out/modes.txt"
printf '%s\n' "$suffix" > "$out/browser-suffix.txt"
if [[ ${PUBLICATION_PREFLIGHT_ONLY:-0} == 1 ]]; then
  echo "Preflight passed; no benchmark executed."
  exit 0
fi
python3 "$here/native.py" "$scratch" time "$out/native.json" "${modes[@]}" --samples "$samples"
"$baseline/run.sh" "$scratch" node "$samples" 0 "$out/node.json"
"$baseline/run.sh" "$scratch" browser "$samples" "$suffix"
for mode in "${modes[@]}"; do
  cp "$scratch/$mode.browser-$suffix.json" "$out/$mode.browser.json"
done

# Representative general application control. Same existing Rizzo model,
# different DOM/React renderers; no competing JavaScript model claim.
for mode in "${modes[@]}"; do
  web="$scratch/$mode/web"
  cmp "$web/bench/evaluation-todo.mjs" "$here/../../web-research-evaluation/todo/replay.mjs"
  test -s "$scratch/$mode.todo-verification.json"
  (cd "$web" && node bench/evaluation-todo.mjs --mode timing --counts 500 \
      --renderers dom,react --passes natural --warmup 4 --repetitions 12 \
      --output "$out/$mode.todo.json")
done

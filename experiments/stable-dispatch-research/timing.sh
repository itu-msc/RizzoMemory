#!/usr/bin/env bash
# Execute only in the agreed quiet window. Never replace retained reports.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || { echo "Quiet window not confirmed" >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?verified scratch}")
out=$(realpath -m "${2:?fresh output directory}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
python3 "$here/feasibility/check.py" "$s" >/dev/null
mkdir "$out"
mapfile -t modes < "$s/modes.txt"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_VERIFICATION="$s/node-verification.json"
samples=${SHEET_SAMPLES:-21}
for order in forward reverse; do
  mkdir "$out/$order"
  if [[ $order == reverse ]]; then mapfile -t modes < <(printf '%s\n' "${modes[@]}" | tac); fi
  date -Is
  python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$s" time "$out/$order/native.json" "${modes[@]}" --samples "$samples"
  export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
  node "$s/ready-f1-b/web/bench/dense-baseline-replay.mjs" time-node "$samples" 0 > "$out/$order/node.json"
done
date -Is

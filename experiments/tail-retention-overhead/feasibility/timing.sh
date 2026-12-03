#!/usr/bin/env bash
# Run only in a coordinated quiet window. This script was not executed.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || { echo "Wait for the quiet window." >&2; exit 2; }
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Verified scratch}")
out=$(realpath -m "${2:?Fresh output directory}")
samples=${SHEET_SAMPLES:-21}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
python3 "$here/check.py" "$s" >/dev/null
mkdir "$out"
shift 2
if (( $# )); then modes=("$@"); else mapfile -t modes < "$s/modes.txt"; fi
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
export SHEET_VERIFICATION="$s/node-verification.json"
for order in forward reverse; do
  mkdir "$out/$order"
  if [[ $order == reverse ]]; then mapfile -t modes < <(printf '%s\n' "${modes[@]}" | tac); fi
  python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$s" time "$out/$order/native.json" "${modes[@]}" --samples "$samples"
  export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
  node "$s/ready-f1-a/web/bench/dense-baseline-replay.mjs" time-node "$samples" 0 > "$out/$order/node.json"
done

#!/usr/bin/env bash
# Serial, two orders, all eight verified production modes.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
  echo "Wait for the coordinated quiet window." >&2; exit 2;
}
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Verified automatic scratch}")
out=$(realpath -m "${2:?Fresh output directory}")
mkdir "$out"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
samples=${SHEET_SAMPLES:-21}
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
for order in forward reverse; do
  if [[ $order == forward ]]; then
    mapfile -t modes < "$scratch/browser/modes.txt"
  else
    mapfile -t modes < <(tac "$scratch/browser/modes.txt")
  fi
  dest="$out/$order"
  mkdir "$dest"
  for mode in "${modes[@]}"; do
    (cd "$scratch/$mode" && sha256sum -c "$scratch/$mode.inputs.sha256") >/dev/null
  done
  date --iso-8601=seconds
  uptime
  python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$scratch" time "$dest/native.json" "${modes[@]}" --samples "$samples"
  export SHEET_VERIFICATION="$scratch/node-verification.json"
  export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
  (set -o noclobber; node "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs" time-node "$samples" 0 > "$dest/node.json")
  "$here/browser/timing.sh" "$scratch" "$dest/browser-$order-$(basename "$out")" "$order"
done
date --iso-8601=seconds
uptime

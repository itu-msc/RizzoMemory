#!/usr/bin/env bash
# Use all eight independently verified source/typed/fusion modes, serially.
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
    modes=(original-off original-int automatic-off automatic-int)
    fusions=(1 0)
  else
    modes=(automatic-int automatic-off original-int original-off)
    fusions=(0 1)
  fi
  for fusion in "${fusions[@]}"; do
    src=$scratch
    [[ $fusion == 1 ]] || src=$scratch/no-fusion
    dest="$out/fusion-$fusion-$order"
    mkdir "$dest"
    for mode in "${modes[@]}"; do
      (cd "$src/$mode" && sha256sum -c "$src/$mode.inputs.sha256") >/dev/null
    done
    date --iso-8601=seconds
    uptime
    python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$src" time "$dest/native.json" "${modes[@]}" --samples "$samples"
    export SHEET_VERIFICATION="$src/node-verification.json"
    export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
    (set -o noclobber; node "$src/lean-ready/web/bench/dense-baseline-replay.mjs" time-node "$samples" 0 > "$dest/node.json")
    "$here/browser/timing.sh" "$scratch" "$fusion" "$dest/browser-$fusion-$order-$(basename "$out")" "$order"
  done
done
date --iso-8601=seconds
uptime

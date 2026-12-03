#!/usr/bin/env bash
# No builds. Only run after the parent confirms the quiet window.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
  echo "Wait for the parent's quiet window." >&2; exit 2;
}
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Verified scratch}")
out=$(realpath "${2:?Fresh output directory}")
mkdir "$out"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
modes=(original-off automatic-off replacement-off scan-original-off scan-automatic-off scan-replacement-off)
samples=${SHEET_SAMPLES:-21}
for mode in "${modes[@]}"; do
  (cd "$scratch/$mode" && sha256sum -c "$scratch/$mode.inputs.sha256") >/dev/null
done
python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$scratch" time "$out/native.json" "${modes[@]}" --samples "$samples"
export SHEET_VERIFICATION="$scratch/node-verification.json"
export SHEET_MODES=js,$(IFS=,; echo "${modes[*]}")
node "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs" time-node "$samples" 0 > "$out/node.json"

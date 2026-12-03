#!/usr/bin/env bash
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]]
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Verified scratch}")
out=$(realpath -m "${2:?Fresh output directory}")
mkdir "$out"
date --iso-8601=seconds
uptime
"$here/timing.sh" "$scratch" "$out/forward"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
modes=(scan-replacement-off scan-automatic-off scan-original-off replacement-off automatic-off original-off)
mkdir "$out/reverse"
python3 "$repo/experiments/continuation-allocation/measurement/native.py" "$scratch" time "$out/reverse/native.json" "${modes[@]}" --samples 21
export SHEET_VERIFICATION="$scratch/node-verification.json"
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
node "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs" time-node 21 0 > "$out/reverse/node.json"
date --iso-8601=seconds
uptime

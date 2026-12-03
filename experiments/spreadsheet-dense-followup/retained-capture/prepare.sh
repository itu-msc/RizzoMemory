#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
base=$(cat "$here/../baseline/scratch-path.txt")
scratch=$(realpath "${1:?Usage: prepare.sh EMPTY-SCRATCH [BASELINE-SCRATCH]}")
base=${2:-$base}
# Use an independent archive; the baseline runner needs a lean-ready anchor.
test -d "$scratch" && test -z "$(ls -A "$scratch")"
mkdir -p "$scratch/overlay/src/runtime"
git -C "$repo" show 966f97f:src/runtime/core.h > "$scratch/overlay/src/runtime/core.h"
(cd "$scratch/overlay" && patch -p1 < "$here/retained-capture.patch")
mv "$scratch/overlay/src/runtime/core.h" "$scratch/overlay/core.h"
rmdir "$scratch/overlay/src/runtime" "$scratch/overlay/src"
cp -a "$base/lean-ready" "$scratch/"
export SHEET_RUNTIME_OVERLAY="$scratch/overlay"
SHEET_BASE_MODE=lean-scan "$here/../baseline/prepare.sh" "$scratch" lean-scan-retained-capture
SHEET_BASE_MODE=lean-ready-rebuild "$here/../baseline/prepare.sh" "$scratch" lean-ready-retained-capture
SHEET_BASE_MODE=lean-ready-no-dest "$here/../baseline/prepare.sh" "$scratch" lean-ready-no-dest-retained-capture
export SHEET_MODES=js,lean-scan-retained-capture,lean-ready-retained-capture,lean-ready-no-dest-retained-capture
"$here/../baseline/run.sh" "$scratch" verify

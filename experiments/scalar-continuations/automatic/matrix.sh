#!/usr/bin/env bash
# Build a fresh eight-cell automatic matrix. Never collect timing samples.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?New scratch directory}")
compiler=$(realpath "${2:-$repo/_build/default/src/bin/main.exe}")
bash "$here/prepare.sh" "$scratch" "$compiler"
bash "$here/prepare.sh" "$scratch/no-fusion" "$compiler"
for mode in original-off original-int automatic-off automatic-int; do
  cmp "$scratch/$mode/web/.build/spreadsheet.c" "$scratch/no-fusion/$mode/web/.build/spreadsheet.c"
done
for root in "$scratch" "$scratch/no-fusion"; do
  fusion=1
  [[ "$root" != "$scratch/no-fusion" ]] || fusion=0
  bash "$here/run.sh" "$root" "$fusion" > "$root/run.log" 2>&1
  bash "$here/global-check.sh" "$root"
done
python3 "$here/summarize.py" "$scratch" > "$scratch/differential.json"
python3 "$here/check.py" "$scratch" > "$scratch/prediction-check.json"

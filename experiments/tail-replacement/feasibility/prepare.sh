#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?New scratch path}")
src=/tmp/rizzo-scalar-automatic.gWXlg0
[[ "$(sha256sum "$src/_build/default/src/bin/main.exe" | cut -d' ' -f1)" == 1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb ]]
mkdir "$scratch"
cp -a "$src/fixtures" "$scratch/"
for mode in original-off automatic-off replacement-off scan-original-off scan-automatic-off scan-replacement-off; do
  base=${mode#scan-}
  [[ "$base" != replacement-off ]] || base=automatic-off
  cp -a "$src/$base" "$scratch/$mode"
done
for mode in replacement-off scan-replacement-off; do
  python3 "$here/patch.py" "$scratch/$mode"
done
ln -s original-off "$scratch/lean-ready"
git diff --no-index "$src/automatic-off/src/runtime/heap.h" "$scratch/replacement-off/src/runtime/heap.h" > "$scratch/runtime.patch" || test "$?" -eq 1
git diff --no-index "$src/automatic-off/web/.build/spreadsheet.c" "$scratch/replacement-off/web/.build/spreadsheet.c" > "$scratch/generated.patch" || test "$?" -eq 1

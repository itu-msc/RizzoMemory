#!/usr/bin/env bash
# Materialize the exact original workbook and one source edit in independent scratch.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?New scratch directory}")
compiler=$(realpath "${2:-/tmp/rizzo-continuation-fusion-input.0q8iC6/_build/default/src/bin/main.exe}")
test "$(sha256sum "$compiler" | cut -d' ' -f1)" = 5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b
mkdir "$scratch"
mkdir -p "$scratch/base" "$scratch/_build/default/src/bin" "$scratch/src" "$scratch/fixtures"
git -C "$repo" archive d6bd48ac531411d758e69d03b24de9c312fb5461 src/runtime src/stdlib web | tar -x -C "$scratch/base"
cp "$compiler" "$scratch/_build/default/src/bin/main.exe"
cp -a "$scratch/base/src/runtime" "$scratch/base/src/stdlib" "$scratch/src/"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for src in original clone; do
  for typed in off int; do
    mode=$src-$typed
    cp -a "$scratch/base" "$scratch/$mode"
    if [[ $src == clone ]]; then
      patch "$scratch/$mode/web/spreadsheet.rizz" < "$here/sheet.patch"
    fi
    mkdir -p "$scratch/$mode/web/.build"
    RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=$typed \
      "$scratch/_build/default/src/bin/main.exe" --overwrite-stdpath "$scratch/$mode/src/stdlib" \
      --print-ast:rc -o "$scratch/$mode/web/.build/spreadsheet" "$scratch/$mode/web/spreadsheet.rizz" > "$scratch/$mode/final-rc.txt"
  done
done
node "$repo/experiments/continuation-allocation/measurement/oracle.mjs" "$scratch/base/web" "$scratch/fixtures"

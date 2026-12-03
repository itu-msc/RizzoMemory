#!/usr/bin/env bash
# Materialize the exact original workbook and scalar control in independent scratch.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?New scratch directory}")
compiler=$(realpath "${2:-$repo/_build/default/src/bin/main.exe}")
test "$(sha256sum "$compiler" | cut -d' ' -f1)" = 1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb
mkdir "$scratch"
mkdir -p "$scratch/base" "$scratch/_build/default/src/bin" "$scratch/src" "$scratch/fixtures"
git -C "$repo" archive d6bd48ac531411d758e69d03b24de9c312fb5461 src/runtime src/stdlib web | tar -x -C "$scratch/base"
cp "$compiler" "$scratch/_build/default/src/bin/main.exe"
cp -a "$scratch/base/src/runtime" "$scratch/base/src/stdlib" "$scratch/src/"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for src in original automatic; do
  for typed in off int; do
    mode=$src-$typed
    cp -a "$scratch/base" "$scratch/$mode"
    scalar=off
    [[ $src != automatic ]] || scalar=int
    mkdir -p "$scratch/$mode/web/.build"
    RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=$typed RIZZO_SCALAR_CONTINUATIONS=$scalar \
      "$scratch/_build/default/src/bin/main.exe" --overwrite-stdpath "$scratch/$mode/src/stdlib" \
      --scalar-continuations "$scalar" --print-ast:rc -o "$scratch/$mode/web/.build/spreadsheet" "$scratch/$mode/web/spreadsheet.rizz" > "$scratch/$mode/final-rc.txt"
  done
done
node "$repo/experiments/continuation-allocation/measurement/oracle.mjs" "$scratch/base/web" "$scratch/fixtures"

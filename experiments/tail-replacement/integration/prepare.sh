#!/usr/bin/env bash
set -euxo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
out=$(realpath "${1:?fresh scratch directory}")
old=${2:-/tmp/rizzo-scalar-automatic.gWXlg0/_build/default/src/bin/main.exe}
new=${3:-$repo/_build/default/src/bin/main.exe}
runner=${4:-$repo/_build/default/src/test/test_runner.exe}
mkdir "$out"
check() {
    echo "$1  $2" | sha256sum -c -
}
check 1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb "$old"
check 26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769 "$new"
check 898088de4492c4c3a72e1a0fe2fe0c869028f5761118fa8ea9125fa30fc355d1 "$runner"
check 5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc "$repo/src/runtime/heap.h"
for side in old new; do
    mkdir "$out/$side"
    git -C "$repo" archive 0bb98410bead0d1cee9c32349e287b16160a2654 | tar -x -C "$out/$side"
    mkdir -p "$out/$side/_build/default/src/bin"
    cp "$repo/experiments/tail-replacement/regression/model.rizz" "$out/$side/tail-model.rizz"
done
cp "$repo/src/runtime/heap.h" "$out/new/src/runtime/heap.h"
cp "$old" "$out/old/_build/default/src/bin/main.exe"
cp "$new" "$out/new/_build/default/src/bin/main.exe"
mkdir -p "$out/new/_build/default/src/test"
cp "$runner" "$out/new/_build/default/src/test/test_runner.exe"
cp -a --reflink=auto "$repo/web/node_modules" "$out/new/web/node_modules"

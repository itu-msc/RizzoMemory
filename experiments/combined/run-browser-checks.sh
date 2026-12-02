#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then echo "Usage: $0 OUTPUT_DIR" >&2; exit 2; fi
output=$(realpath -m "$1")
mkdir -p "$output"
cd -- "$(dirname -- "$0")/../.."
for name in scan ready-blocks ready-dest deferred-single deferred-single-dest heads-deferred-single-dest; do
    mode=4 dest=0 defer=0 stable=0 heads=0
    if [[ $name == scan ]]; then mode=0; fi
    if [[ $name == *-dest ]]; then dest=1; fi
    if [[ $name == *deferred* ]]; then defer=1; fi
    if [[ $name == *single* ]]; then stable=2; fi
    if [[ $name == *heads* ]]; then heads=1; fi
    flags="-DRZ_HEAP_SCHEDULER=$mode -DRZ_HEAP_DESTINATION=$dest -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=$heads"
    RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="$flags" npm --prefix web test > "$output/$name.log" 2>&1
    { git rev-parse HEAD; echo "$flags"; sha256sum web/src/generated/*.wasm; } > "$output/$name.build.txt"
    echo "Browser $name passed"
done

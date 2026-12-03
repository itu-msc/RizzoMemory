#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(cat "$here/scratch-path.txt")
emcc="${EMCC:-$(command -v emcc || true)}"
if [[ -z "$emcc" && -x /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc ]]; then
    emcc=/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc
fi
set -x
for mode in ready shortcut interval; do
    flags=(-DRZ_HEAP_SCHEDULER=4)
    runtime="$scratch/baseline/src/runtime"
    if [[ $mode != ready ]]; then
        runtime="$scratch/prototype/src/runtime"
        flags+=(-DRZ_HEAP_FRONT_ORDER=1)
    fi
    if [[ $mode == interval ]]; then flags+=(-DRZ_HEAP_INTERVAL_ACTIVATION=1); fi
    cc -O1 -I"$runtime" "${flags[@]}" "$here/layout-probe.c" -o "$scratch/layout-$mode" -lm
    "$scratch/layout-$mode" > "$scratch/layout-$mode.txt"
    cmp "$scratch/layout-ready.txt" "$scratch/layout-$mode.txt"
    if [[ -n "$emcc" ]]; then
        "$emcc" -O1 -sENVIRONMENT=node -sNODERAWFS=1 -I"$runtime" "${flags[@]}" "$here/layout-probe.c" -o "$scratch/layout-$mode.js" -lm
        node "$scratch/layout-$mode.js" > "$scratch/layout-$mode.wasm.txt"
        cmp "$scratch/layout-ready.wasm.txt" "$scratch/layout-$mode.wasm.txt"
    fi
done
cat "$scratch/layout-ready.txt"
if [[ -n "$emcc" ]]; then cat "$scratch/layout-ready.wasm.txt"; fi

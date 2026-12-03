#!/usr/bin/env bash
# Build uncounted pairs only. Do not execute the timing binaries during preparation.
set -euo pipefail
cd "$(dirname "$0")/../.."
root=$PWD
out="$root/experiments/ho-auto-policy"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
unset RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS
compiler="$root/_build/default/src/bin/main.exe"
header="$out/ho-auto.h"
host="$root/experiments/destination-higher-order/host.c"
model="$root/experiments/destination-higher-order/model.rizz"
printf '%s  %s\n' b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798 "$compiler" | sha256sum -c
d=$(mktemp -d /tmp/ho-auto-wasm-timing.XXXXXXXX)
echo "$d" > "$out/wasm-timing-directory.txt"
{
    git rev-parse HEAD
    sha256sum "$compiler" "$header" "$host" "$model" src/runtime/*.h
    emcc --version
    node --version
} > "$out/wasm-timing-environment.txt"
for cfg in default combined; do
    mkdir -p "$d/$cfg"
    if [[ $cfg == default ]]; then
        flags=(--reuse-mode eager --perceus off --typed-backend off --list-performance off)
    else
        flags=(--reuse-mode hybrid --perceus both-stores --typed-backend int --list-performance both)
    fi
    "$compiler" --overwrite-stdpath "$root/src/stdlib" "${flags[@]}" -o "$d/$cfg/model" "$model"
    for mode in auto 0 1; do
        flags=(-O3 -std=c11 -include "$header" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=0 -DRZ_HEAP_STABLE_TAIL=0 -DRZ_HEAP_CHANNEL_HEADS=0)
        if [[ $mode != auto ]]; then flags+=("-DRZ_HEAP_DESTINATION_HO=$mode"); fi
        emcc "${flags[@]}" -I"$root/src/runtime" -I"$d/$cfg" "$host" -sENVIRONMENT=node -sEXIT_RUNTIME=1 -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -o "$d/$cfg/$mode.js"
    done
    cmp "$d/$cfg/auto.wasm" "$d/$cfg/1.wasm"
done
sha256sum "$d"/*/{model.c,*.js,*.wasm} > "$out/wasm-timing-prepared.sha256"
echo "Prepared but did not execute: $d"

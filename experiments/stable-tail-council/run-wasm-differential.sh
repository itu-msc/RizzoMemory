#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-wasm-traces.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$PWD/src" "$scratch/src"
opam exec -- dune exec --disable-promotion --build-dir "$scratch/build" rizzoc -- \
    src/test/scheduler_model.rizz -o "$scratch/scheduler_model"
for name in 0 3 3-stable 3-single 4 4-heads 4-stable 4-single 4-defer 4-defer-stable 4-defer-single 4-heads-stable 4-heads-defer-single; do
    flags=(-DRZ_HEAP_SCHEDULER="${name%%-*}" -DRZ_HEAP_STATS)
    if [[ $name == *-heads* ]]; then flags+=(-DRZ_HEAP_CHANNEL_HEADS=1); fi
    if [[ $name == *-stable ]]; then flags+=(-DRZ_HEAP_STABLE_TAIL=1); fi
    if [[ $name == *-single ]]; then flags+=(-DRZ_HEAP_STABLE_TAIL=2); fi
    if [[ $name == *-defer* ]]; then flags+=(-DRZ_HEAP_DEFER_BLOCKS=1); fi
    "${EMCC:-emcc}" -O2 "${flags[@]}" -Isrc/runtime -I"$scratch" \
        src/test/scheduler_native.c -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$scratch/trace-$name.cjs"
    for seed in deterministic 1 2654435769 3735928559; do
        args=()
        if [[ $seed != deterministic ]]; then args=("$seed" 20000); fi
        node "$scratch/trace-$name.cjs" "${args[@]}" > "$scratch/$name-$seed.log"
        cmp "$scratch/0-$seed.log" "$scratch/$name-$seed.log"
    done
    echo "Wasm $name: deterministic + three 20,000-event traces matched scan"
done

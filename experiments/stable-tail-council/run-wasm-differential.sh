#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-wasm-traces.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$PWD/src" "$scratch/src"
opam exec -- dune exec --disable-promotion --build-dir "$scratch/build" rizzoc -- \
    src/test/scheduler_model.rizz -o "$scratch/scheduler_model"
opam exec -- dune exec --disable-promotion --build-dir "$scratch/build" rizzoc -- \
    experiments/destination-passing/destination-test.rizz -o "$scratch/destination-test-generated"
# Emscripten's Node stdout flush appends a newline to the final console line.
printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H\n' > "$scratch/expected-effect"
for name in 0 3 3-stable 3-single 4 4-heads 4-stable 4-single 4-defer 4-defer-stable 4-defer-single 4-heads-stable 4-heads-defer-single 0-dest 3-dest 3-single-dest 4-dest 4-single-dest 4-defer-dest 4-defer-stable-dest 4-defer-single-dest 4-heads-defer-single-dest; do
    flags=(-DRZ_HEAP_SCHEDULER="${name%%-*}" -DRZ_HEAP_STATS)
    if [[ $name == *-heads* ]]; then flags+=(-DRZ_HEAP_CHANNEL_HEADS=1); fi
    if [[ $name == *-stable ]]; then flags+=(-DRZ_HEAP_STABLE_TAIL=1); fi
    if [[ $name == *-single ]]; then flags+=(-DRZ_HEAP_STABLE_TAIL=2); fi
    if [[ $name == *-defer* ]]; then flags+=(-DRZ_HEAP_DEFER_BLOCKS=1); fi
    if [[ $name == *-dest ]]; then flags+=(-DRZ_HEAP_DESTINATION=1); fi
    "${EMCC:-emcc}" -O2 "${flags[@]}" -Isrc/runtime -I"$scratch" \
        src/test/scheduler_native.c -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$scratch/trace-$name.cjs"
    for seed in deterministic 1 2654435769 3735928559; do
        args=()
        if [[ $seed != deterministic ]]; then args=("$seed" 20000); fi
        node "$scratch/trace-$name.cjs" "${args[@]}" > "$scratch/$name-$seed.log"
        cmp "$scratch/0-$seed.log" "$scratch/$name-$seed.log"
    done
    "${EMCC:-emcc}" -O2 "${flags[@]}" -Isrc/runtime -I"$scratch" \
        experiments/destination-passing/destination-test.c -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$scratch/destination-$name.cjs"
    node "$scratch/destination-$name.cjs" > "$scratch/$name-effect.log"
    cmp "$scratch/expected-effect" "$scratch/$name-effect.log"
    echo "Wasm $name: deterministic + three 20,000-event traces matched scan"
done

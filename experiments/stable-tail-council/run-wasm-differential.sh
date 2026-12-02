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
source src/test/scheduler-mode-flags.sh
reuse_flag=()
if [[ ${RIZZO_REUSE_MODE:-eager} == disabled ]]; then reuse_flag=(-DTEST_REUSE_DISABLED=1); fi
modes=(0 3 3-stable 3-single 4 4-heads 4-stable 4-single 4-defer 4-defer-stable 4-defer-single 4-heads-stable 4-heads-defer-single 0-dest 3-dest 3-single-dest 4-dest 4-single-dest 4-defer-dest 4-defer-stable-dest 4-defer-single-dest 4-heads-defer-single-dest)
if [[ ${RZ_TEST_ADAPTIVE:-0} == 1 ]]; then
    for budget in scan 1 5 10 20 40 45 50 80 99 100; do
        modes+=("4-budget$budget" "4-budget$budget-defer-single-dest" "4-budget$budget-heads-defer-single-dest")
    done
fi
for name in "${modes[@]}"; do
    mode_defines "$name"
    flags=(-DRZ_HEAP_STATS "${defines[@]}")
    "${EMCC:-emcc}" -O2 "${flags[@]}" "${reuse_flag[@]}" -Isrc/runtime -I"$scratch" \
        src/test/scheduler_native.c -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$scratch/trace-$name.cjs"
    actual=$(node "$scratch/trace-$name.cjs" --configuration)
    [[ $actual == "$expected_config" ]]
    for seed in deterministic 1 2654435769 3735928559; do
        args=()
        if [[ $seed != deterministic ]]; then args=("$seed" 20000); fi
        node "$scratch/trace-$name.cjs" "${args[@]}" > "$scratch/$name-$seed.log"
        cmp "$scratch/0-$seed.log" "$scratch/$name-$seed.log"
    done
    "${EMCC:-emcc}" -O2 "${flags[@]}" "${reuse_flag[@]}" -Isrc/runtime -I"$scratch" \
        experiments/destination-passing/destination-test.c -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$scratch/destination-$name.cjs"
    [[ $(node "$scratch/destination-$name.cjs" --configuration) == "$expected_config" ]]
    node "$scratch/destination-$name.cjs" > "$scratch/$name-effect.log"
    cmp "$scratch/expected-effect" "$scratch/$name-effect.log"
    echo "Wasm $name configuration $actual: deterministic + three 20,000-event traces matched scan"
done

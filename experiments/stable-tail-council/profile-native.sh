#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then
    echo "Usage: $0 OUTPUT_DIR" >&2
    exit 2
fi
output=$(realpath -m "$1")
mkdir -p "$output"
cd -- "$(dirname -- "$0")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-stable-profile.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$PWD/src" "$scratch/src"
opam exec -- dune exec --disable-promotion --build-dir "$scratch/build" rizzoc -- \
    experiments/stable-tail/model.rizz -o "$scratch/stable_model"
for name in 4 4-stable 4-single 4-defer 4-defer-single; do
    flags=(-DRZ_HEAP_SCHEDULER=4)
    case "$name" in
        *-stable) flags+=(-DRZ_HEAP_STABLE_TAIL=1) ;;
        *-single) flags+=(-DRZ_HEAP_STABLE_TAIL=2) ;;
    esac
    if [[ $name == *-defer* ]]; then flags+=(-DRZ_HEAP_DEFER_BLOCKS=1); fi
    "${CC:-cc}" -O3 -std=c11 -g -pg "${flags[@]}" -DRZ_BENCH_COMPILED_MODEL \
        -Isrc/runtime -I"$scratch" experiments/ready-blocks/bench.c -lm -o "$scratch/bench"
    (cd "$scratch"; ./bench stable 0 8192 0 8 4096 >/dev/null; gprof -b ./bench gmon.out) \
        > "$output/gprof-$name.txt"
    "${CC:-cc}" -O3 -std=c11 "${flags[@]}" -Isrc/runtime -I"$scratch" \
        experiments/stable-tail-council/allocation-probe.c -lm -o "$scratch/alloc"
    "$scratch/alloc" > "$output/alloc-$name.txt"
done

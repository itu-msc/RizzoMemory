#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 1 ]]; then
    echo "Usage: $0 OUTPUT.json [--verify-only]" >&2
    exit 2
fi
output=$(realpath -m "$1")
shift
cd -- "$(dirname -- "$0")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-stable-wasm.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$PWD/src" "$scratch/src"
export DUNE_BUILD_DIR="$scratch/build"
unset RIZZOC
args=()
for name in scan delta ready-blocks stable-tail singleton deferred-blocks deferred-stable deferred-single channel-heads heads-stable; do
    mode=4
    flags=
    case "$name" in
        scan) mode=0 ;;
        delta) mode=3 ;;
        stable-tail) flags="-DRZ_HEAP_STABLE_TAIL=1" ;;
        singleton) flags="-DRZ_HEAP_STABLE_TAIL=2" ;;
        deferred-blocks) flags="-DRZ_HEAP_DEFER_BLOCKS=1" ;;
        deferred-stable) flags="-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=1" ;;
        deferred-single) flags="-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2" ;;
        channel-heads) flags="-DRZ_HEAP_CHANNEL_HEADS=1" ;;
        heads-stable) flags="-DRZ_HEAP_CHANNEL_HEADS=1 -DRZ_HEAP_STABLE_TAIL=1" ;;
    esac
    EMCC_CFLAGS="$flags" RZ_HEAP_SCHEDULER="$mode" \
        SHEET_BUILD_DIR="$scratch/c-$name" SHEET_GENERATED_DIR="$scratch/$name" \
        SHEET_CLOCK_DELTA_WORKLOAD=1 SHEET_CLOCK_DELTA_STATS=1 SHEET_READY_BLOCK_STATS=1 \
        bash web/build-spreadsheet.sh
    args+=("--$name-dir" "$scratch/$name")
done
node web/bench/spreadsheet-node.mjs "${args[@]}" --output "$output" "$@"

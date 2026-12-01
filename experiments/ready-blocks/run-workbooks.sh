#!/usr/bin/env bash
set -euo pipefail

if [[ $# -lt 1 || $# -gt 2 || -z $1 || ( $# -eq 2 && $2 != --verify-only ) ]]; then
    echo "Usage: $0 OUTPUT.json [--verify-only]" >&2
    exit 2
fi

output=$1
shift
if [[ $output != /* ]]; then
    output=$PWD/$output
fi

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-ready-workbooks.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT

# The checkout compiler locates the runtime and stdlib relative to its build directory.
ln -s -- "$PWD/src" "$scratch/src"
export DUNE_BUILD_DIR="$scratch/build"
unset RIZZOC

for mode in 0 1 2 3 4; do
    RZ_HEAP_SCHEDULER="$mode" \
        SHEET_BUILD_DIR="$scratch/c-$mode" SHEET_GENERATED_DIR="$scratch/$mode" \
        SHEET_CLOCK_DELTA_WORKLOAD=1 SHEET_CLOCK_DELTA_STATS=1 SHEET_READY_BLOCK_STATS=1 \
        bash web/build-spreadsheet.sh
done

node web/bench/spreadsheet-node.mjs \
    --scan-dir "$scratch/0" --candidate-dir "$scratch/1" --auto-dir "$scratch/2" \
    --delta-dir "$scratch/3" --ready-blocks-dir "$scratch/4" \
    --output "$output" "$@"

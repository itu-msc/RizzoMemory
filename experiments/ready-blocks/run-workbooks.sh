#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 1 ]]; then
    echo "Usage: $0 OUTPUT.json" >&2
    exit 2
fi

output=$(realpath -m -- "$1")
cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-ready-workbooks.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s -- "$PWD/src" "$scratch/src"
export DUNE_BUILD_DIR="$scratch/build"

for mode in scan delta ready-blocks; do
    env -u RZ_HEAP_SCHEDULER RIZZO_SCHEDULER="$mode" \
        SHEET_BUILD_DIR="$scratch/c-$mode" SHEET_GENERATED_DIR="$scratch/$mode" \
        SHEET_CLOCK_DELTA_WORKLOAD=1 SHEET_CLOCK_DELTA_STATS=1 SHEET_READY_BLOCK_STATS=1 \
        bash web/build-spreadsheet.sh
done

node web/bench/spreadsheet-node.mjs \
    --scan-dir "$scratch/scan" --delta-dir "$scratch/delta" \
    --ready-blocks-dir "$scratch/ready-blocks" --output "$output"

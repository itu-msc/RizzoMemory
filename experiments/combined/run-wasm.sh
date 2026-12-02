#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 1 ]]; then echo "Usage: $0 OUTPUT.json [--timing]" >&2; exit 2; fi
output=$(realpath -m "$1")
shift
options=(--verify-only)
names=()
while [[ $# -gt 0 ]]; do
    case "$1" in
        --timing) options=(--cold-samples 2); shift ;;
        --mode) names+=("$2"); shift 2 ;;
        *) echo "Unknown option: $1" >&2; exit 2 ;;
    esac
done
if [[ ${#names[@]} == 0 ]]; then
    names=(scan scan-dest delta delta-dest delta-single-dest ready-blocks ready-dest singleton singleton-dest deferred-blocks deferred-dest deferred-single deferred-single-dest deferred-stable deferred-stable-dest heads-deferred-single-dest)
fi
cd -- "$(dirname -- "$0")/../.."
scratch=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-combined-wasm.XXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
ln -s "$PWD/src" "$scratch/src"
export DUNE_BUILD_DIR="$scratch/build"
unset RIZZOC
args=()
manifest="$output.builds.txt"
{
    git rev-parse HEAD
    git status --porcelain
    echo "reuse_mode=${RIZZO_REUSE_MODE:-eager}"
    "${EMCC:-emcc}" --version
    sha256sum src/runtime/*.h src/lib/backend_c.ml web/spreadsheet-host.c web/spreadsheet.rizz
} > "$manifest"
for name in "${names[@]}"; do
    mode=4 dest=0 defer=0 stable=0 heads=0 budget=0
    case "$name" in scan*) mode=0;; delta*) mode=3;; esac
    if [[ $name == *-dest ]]; then dest=1; fi
    if [[ $name == *deferred* ]]; then defer=1; fi
    if [[ $name == *single* ]]; then stable=2; elif [[ $name == *stable* ]]; then stable=1; fi
    if [[ $name == *heads* ]]; then heads=1; fi
    if [[ $name == *budgetscan* ]]; then budget=-1
    elif [[ $name =~ budget([0-9]+) ]]; then budget=${BASH_REMATCH[1]}; fi
    flags="-DRZ_HEAP_SCAN_BUDGET=$budget -DRZ_HEAP_DESTINATION=$dest -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=$heads"
    echo "$name scheduler=$mode $flags" >> "$manifest"
    EMCC_CFLAGS="$flags" RZ_HEAP_SCHEDULER="$mode" \
        SHEET_BUILD_DIR="$scratch/c-$name" SHEET_GENERATED_DIR="$scratch/$name" \
        SHEET_CLOCK_DELTA_WORKLOAD=1 SHEET_CLOCK_DELTA_STATS=1 SHEET_READY_BLOCK_STATS=1 \
        bash web/build-spreadsheet.sh
    if [[ ${RIZZO_REUSE_MODE:-eager} == disabled ]]; then
        if grep -Eq '\brz_(reset_(object|signal)|reuse_(object|signal)|destination_reuse_signal)\(' "$scratch/c-$name/spreadsheet.c"; then
            echo "Disabled compiler emitted reset/reuse" >&2; exit 1
        fi
    fi
    sha256sum "$scratch/c-$name/spreadsheet.c" "$scratch/$name/"*.wasm >> "$manifest"
    args+=("--$name-dir" "$scratch/$name")
done
node web/bench/spreadsheet-node.mjs "${args[@]}" --output "$output" --verify-experiment-flags "${options[@]}"

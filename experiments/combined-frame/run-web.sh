#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 1 ]]; then echo "Usage: $0 OUTPUT_DIR [REUSE...]" >&2; exit 2; fi
output=$(realpath -m "$1")
shift
if [[ $# == 0 ]]; then set -- eager drop-guided disabled; fi
mkdir -p "$output"
cd -- "$(dirname -- "$0")/../.."
for reuse in "$@"; do
    case "$reuse" in eager|drop-guided|disabled) ;; *) exit 2;; esac
    for name in scan all-on; do
        mode=0 dest=0 defer=0 stable=0 heads=0
        if [[ $name == all-on ]]; then mode=4 dest=1 defer=1 stable=2 heads=1; fi
        flags="-DRZ_HEAP_SCHEDULER=$mode -DRZ_HEAP_DESTINATION=$dest -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=$heads"
        RIZZO_REUSE_MODE="$reuse" RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="$flags" npm --prefix web test > "$output/$reuse-$name.log" 2>&1
        {
            git rev-parse HEAD
            echo "reuse=$reuse $flags"
            sha256sum web/src/generated/*.wasm web/.build/*.c
        } > "$output/$reuse-$name.build.txt"
        if [[ $reuse == disabled ]]; then
            if grep -Eq '\brz_(reset_(object|signal)|reuse_(object|signal)|destination_reuse_signal)\(' web/.build/{model,nested,todo,spreadsheet}.c; then
                echo "Disabled compiler emitted reset/reuse" >&2; exit 1
            fi
        fi
        echo "$reuse $name browser passed"
    done
done

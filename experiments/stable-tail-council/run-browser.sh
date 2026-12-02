#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 1 ]]; then
    echo "Usage: $0 OUTPUT_DIR" >&2
    exit 2
fi
output=$(realpath -m "$1")
mkdir -p "$output"
cd -- "$(dirname -- "$0")/../.."
# Dependencies and Chromium are installed before this script. Use the usual
# production build, smoke/core suite, Playwright, and browser benchmark.
for name in scan ready-blocks stable-tail deferred-single; do
    mode=4
    flags=
    case "$name" in
        scan) mode=0 ;;
        stable-tail) flags="-DRZ_HEAP_STABLE_TAIL=1" ;;
        deferred-single) flags="-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2" ;;
    esac
    RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="-DRZ_HEAP_SCHEDULER=$mode $flags" \
        npm --prefix web test > "$output/$name-test.log" 2>&1
    npm --prefix web run bench:spreadsheet-browser -- \
        --warm-samples 9 --input-samples 3 --profile-ms 500 \
        --output "$output/$name.json" > "$output/$name-bench.log" 2>&1
    echo "Browser $name verified and measured."
done

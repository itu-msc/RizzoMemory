#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 1 ]]; then
    echo "Usage: $0 OUTPUT_DIR [MODE...]" >&2
    exit 2
fi
output=$(realpath -m "$1")
shift
mkdir -p "$output"
cd -- "$(dirname -- "$0")/../.."
# Dependencies and Chromium are installed before this script. Use the usual
# production build, smoke/core suite, Playwright, and browser benchmark.
if [[ $# == 0 ]]; then set -- scan ready-blocks stable-tail deferred-blocks deferred-stable deferred-single; fi
for name in "$@"; do
    mode=4
    flags=
    case "$name" in
        scan) mode=0 ;;
        stable-tail) flags="-DRZ_HEAP_STABLE_TAIL=1" ;;
        ready-blocks) ;;
        deferred-blocks) flags="-DRZ_HEAP_DEFER_BLOCKS=1" ;;
        deferred-stable) flags="-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=1" ;;
        deferred-single) flags="-DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2" ;;
        *) echo "Unknown browser mode: $name" >&2; exit 2 ;;
    esac
    RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="-DRZ_HEAP_SCHEDULER=$mode $flags" \
        npm --prefix web test > "$output/$name-test.log" 2>&1
    printf 'mode=%s EMCC_CFLAGS=%s\n' "$mode" "$flags" > "$output/$name-build.txt"
    sha256sum web/src/generated/*.wasm >> "$output/$name-build.txt"
    npm --prefix web run bench:spreadsheet-browser -- \
        --warm-samples 9 --input-samples 3 --profile-ms 500 \
        --output "$output/$name.json" > "$output/$name-bench.log" 2>&1
    echo "Browser $name verified and measured."
done

#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "$0")/../.."
probe_dir=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-ready-blocks.XXXXXX")
trap 'rm -rf -- "$probe_dir"' EXIT

flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all)
export ASAN_OPTIONS="${ASAN_OPTIONS:+$ASAN_OPTIONS:}halt_on_error=1"
if [[ $(uname -s) == Linux ]]; then
    flags+=(-fno-pie -no-pie)
    export ASAN_OPTIONS="$ASAN_OPTIONS:detect_leaks=1"
fi

for mode in 0 3 4 4-defer 4-defer-single; do
    defines=(-DRZ_HEAP_SCHEDULER="${mode%%-*}")
    if [[ $mode == *-defer* ]]; then
        defines+=(-DRZ_HEAP_DEFER_BLOCKS=1)
    fi
    if [[ $mode == *-single ]]; then
        defines+=(-DRZ_HEAP_STABLE_TAIL=2)
    fi
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime "${defines[@]}" \
        experiments/ready-blocks/block-probe.c -o "$probe_dir/probe-$mode" -lm
    "$probe_dir/probe-$mode" > "$probe_dir/trace-$mode"
    if [[ $mode != 0 ]]; then
        diff -u "$probe_dir/trace-0" "$probe_dir/trace-$mode"
    fi
done
cat "$probe_dir/trace-0"
echo "ASan and UBSan passed in scheduler modes 0, 3, 4, 4-defer, and 4-defer-single."

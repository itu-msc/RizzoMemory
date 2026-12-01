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

for mode in 0 3 4; do
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -DRZ_HEAP_SCHEDULER="$mode" \
        experiments/ready-blocks/block-probe.c -o "$probe_dir/probe-$mode" -lm
    "$probe_dir/probe-$mode" > "$probe_dir/trace-$mode"
    if [[ $mode != 0 ]]; then
        diff -u "$probe_dir/trace-0" "$probe_dir/trace-$mode"
    fi
done
cat "$probe_dir/trace-0"
echo "ASan and UBSan passed in scheduler modes 0, 3, and 4."

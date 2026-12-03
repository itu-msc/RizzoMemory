#!/usr/bin/env bash
set -euo pipefail

proto=$(cd -- "$(dirname -- "$0")" && pwd)
root=$(cd -- "$proto/../../.." && pwd)
base=89195917385e35cfecf68fab9669f60cf3674eb8
cd "$root"
git diff --quiet "$base" -- src
tmp=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-frontier-smoke.XXXXXX")
trap 'rm -rf -- "$tmp"' EXIT
git archive "$base" src/runtime | tar -x -C "$tmp"
(cd "$tmp" && git apply --check "$proto/frontier.patch" && git apply "$proto/frontier.patch")

if [[ -x _build/default/src/bin/main.exe ]]; then
    _build/default/src/bin/main.exe src/test/scheduler_model.rizz -o "$tmp/scheduler_model"
else
    opam exec -- dune exec rizzoc -- src/test/scheduler_model.rizz -o "$tmp/scheduler_model"
fi

flags=(-O2 -g -DRZ_HEAP_STATS -I"$tmp/src/runtime" -I"$tmp")
"${CC:-cc}" "${flags[@]}" -DRZ_HEAP_SCHEDULER=0 src/test/scheduler_native.c -o "$tmp/scan" -lm
"$tmp/scan" > "$tmp/trace-scan"
for heads in 0 1; do
    for front in 0 1; do
        for interval in 0 1; do
            name="heads-$heads-front-$front-interval-$interval"
            defines=(-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2
                     -DRZ_HEAP_CHANNEL_HEADS="$heads" -DRZ_HEAP_FRONT_ORDER="$front"
                     -DRZ_HEAP_INTERVAL_ACTIVATION="$interval")
            "${CC:-cc}" "${flags[@]}" "${defines[@]}" src/test/scheduler_native.c -o "$tmp/$name" -lm
            "$tmp/$name" > "$tmp/trace-$name"
            cmp "$tmp/trace-scan" "$tmp/trace-$name"
            echo "$name exact native scheduler trace match"
            "${CC:-cc}" "${flags[@]}" "${defines[@]}" "$proto/smoke.c" -o "$tmp/probe" -lm
            "$tmp/probe"
        done
    done
done

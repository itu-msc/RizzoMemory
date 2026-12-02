#!/usr/bin/env bash
set -euo pipefail

usage() {
    echo "Usage: $0 [--sanitize [seed steps] | --production]" >&2
    echo "Run via an opam switch with Dune. CC defaults to cc." >&2
}

flags=(-g -O2)
stats=(-DRZ_HEAP_STATS)
churn_name=ASan/UBSan
modes=(0 1 2 3 4 4-heads 3-stable 4-stable 4-defer 4-defer-stable 3-single 4-single 4-defer-single 4-heads-stable 4-heads-defer-single)
seeds=()
steps=20000
if [[ $# == 1 && $1 == --production ]]; then
    flags=(-g -O3)
    stats=()
    seeds=(1 2654435769 3735928559)
    churn_name=Production
elif [[ $# != 0 ]]; then
    if [[ $1 != --sanitize || ( $# != 1 && $# != 3 ) ]]; then
        usage
        exit 2
    fi
    flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all)
    export ASAN_OPTIONS="${ASAN_OPTIONS:+$ASAN_OPTIONS:}halt_on_error=1"
    if [[ $(uname -s) == Linux ]]; then
        flags+=(-fno-pie -no-pie)
        export ASAN_OPTIONS="$ASAN_OPTIONS:detect_leaks=1"
    fi
    seeds=(1 2654435769 3735928559)
    if [[ $# == 3 ]]; then
        seeds=("$2")
        steps=$3
    fi
fi

cd -- "$(dirname -- "$0")/../.."
tmp=$(mktemp -d "${TMPDIR:-/tmp}/rizzo-scheduler.XXXXXX")
trap 'rm -rf -- "$tmp"' EXIT

# The compiler locates the runtime and stdlib through its build directory.
ln -s -- "$PWD/src" "$tmp/src"
dune exec --disable-promotion --build-dir "$tmp/build" rizzoc -- \
    src/test/scheduler_model.rizz -o "$tmp/scheduler_model"
for mode in "${modes[@]}"; do
    defines=(-DRZ_HEAP_SCHEDULER="${mode%%-*}")
    if [[ $mode == 4-heads* ]]; then
        defines+=(-DRZ_HEAP_CHANNEL_HEADS=1)
    fi
    if [[ $mode == *-stable ]]; then
        defines+=(-DRZ_HEAP_STABLE_TAIL=1)
    elif [[ $mode == *-single ]]; then
        defines+=(-DRZ_HEAP_STABLE_TAIL=2)
    fi
    if [[ $mode == *-defer* ]]; then
        defines+=(-DRZ_HEAP_DEFER_BLOCKS=1)
    fi
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -I"$tmp" "${stats[@]}" "${defines[@]}" \
        src/test/scheduler_native.c -o "$tmp/test-$mode" -lm
done
"${CC:-cc}" "${flags[@]}" -Isrc/runtime -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_CHANNEL_HEADS=1 \
    experiments/channel-heads/channel-head-probe.c -o "$tmp/channel-head-probe" -lm
"$tmp/channel-head-probe"
for stable in 1 2; do
    for heads in 0 1; do
        "${CC:-cc}" "${flags[@]}" -Isrc/runtime -DRZ_HEAP_SCHEDULER=4 \
            -DRZ_HEAP_STABLE_TAIL="$stable" -DRZ_HEAP_CHANNEL_HEADS="$heads" \
            experiments/stable-tail/stable-tail-probe.c -o "$tmp/stable-tail-probe-$stable-$heads" -lm
        "$tmp/stable-tail-probe-$stable-$heads"
    done
done

compare_traces() {
    local mode
    for mode in "${modes[@]}"; do
        if ! "$tmp/test-$mode" "$@" > "$tmp/trace-$mode"; then
            echo "Scheduler mode $mode failed for ${*:-the deterministic inputs}" >&2
            tail -n 5 "$tmp/trace-$mode" >&2
            return 1
        fi
        if [[ $mode != 0 ]] && ! cmp -s "$tmp/trace-0" "$tmp/trace-$mode"; then
            echo "Scheduler mode $mode diverged from scan for ${*:-the deterministic inputs}" >&2
            diff -u "$tmp/trace-0" "$tmp/trace-$mode" | sed -n '1,60p' >&2 || true
            return 1
        fi
    done
}

compare_traces
printf '%s\n' 'Runtime error: nested heap update' > "$tmp/expected-nested"
for mode in "${modes[@]}"; do
    status=0
    "$tmp/test-$mode" --nested > "$tmp/nested-out" 2> "$tmp/nested-err" || status=$?
    if [[ $status != 1 || -s "$tmp/nested-out" ]] || ! cmp -s "$tmp/expected-nested" "$tmp/nested-err"; then
        echo "Scheduler mode $mode gave unexpected nested step output or status $status" >&2
        cat "$tmp/nested-out" "$tmp/nested-err" >&2
        exit 1
    fi
done
echo "Deterministic traces and nested step rejection passed in modes ${modes[*]}."

for seed in "${seeds[@]}"; do
    compare_traces "$seed" "$steps"
    echo "$churn_name churn passed in modes ${modes[*]} with seed $seed and $steps inputs."
done

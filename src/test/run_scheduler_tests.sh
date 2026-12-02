#!/usr/bin/env bash
set -euo pipefail

usage() {
    echo "Usage: $0 [--sanitize [seed steps]]" >&2
    echo "Run via an opam switch with Dune. CC defaults to cc." >&2
}

flags=(-g -O2)
modes=(0 1 2 3 4 4-heads 4-stable 0-dest 1-dest 2-dest 3-dest 4-dest)
seeds=()
steps=20000
if [[ $# != 0 ]]; then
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
    if [[ $mode == 4-heads ]]; then
        defines+=(-DRZ_HEAP_CHANNEL_HEADS=1)
    elif [[ $mode == 4-stable ]]; then
        defines+=(-DRZ_HEAP_STABLE_TAIL=1)
    elif [[ $mode == *-dest ]]; then
        defines+=(-DRZ_HEAP_DESTINATION=1)
    fi
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -I"$tmp" -DRZ_HEAP_STATS "${defines[@]}" \
        src/test/scheduler_native.c -o "$tmp/test-$mode" -lm
done

dune exec --disable-promotion --build-dir "$tmp/build" rizzoc -- \
    experiments/destination-passing/destination-test.rizz -o "$tmp/destination-test-generated"
destination_modes=(0 4 0-dest 1-dest 2-dest 3-dest 4-dest)
# The seeded effectful map writes a cursor position for each invocation.
printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H' > "$tmp/expected-effect"
for mode in "${destination_modes[@]}"; do
    defines=(-DRZ_HEAP_SCHEDULER="${mode%%-*}")
    if [[ $mode == *-dest ]]; then
        defines+=(-DRZ_HEAP_DESTINATION=1)
    fi
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -I"$tmp" -DRZ_HEAP_STATS "${defines[@]}" \
        experiments/destination-passing/destination-test.c -o "$tmp/destination-test-$mode" -lm
    "$tmp/destination-test-$mode" > "$tmp/effect-$mode"
    if ! cmp -s "$tmp/expected-effect" "$tmp/effect-$mode"; then
        echo "Effect output diverged in destination mode $mode" >&2
        cmp "$tmp/expected-effect" "$tmp/effect-$mode" >&2 || true
        exit 1
    fi
done
echo "Destination passing and effect output checks passed in modes ${destination_modes[*]}."

"${CC:-cc}" "${flags[@]}" -Isrc/runtime -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_CHANNEL_HEADS=1 \
    experiments/channel-heads/channel-head-probe.c -o "$tmp/channel-head-probe" -lm
"$tmp/channel-head-probe"
"${CC:-cc}" "${flags[@]}" -Isrc/runtime -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_STABLE_TAIL=1 \
    experiments/stable-tail/stable-tail-probe.c -o "$tmp/stable-tail-probe" -lm
"$tmp/stable-tail-probe"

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
    echo "ASan/UBSan churn passed in modes ${modes[*]} with seed $seed and $steps inputs."
done

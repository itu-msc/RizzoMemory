#!/usr/bin/env bash
set -euo pipefail

usage() {
    echo "Usage: $0 [--sanitize [seed steps] | --production]" >&2
    echo "Run via an opam switch with Dune. CC defaults to cc." >&2
}

flags=(-g -O2)
stats=(-DRZ_HEAP_STATS)
churn_name=ASan/UBSan
modes=(0 1 2 3 4 4-heads 3-stable 4-stable 4-defer 4-defer-stable 3-single 4-single 4-defer-single 4-heads-stable 4-heads-defer-single
       0-dest 1-dest 2-dest 3-dest 4-dest 3-single-dest 4-stable-dest 4-single-dest
       4-defer-dest 4-defer-stable-dest 4-defer-single-dest 4-heads-defer-single-dest)
if [[ ${RZ_TEST_ADAPTIVE:-0} == 1 ]]; then
    for budget in scan 1 5 10 20 40 45 50 80 99 100; do
        modes+=("4-budget$budget" "4-budget$budget-defer-single-dest" "4-budget$budget-heads-defer-single-dest")
    done
fi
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
source src/test/scheduler-mode-flags.sh
reuse_flag=()
if [[ ${RIZZO_REUSE_MODE:-eager} == disabled ]]; then reuse_flag=(-DTEST_REUSE_DISABLED=1); fi
for mode in "${modes[@]}"; do
    mode_defines "$mode"
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -I"$tmp" "${stats[@]}" "${defines[@]}" "${reuse_flag[@]}" \
        src/test/scheduler_native.c -o "$tmp/test-$mode" -lm
    actual=$("$tmp/test-$mode" --configuration)
    [[ $actual == "$expected_config" ]]
    echo "Native $mode configuration: $actual"
done
dune exec --disable-promotion --build-dir "$tmp/build" rizzoc -- \
    experiments/destination-passing/destination-test.rizz -o "$tmp/destination-test-generated"
destination_modes=("${modes[@]}")
# The seeded effectful map writes a cursor position for each invocation.
printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H' > "$tmp/expected-effect"
for mode in "${destination_modes[@]}"; do
    mode_defines "$mode"
    "${CC:-cc}" "${flags[@]}" -Isrc/runtime -I"$tmp" -DRZ_HEAP_STATS "${defines[@]}" "${reuse_flag[@]}" \
        experiments/destination-passing/destination-test.c -o "$tmp/destination-test-$mode" -lm
    actual=$("$tmp/destination-test-$mode" --configuration)
    [[ $actual == "$expected_config" ]]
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

#!/usr/bin/env bash
set -euxo pipefail
cd "${1:?isolated archive root}"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
modes=(0 1 2 3 4 4-heads 3-stable 4-stable 4-defer 4-defer-stable 3-single 4-single 4-defer-single 4-heads-stable 4-heads-defer-single
       0-dest 1-dest 2-dest 3-dest 4-dest 3-single-dest 4-stable-dest 4-single-dest
       4-defer-dest 4-defer-stable-dest 4-defer-single-dest 4-heads-defer-single-dest)
source src/test/scheduler-mode-flags.sh
for scalar in off int; do
    out="scheduler-$scalar"
    mkdir -p "$out"
    _build/default/src/bin/main.exe --scalar-continuations "$scalar" --list-performance both src/test/scheduler_model.rizz -o "$out/scheduler_model"
    _build/default/src/bin/main.exe --scalar-continuations "$scalar" --list-performance both experiments/destination-passing/destination-test.rizz -o "$out/destination-test-generated"
    printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H' > "$out/expected-effect"
    for tail in 0 1; do
        for mode in "${modes[@]}"; do
            mode_defines "$mode"
            label="$tail-$mode"
            flags=(-O1 -DRZ_HEAP_STATS -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT="$tail" -include experiments/ho-auto-policy/ho-auto.h "${defines[@]}" -Isrc/runtime -I"$out")
            gcc "${flags[@]}" src/test/scheduler_native.c -o "$out/test-$label" -lm
            [[ $("$out/test-$label" --configuration) == "$expected_config" ]]
            "$out/test-$label" > "$out/trace-$label"
            cmp "$out/trace-0-0" "$out/trace-$label"
            "$out/test-$label" 1 20000 > "$out/churn-$label"
            cmp "$out/churn-0-0" "$out/churn-$label"
            gcc "${flags[@]}" experiments/destination-passing/destination-test.c -o "$out/destination-$label" -lm
            [[ $("$out/destination-$label" --configuration) == "$expected_config" ]]
            "$out/destination-$label" > "$out/effect-$label"
            cmp "$out/expected-effect" "$out/effect-$label"
            printf 'PASS scalar=%s tail=%s mode=%s, deterministic/seeded/effect traces\n' "$scalar" "$tail" "$mode"
        done
    done
done
cmp scheduler-off/trace-0-0 scheduler-int/trace-0-0
cmp scheduler-off/churn-0-0 scheduler-int/churn-0-0

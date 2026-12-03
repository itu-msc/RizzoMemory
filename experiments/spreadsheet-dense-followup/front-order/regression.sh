#!/usr/bin/env bash
# Ordinary differential checks, using the existing generated-program regression suite.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
runroot=$(realpath "${FRONT_ORDER_OUTPUT:?Set FRONT_ORDER_OUTPUT to a fresh experiment directory}")
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(cat "$runroot/scratch-path.txt")
runtime="$runroot/artifacts/runtime"
out="$runroot/artifacts/regression"
mkdir "$out"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
pin=/tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
export ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1
"$pin" --overwrite-stdpath "$scratch/lean-ready/src/stdlib" "$repo/src/test/scheduler_model.rizz" -o "$out/scheduler_model"
"$pin" --overwrite-stdpath "$scratch/lean-ready/src/stdlib" "$repo/experiments/destination-passing/destination-test.rizz" -o "$out/destination-test-generated"
source "$repo/src/test/scheduler-mode-flags.sh"
flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all -fno-pie -no-pie -DRZ_HEAP_STATS -include "$repo/experiments/ho-auto-policy/ho-auto.h")
# Scan reference and every mode-4 configuration in run_scheduler_tests.sh.
modes=(0 4 4-heads 4-stable 4-defer 4-defer-stable 4-single 4-defer-single 4-heads-stable 4-heads-defer-single 4-dest 4-stable-dest 4-single-dest 4-defer-dest 4-defer-stable-dest 4-defer-single-dest 4-heads-defer-single-dest)
# Cover lean destination with higher-order adapters disabled too.
modes+=(4-defer-single-dest-no-ho)
printf '\033[2;589008H\033[7;977905H\033[7;316867H\033[8;306759H\033[8;125761H' > "$out/expected-effect"
for mode in "${modes[@]}"; do
  mode_defines "${mode%-no-ho}"
  if [[ $mode == *no-ho ]]; then defines+=(-DRZ_HEAP_DESTINATION_HO=0); fi
  cc "${flags[@]}" -I"$runtime" -I"$out" "${defines[@]}" "$repo/src/test/scheduler_native.c" -o "$out/test-$mode" -lm
  cc "${flags[@]}" -I"$runtime" -I"$out" "${defines[@]}" "$repo/experiments/destination-passing/destination-test.c" -o "$out/destination-test-$mode" -lm
  [[ $("$out/test-$mode" --configuration) == "$expected_config" ]]
  [[ $("$out/destination-test-$mode" --configuration) == "$expected_config" ]]
  "$out/destination-test-$mode" > "$out/effect-$mode"
  cmp "$out/expected-effect" "$out/effect-$mode"
  for seed in deterministic 1 2654435769 3735928559; do
    args=()
    if [[ $seed != deterministic ]]; then args=("$seed" 20000); fi
    "$out/test-$mode" "${args[@]}" > "$out/trace-$seed-$mode"
    cmp "$out/trace-$seed-0" "$out/trace-$seed-$mode"
    sha256sum "$out/trace-$seed-$mode"
  done
  echo "ASan/UBSan/leak checks passed: $mode, deterministic, 3 x 20000 churn inputs, retirement and effect controls"
done
cc "${flags[@]}" -I"$runtime" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_CHANNEL_HEADS=1 "$repo/experiments/channel-heads/channel-head-probe.c" -o "$out/channel-head-probe" -lm
"$out/channel-head-probe"
for stable in 1 2; do
  for heads in 0 1; do
    cc "${flags[@]}" -I"$runtime" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_STABLE_TAIL="$stable" -DRZ_HEAP_CHANNEL_HEADS="$heads" "$repo/experiments/stable-tail/stable-tail-probe.c" -o "$out/stable-tail-probe-$stable-$heads" -lm
    "$out/stable-tail-probe-$stable-$heads"
  done
done
sha256sum "$out"/{scheduler_model,destination-test-generated}.c

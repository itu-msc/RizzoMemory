#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?scratch}")
out="$scratch/native-sheet"
mkdir "$out"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for mode in lean-scan-retained-capture lean-ready-retained-capture lean-ready-no-dest-retained-capture; do
  d="$scratch/$mode"
  scheduler=4; defer=1; stable=2; dest=1
  [[ $mode == lean-scan-* ]] && { scheduler=0; defer=0; stable=0; }
  [[ $mode == lean-ready-no-dest-* ]] && dest=0
  set -x
  cc -std=gnu11 -g -O1 -fno-pie -no-pie -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all \
    -include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER="$scheduler" -DRZ_HEAP_DESTINATION="$dest" \
    -DRZ_HEAP_DEFER_BLOCKS="$defer" -DRZ_HEAP_STABLE_TAIL="$stable" -DRZ_HEAP_CHANNEL_HEADS=0 -DSHEET_SCHEDULER_BUILD -DSHEET_INSTRUMENT \
    -I "$d/src/runtime" -I "$d/web" -I "$d/web/.build" "$here/sheet-native.c" -o "$out/$mode" -lm
  sha256sum "$out/$mode"
  set +x
done
ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 \
  node "$here/sheet-native.mjs" "$scratch" "$out" > "$out/results.json"

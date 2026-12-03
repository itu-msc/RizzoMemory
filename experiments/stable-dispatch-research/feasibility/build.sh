#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Prepared scratch}")
p=/tmp/rizzo-tail-overhead.agnsXw
measure="$repo/experiments/continuation-allocation/measurement"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_CC=$(command -v cc) REAL_EMCC=$(command -v emcc)
sha256sum -c "$s/prior-pins.sha256"
for sched in ready scan; do
  (cd "$p/$sched-f1-b" && sha256sum -c "$p/$sched-f1-b.inputs.sha256")
done
{
  cc --version
  emcc --version
  node --version
  sha256sum "$REAL_CC" "$REAL_EMCC" "$(command -v node)" "$repo/experiments/ho-auto-policy/ho-auto.h"
} > "$s/toolchain.txt"
modes=(ready-f1-b ready-f1-direct scan-f1-b scan-f1-direct delta-f1-b delta-f1-direct)
printf '%s\n' "${modes[@]}" > "$s/modes.txt"
if (( $# > 1 )); then shift; builds=("$@"); else builds=("${modes[@]}"); fi
for m in "${builds[@]}"; do
  echo "build $m"
  export ARCHIVE="$s/$m" BUILD_ARGS="$s/$m.args" TAIL=1 RZ_HEAP_SCHEDULER=4
  defer=1; stable=2; profile=lean-ready
  case "$m" in
    scan-*) RZ_HEAP_SCHEDULER=0; defer=0; stable=0; profile=lean-scan;;
    delta-*) RZ_HEAP_SCHEDULER=3; defer=0; stable=2; profile=lean-delta;;
  esac
  export FLAGS="-include $repo/experiments/ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=1"
  cmp "$ARCHIVE/prebuild.c" "$p/ready-f1-b/prebuild.c"
  export RIZZOC="$s/compiler-copy" EMCC="$s/emcc-flags"
  rm -f "$BUILD_ARGS"
  (cd "$ARCHIVE/web" && bash build-spreadsheet.sh)
  cmp "$ARCHIVE/prebuild.c" "$ARCHIVE/web/.build/spreadsheet.c"
  CC="$s/cc-flags" python3 "$measure/native.py" "$s" build "$m" "$ARCHIVE" --delay-fusion 1
  (cd "$ARCHIVE" && find src/runtime src/stdlib web/src/spreadsheet -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/spreadsheet.rizz web/spreadsheet-host.c web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm}) > "$s/$m.inputs.sha256"
  python3 "$repo/experiments/tail-replacement/automatic/profile.py" "$s/profile-$m" --archive "$ARCHIVE" --profile "$profile" --delay-fusion 1 --tail 1
  python3 "$repo/experiments/continuation-allocation/counts/profile-run.py" "$s" "$s/profile-$m"
done
python3 "$measure/native.py" "$s" verify "$s/native-verification.json" "${modes[@]}"
cp "$repo/experiments/spreadsheet-dense-followup/baseline/replay.mjs" "$s/ready-f1-b/web/bench/dense-baseline-replay.mjs"
SHEET_MODES=js,$(IFS=,; echo "${modes[*]}") node "$s/ready-f1-b/web/bench/dense-baseline-replay.mjs" verify-node > "$s/node-verification.json"

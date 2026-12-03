#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Scratch path}")
p=/tmp/rizzo-tail-automatic.MVgMNq
measure="$repo/experiments/continuation-allocation/measurement"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_CC=$(command -v cc) REAL_EMCC=$(command -v emcc)
sha256sum "$p/compiler.exe" "$p/new/web/.build/spreadsheet.c" "$p/new/src/runtime/heap.h" > "$s/prior-pins.sha256"
test "$(sha256sum "$p/compiler.exe" | cut -d' ' -f1)" = 26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769
test "$(sha256sum "$p/new/src/runtime/heap.h" | cut -d' ' -f1)" = 5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc
cp -a "$p/fixtures" "$s/"
mkdir -p "$s/native"
cp -a "$p/"{cc-flags,emcc-flags,compiler-copy} "$s/"
baseline=(ready-f1-t0 ready-f1-t1 ready-f0-t0 ready-f0-t1 scan-f1-t0 scan-f1-t1)
variants=(ready-f1-a ready-f1-b ready-f0-a scan-f1-a scan-f1-b)
for m in "${baseline[@]}"; do
  (cd "$p/$m" && sha256sum -c "$p/$m.inputs.sha256") > "$s/$m.prior-check.log"
  ln -s "$p/$m" "$s/$m"
  cp -a "$p/native/$m" "$s/native/"
  rm "$s/native/$m/verification.json"
  ln -s "$p/profile-$m" "$s/profile-$m"
done
ln -s "$s/ready-f1-a" "$s/lean-ready"
for m in "${variants[@]}"; do
  echo "build $m"
  export ARCHIVE="$s/$m" BUILD_ARGS="$s/$m.args" TAIL=1 RZ_HEAP_SCHEDULER=4
  defer=1; stable=2; fusion=1; profile=lean-ready
  [[ $m != *-f0-* ]] || fusion=0
  if [[ $m == scan-* ]]; then RZ_HEAP_SCHEDULER=0; defer=0; stable=0; profile=lean-scan; fi
  export FLAGS="-include $repo/experiments/ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion -DRZ_HEAP_TAIL_REPLACEMENT=1"
  cp "$ARCHIVE/web/.build/spreadsheet.c" "$ARCHIVE/prebuild.c"
  export RIZZOC="$s/compiler-copy" EMCC="$s/emcc-flags"
  (cd "$ARCHIVE/web" && bash build-spreadsheet.sh)
  cmp "$ARCHIVE/prebuild.c" "$ARCHIVE/web/.build/spreadsheet.c"
  CC="$s/cc-flags" python3 "$measure/native.py" "$s" build "$m" "$ARCHIVE" --delay-fusion "$fusion"
  (cd "$ARCHIVE" && find src/runtime src/stdlib web/src/spreadsheet -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/spreadsheet.rizz web/spreadsheet-host.c web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm}) > "$s/$m.inputs.sha256"
  python3 "$repo/experiments/tail-replacement/automatic/profile.py" "$s/profile-$m" --archive "$ARCHIVE" --profile "$profile" --delay-fusion "$fusion" --tail 1
  python3 "$repo/experiments/continuation-allocation/counts/profile-run.py" "$s" "$s/profile-$m"
done
modes=("${baseline[@]}" "${variants[@]}")
printf '%s\n' "${modes[@]}" > "$s/modes.txt"
python3 "$measure/native.py" "$s" verify "$s/native-verification.json" "${modes[@]}"
cp "$repo/experiments/spreadsheet-dense-followup/baseline/replay.mjs" "$s/ready-f1-a/web/bench/dense-baseline-replay.mjs"
SHEET_MODES=js,$(IFS=,; echo "${modes[*]}") node "$s/ready-f1-a/web/bench/dense-baseline-replay.mjs" verify-node > "$s/node-verification.json"

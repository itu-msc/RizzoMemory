#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Prepared scratch}")
measure="$repo/experiments/continuation-allocation/measurement"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_CC=$(command -v cc) REAL_EMCC=$(command -v emcc)
cat > "$s/cc-flags" <<'WRAP'
#!/usr/bin/env bash
exec "$REAL_CC" -DRZ_HEAP_TAIL_REPLACEMENT="$TAIL" "$@"
WRAP
cat > "$s/emcc-flags" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
read -r -a flags <<< "$FLAGS"
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
cat > "$s/compiler-copy" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
test "$1" = -o
cp "$ARCHIVE/prebuild.c" "$2.c"
WRAP
chmod +x "$s/"{cc-flags,emcc-flags,compiler-copy}
modes=(product-ready product-scan ready-f1-t0 ready-f1-t1 scan-f1-t0 scan-f1-t1 ready-f0-t0 ready-f0-t1)
for mode in "${modes[@]}"; do
  echo "build $mode"
  export ARCHIVE="$s/$mode" BUILD_ARGS="$s/$mode.args"
  export RZ_HEAP_SCHEDULER=4
  defer=1; stable=2; flags=11; fusion=0; export TAIL=0
  if [[ $mode == *scan* ]]; then RZ_HEAP_SCHEDULER=0; defer=0; stable=0; flags=1; fi
  if [[ $mode == *-f1-* ]]; then fusion=1; fi
  if [[ $mode == *-t1 ]]; then TAIL=1; fi
  echo "[$RZ_HEAP_SCHEDULER,$flags]" > "$ARCHIVE/mode.json"
  if [[ $mode != product-* ]]; then
    export FLAGS="-include $repo/experiments/ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion -DRZ_HEAP_TAIL_REPLACEMENT=$TAIL"
    cp "$ARCHIVE/web/.build/spreadsheet.c" "$ARCHIVE/prebuild.c"
    export RIZZOC="$s/compiler-copy" EMCC="$s/emcc-flags"
    (cd "$ARCHIVE/web" && bash build-spreadsheet.sh) > "$s/$mode.build.log" 2>&1
    cmp "$ARCHIVE/prebuild.c" "$ARCHIVE/web/.build/spreadsheet.c"
    cmp "$s/new/web/.build/spreadsheet.c" "$ARCHIVE/web/.build/spreadsheet.c"
  fi
  CC="$s/cc-flags" python3 "$measure/native.py" "$s" build "$mode" "$ARCHIVE" --delay-fusion "$fusion"
  (cd "$ARCHIVE" && find src/runtime src/stdlib web/src/spreadsheet -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/spreadsheet.rizz web/spreadsheet-host.c web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm}) > "$s/$mode.inputs.sha256"
done
printf '%s\n' "${modes[@]}" > "$s/modes.txt"
python3 "$measure/native.py" "$s" verify "$s/native-verification.json" "${modes[@]}"
cp "$repo/experiments/spreadsheet-dense-followup/baseline/replay.mjs" "$s/lean-ready/web/bench/dense-baseline-replay.mjs"
SHEET_MODES=js,$(IFS=,; echo "${modes[*]}") node "$s/lean-ready/web/bench/dense-baseline-replay.mjs" verify-node > "$s/node-verification.json"

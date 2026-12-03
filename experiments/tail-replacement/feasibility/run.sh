#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Prepared scratch}")
src=/tmp/rizzo-scalar-automatic.gWXlg0
measure="$repo/experiments/continuation-allocation/measurement"
count="$repo/experiments/continuation-allocation/counts"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_CC=$(command -v cc) REAL_EMCC=$(command -v emcc)
cat > "$scratch/cc-replacement" <<'EOF'
#!/usr/bin/env bash
exec "$REAL_CC" -DRZ_HEAP_TAIL_REPLACEMENT=1 "$@"
EOF
cat > "$scratch/emcc-replacement" <<'EOF'
#!/usr/bin/env bash
exec "$REAL_EMCC" -DRZ_HEAP_TAIL_REPLACEMENT=1 "$@"
EOF
cat > "$scratch/emcc-build" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
read -r -a flags <<< "$FLAGS"
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
EOF
# build-spreadsheet.sh expects the compiler to populate .c. Use the actual
# archived generated C unchanged except for the exact disposable metadata.
cat > "$scratch/compiler-copy" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
test "$1" = -o
cp "$ARCHIVE/pre-tail-build.c" "$2.c"
EOF
chmod +x "$scratch/"{cc-replacement,emcc-replacement,emcc-build,compiler-copy}
modes=(original-off automatic-off replacement-off scan-original-off scan-automatic-off scan-replacement-off)
for mode in "${modes[@]}"; do
  echo "build $mode"
  export ARCHIVE="$scratch/$mode" BUILD_ARGS="$scratch/$mode.args"
  export RZ_HEAP_SCHEDULER=4
  defer=1; stable=2; flags=11; profile=lean-ready; replacement=0
  [[ $mode != scan-* ]] || { RZ_HEAP_SCHEDULER=0; defer=0; stable=0; flags=1; profile=lean-scan; }
  [[ $mode != *replacement* ]] || replacement=1
  echo "[$RZ_HEAP_SCHEDULER,$flags]" > "$ARCHIVE/mode.json"
  export FLAGS="-include $repo/experiments/ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=$replacement"
  cp "$ARCHIVE/web/.build/spreadsheet.c" "$ARCHIVE/pre-tail-build.c"
  export RIZZOC="$scratch/compiler-copy" EMCC="$scratch/emcc-build"
  (cd "$ARCHIVE/web" && bash build-spreadsheet.sh) > "$scratch/$mode.build.log" 2>&1
  cmp "$ARCHIVE/pre-tail-build.c" "$ARCHIVE/web/.build/spreadsheet.c"
  export CC="$REAL_CC"
  [[ $replacement == 0 ]] || CC="$scratch/cc-replacement"
  python3 "$measure/native.py" "$scratch" build "$mode" "$ARCHIVE" --delay-fusion 1
  (cd "$ARCHIVE" && find src/runtime src/stdlib web/src/spreadsheet -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/spreadsheet.rizz web/spreadsheet-host.c web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm}) > "$scratch/$mode.inputs.sha256"
done
python3 "$measure/native.py" "$scratch" verify "$scratch/native-verification.json" "${modes[@]}"
cp "$repo/experiments/spreadsheet-dense-followup/baseline/replay.mjs" "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs"
SHEET_MODES=js,$(IFS=,; echo "${modes[*]}") node "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs" verify-node > "$scratch/node-verification.json"
for mode in "${modes[@]}"; do
  echo "profile $mode"
  profile=lean-ready
  [[ $mode != scan-* ]] || profile=lean-scan
  cc="$REAL_CC"; emcc="$REAL_EMCC"
  if [[ $mode == *replacement* ]]; then cc="$scratch/cc-replacement"; emcc="$scratch/emcc-replacement"; fi
  python3 "$repo/experiments/scalar-continuations/clone/profile.py" "$scratch/profile-$mode" --archive "$scratch/$mode" --profile "$profile" --delay-fusion 1 --cc "$cc" --emcc "$emcc"
  python3 "$count/profile-run.py" "$scratch" "$scratch/profile-$mode"
done

#!/usr/bin/env bash
set -eo pipefail
out=$(realpath "${1:?Specify the fresh evidence directory created by prepare.sh}")
# Never replace original verification records.
test ! -e "$out/web.exit"
test ! -e "$out/lean-ready-fusion-0.log" && test ! -e "$out/lean-ready-fusion-1.log" && test ! -e "$out/web-environment.txt"
set -o noclobber
scratch=$(cat "$out/scratch-path.txt")
export ARCHIVE="$scratch/archive"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
set -u
export REAL_EMCC=$(command -v emcc) PIN="$ARCHIVE/_build/default/src/bin/main.exe"
export HO_AUTO_HEADER="$scratch/ho-auto.h"
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
export PLAYWRIGHT_PORT=43891
unset RIZZO_SCHEDULER EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off RZ_HEAP_SCHEDULER=4
cat > "$scratch/rizzoc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
cat > "$scratch/emcc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
flags=(-include "$HO_AUTO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 "-DRZ_HEAP_DELAY_FUSION=$FUSION")
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$scratch/"{rizzoc,emcc}
export RIZZOC="$scratch/rizzoc" EMCC="$scratch/emcc"
{
  node --version
  npm --version
  "$REAL_EMCC" --version
  sha256sum "$PIN" "$ARCHIVE/src/runtime/heap.h" "$HO_AUTO_HEADER"
  printf '%s\n' "compiler: reuse=$RIZZO_REUSE_MODE perceus=$RIZZO_PERCEUS list=$RIZZO_LIST_PERFORMANCE typed=$RIZZO_TYPED_BACKEND"
} > "$out/web-environment.txt"
status=0
for FUSION in 1 0; do
  export FUSION
  label="lean-ready-fusion-$FUSION"
  export BUILD_ARGS="$out/$label.args"
  : > "$BUILD_ARGS"
  if (cd "$ARCHIVE/web" && npm test) > "$out/$label.log" 2>&1; then
    echo "$label npm test PASS"
  else
    echo "$label npm test FAIL"
    status=1
    continue
  fi
  cd "$ARCHIVE"
  sha256sum web/.build/*.c web/src/generated/*.wasm > "$out/$label.sha256"
  grep -n -A 8 -E '^#define RZ_DELAY_FUSION_METADATA|^static rz_fun \*rz_delay_fusion_target' web/.build/spreadsheet.c > "$out/$label.metadata.txt"
  "$EMCC" -dM -E -I src/runtime -I web/.build -DSHEET_SCHEDULER_BUILD web/spreadsheet-host.c | grep -E '^#define (RZ_HEAP_DELAY_FUSION|RZ_DELAY_FUSION_METADATA|RZ_HEAP_SCHEDULER|RZ_HEAP_DESTINATION|RZ_HEAP_DESTINATION_HO|RZ_HEAP_DEFER_BLOCKS|RZ_HEAP_STABLE_TAIL|RZ_HEAP_CHANNEL_HEADS) ' > "$out/$label.macros.txt"
  grep -Fx "#define RZ_HEAP_DELAY_FUSION $FUSION" "$out/$label.macros.txt"
  if [[ $FUSION == 1 ]]; then
    grep -Fx '#define RZ_DELAY_FUSION_METADATA 1' "$out/$label.macros.txt"
  else
    ! grep -q '^#define RZ_DELAY_FUSION_METADATA ' "$out/$label.macros.txt"
  fi
  node web/tests/spreadsheet-core.mjs '{"wasmDirectory":"web/src/generated","schedulerMode":4,"experimentFlags":11}' --json > "$out/$label-scheduler.json"
  cp web/.build/spreadsheet.c "$scratch/$label.spreadsheet.c"
  echo "$label metadata and scheduler checks PASS"
done
exit "$status"

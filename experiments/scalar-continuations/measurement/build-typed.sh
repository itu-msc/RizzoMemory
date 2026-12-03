#!/usr/bin/env bash
# Build genuine typed-int production and counted modules with the supplied isolated compiler and runtime.
# Same flags and registration as continuation-allocation/measurement/build-fusion.sh.
set -euo pipefail
here=$(cd "$(dirname "$0")/../../continuation-allocation/measurement" && pwd)
scratch=$(realpath "${1:?Missing prepared baseline scratch}")
inputs=$(realpath "${2:?Missing isolated compiler/runtime input directory}")
profile=${3:?Missing lean reference}
fusion=${4:?Missing opt-in flag (0 or 1)}
[[ $fusion == 0 || $fusion == 1 ]]
registration=${5:-register}
[[ $registration == register || $registration == build-only ]]
case "$profile" in
  lean-scan) scheduler=0; defer=0; stable=0 ;;
  lean-ready) scheduler=4; defer=1; stable=2 ;;
  lean-delta) scheduler=3; defer=0; stable=2 ;;
  *) exit 2 ;;
esac
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export COMPILER="$inputs/_build/default/src/bin/main.exe" REAL_EMCC=$(command -v emcc)
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=int
export RZ_HEAP_SCHEDULER=$scheduler
export FLAGS="-include $here/../../ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion"
unset RIZZO_SCHEDULER EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
mode="typed-int-$profile-$fusion"
export ARCHIVE="$inputs/$mode"
test ! -e "$ARCHIVE"
cp -a "$scratch/$profile" "$ARCHIVE"
cp "$inputs/heap.h" "$ARCHIVE/src/runtime/heap.h"
export BUILD_ARGS="$inputs/$mode.args"
export RIZZOC="$inputs/$mode.compiler-wrapper" EMCC="$inputs/$mode.emcc-wrapper"
cat > "$RIZZOC" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$COMPILER" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$COMPILER" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
cat > "$EMCC" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
read -r -a flags <<< "$FLAGS"
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$RIZZOC" "$EMCC"
printf 'compiler: reuse=hybrid perceus=off list=both typed=int\nruntime: scheduler=%d %s\n' "$scheduler" "$FLAGS" > "$BUILD_ARGS"
(cd "$ARCHIVE/web" && npm run build:spreadsheet) > "$inputs/$mode.build.log" 2>&1
(cd "$ARCHIVE" && find src/runtime -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm} web/spreadsheet-host.c) > "$inputs/$mode.inputs.sha256"
grep -q '^#define RZ_DELAY_FUSION_METADATA 1$' "$ARCHIVE/web/.build/spreadsheet.c"
if [[ $registration == register ]]; then
  "$here/run.sh" "$scratch" register "$mode" "$profile" "$ARCHIVE" "$fusion"
  cp "$BUILD_ARGS" "$inputs/$mode.inputs.sha256" "$scratch/"
fi

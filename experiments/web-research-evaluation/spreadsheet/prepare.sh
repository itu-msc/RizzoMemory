#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
pins=${PINS:-/tmp/rizzo-research-candidate-build.RfXRJI}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch=${1:-$(mktemp -d /tmp/rizzo-sheet-web-research.XXXXXX)}
mkdir -p "$scratch"
scratch=$(realpath "$scratch")
printf '%s\n' "$scratch"
export REAL_EMCC=$(command -v emcc)
export HO_AUTO_HEADER="$repo/experiments/ho-auto-policy/ho-auto.h"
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
flags=()
if [[ $MODE == lean-ready ]]; then
  flags=(-include "$HO_AUTO_HEADER" -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0)
  # build-spreadsheet.sh passes its own scheduler flag. Other hosts need it here.
  if [[ " $* " != *" -DRZ_HEAP_SCHEDULER="* ]]; then flags+=(-DRZ_HEAP_SCHEDULER=4); fi
fi
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$scratch/"{rizzoc,emcc}
export RIZZOC="$scratch/rizzoc" EMCC="$scratch/emcc"
{
  node --version
  "$REAL_EMCC" --version
  git -C "$repo" rev-parse 7f8980f c299016 966f97f
  sha256sum "$HO_AUTO_HEADER" "$pins/"{966f97f,c299016}/_build/default/src/bin/main.exe
  git -C "$repo" diff --stat c299016 7f8980f -- web
  git -C "$repo" diff --exit-code c299016 7f8980f -- web/src/spreadsheet web/spreadsheet.html web/spreadsheet.rizz web/bench/spreadsheet-browser.mjs web/package-lock.json
  git -C "$repo" diff --exit-code 966f97f 7f8980f -- src dune-project rizzoc.opam
} > "$scratch/environment.txt"
for mode in published-scan published-ready lean-ready; do
  export MODE=$mode ARCHIVE="$scratch/$mode" BUILD_ARGS="$scratch/$mode.args"
  rev=c299016; compiler=c299016
  if [[ $mode == lean-ready ]]; then rev=7f8980f; compiler=966f97f; fi
  export PIN="$pins/$compiler/_build/default/src/bin/main.exe"
  mkdir "$ARCHIVE"
  git -C "$repo" archive "$rev" web src | tar -x -C "$ARCHIVE"
  ln -s "$repo/web/node_modules" "$ARCHIVE/web/node_modules"
  unset RIZZO_SCHEDULER RZ_HEAP_SCHEDULER RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
  if [[ $mode == published-ready ]]; then export RZ_HEAP_SCHEDULER=4; fi
  if [[ $mode == lean-ready ]]; then
    export RZ_HEAP_SCHEDULER=4 RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
  fi
  : > "$BUILD_ARGS"
  echo "Building $mode"
  (cd "$ARCHIVE/web" && npm run build) > "$scratch/$mode.build.log" 2>&1
  (cd "$ARCHIVE/web" && find .build src/generated dist -type f -print0 | sort -z | xargs -0 sha256sum) > "$scratch/$mode.sha256"
done

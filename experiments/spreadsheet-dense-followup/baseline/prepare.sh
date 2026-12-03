#!/usr/bin/env bash
# Fresh scratch only. Prior bundles and reports are read-only inputs.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
prior=${PRIOR_SHEET:-/tmp/rizzo-sheet-web-research.h3f5rt}
pins=${PINS:-/tmp/rizzo-research-candidate-build.RfXRJI}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch=${1:?Usage: prepare.sh NEW-SCRATCH [mode...]}
mkdir -p "$scratch"
scratch=$(realpath "$scratch")
if [[ $scratch == "$prior" || $scratch == "$prior/"* || $scratch == "$repo" || $scratch == "$repo/"* ]]; then
  echo "Use a scratch directory outside prior archives and repository" >&2; exit 2
fi
shift
if (($# == 0)); then set -- published-scan published-ready lean-ready candidate-default-scan lean-scan lean-delta lean-ready-no-ho lean-ready-no-dest; fi
export REAL_EMCC=$(command -v emcc)
export PIN="$pins/966f97f/_build/default/src/bin/main.exe"
export HO_AUTO_HEADER="$repo/experiments/ho-auto-policy/ho-auto.h"
cat > "$scratch/compiler-wrapper" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
cat > "$scratch/emcc-wrapper" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
read -r -a args <<< "$PROFILE_FLAGS"
flags=(-include "$HO_AUTO_HEADER" "${args[@]}")
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$scratch/"{compiler-wrapper,emcc-wrapper}
export RIZZOC="$scratch/compiler-wrapper" EMCC="$scratch/emcc-wrapper"
{
  node --version
  "$REAL_EMCC" --version
  git -C "$repo" rev-parse 7df0527 966f97f c299016
  sha256sum "$PIN" "$HO_AUTO_HEADER"
  git -C "$repo" diff --exit-code 966f97f 7df0527 -- src dune-project rizzoc.opam
  git -C "$repo" diff --exit-code c299016 7df0527 -- web/src/spreadsheet web/spreadsheet.html web/spreadsheet.rizz web/package-lock.json
} > "$scratch/environment.txt"
for mode; do
  [[ $mode =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ ]] || { echo "Invalid mode name: $mode" >&2; exit 2; }
  profile=${SHEET_BASE_MODE:-$mode}
  if [[ -n ${SHEET_BASE_MODE:-} ]]; then
    [[ $# == 1 && $mode != "$profile" && $profile != published-* && $profile != lean-ready ]] ||
      { echo "Custom variant requires one distinct name and a rebuilt candidate profile (use lean-ready-rebuild for ready4)" >&2; exit 2; }
  fi
  export ARCHIVE="$scratch/$mode" BUILD_ARGS="$scratch/$mode.args"
  test ! -e "$ARCHIVE" || { echo "Archive already exists: $ARCHIVE" >&2; exit 2; }
  case "$mode" in
    published-scan|published-ready|lean-ready)
      [[ -z ${SHEET_BASE_MODE:-} ]] || { echo "Choose a distinct custom mode name" >&2; exit 2; }
      # Validate prior manifests before copying. Never write into prior.
      (cd "$prior/$mode/web" && sha256sum -c "$prior/$mode.sha256") > "$scratch/$mode.prior-check.log"
      cp -a "$prior/$mode" "$ARCHIVE"
      for suffix in args sha256 build.log browser-verification.json; do
        cp "$prior/$mode.$suffix" "$scratch/$mode.$suffix"
      done
      if [[ -d "$prior/phase-$mode/web" ]]; then
        (cd "$prior/phase-$mode/web" && sha256sum -c "$here/../../web-research-evaluation/spreadsheet/verification/$mode.phase.sha256") > "$scratch/$mode.phase-prior-check.log"
        cp -a "$prior/phase-$mode" "$scratch/"
        cp "$prior/$mode.phase-dom-verification.json" "$scratch/"
      fi
      continue ;;
  esac
  unset RIZZO_SCHEDULER RZ_HEAP_SCHEDULER RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
  export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
  dest=1; defer=0; stable=0; ho=
  case "$profile" in
    candidate-default-scan) RZ_HEAP_SCHEDULER=0; dest=0
      unset RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND ;;
    lean-scan) RZ_HEAP_SCHEDULER=0 ;;
    lean-delta) RZ_HEAP_SCHEDULER=3; stable=2 ;;
    lean-ready-rebuild) RZ_HEAP_SCHEDULER=4; defer=1; stable=2 ;;
    lean-ready-no-ho) RZ_HEAP_SCHEDULER=4; defer=1; stable=2; ho=-DRZ_HEAP_DESTINATION_HO=0 ;;
    lean-ready-no-dest) RZ_HEAP_SCHEDULER=4; defer=1; stable=2; dest=0 ;;
    *) echo "Unknown mode $mode" >&2; exit 2 ;;
  esac
  export RZ_HEAP_SCHEDULER
  export PROFILE_FLAGS="-DRZ_HEAP_DESTINATION=$dest -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 $ho ${SHEET_RUNTIME_FLAGS:-}"
  mkdir "$ARCHIVE"
  git -C "$repo" archive 7df0527 web src | tar -x -C "$ARCHIVE"
  printf '[%s,%s]\n' "$RZ_HEAP_SCHEDULER" "$((dest + 2 * defer + 4 * stable))" > "$ARCHIVE/mode.json"
  if [[ -n ${SHEET_RUNTIME_OVERLAY:-} ]]; then
    test -d "$SHEET_RUNTIME_OVERLAY"
    # Directory contents are relative to src/runtime, not repository root.
    cp -a "$SHEET_RUNTIME_OVERLAY/." "$ARCHIVE/src/runtime/"
    (cd "$ARCHIVE/src/runtime" && find . -type f -print0 | sort -z | xargs -0 sha256sum) > "$scratch/$mode.runtime.sha256"
  fi
  ln -s "$repo/web/node_modules" "$ARCHIVE/web/node_modules"
  # The regular Vite multi-entry build also expects unrelated app artifacts.
  # Copy those from the verified prior candidate. Only spreadsheet is rebuilt.
  mkdir -p "$ARCHIVE/web/src/generated"
  cp "$prior/lean-ready/web/src/generated/"{nested,rizzo,todo}.{mjs,wasm} "$ARCHIVE/web/src/generated/"
  {
    printf 'compiler: reuse=%s perceus=%s list=%s typed=%s\n' "${RIZZO_REUSE_MODE:-default}" "${RIZZO_PERCEUS:-default}" "${RIZZO_LIST_PERFORMANCE:-default}" "${RIZZO_TYPED_BACKEND:-default}"
    printf 'runtime: scheduler=%s %s\n' "$RZ_HEAP_SCHEDULER" "$PROFILE_FLAGS"
  } > "$BUILD_ARGS"
  echo "Building $mode"
  (cd "$ARCHIVE/web" && npm run build:spreadsheet && node_modules/.bin/vite build) > "$scratch/$mode.build.log" 2>&1
  (cd "$ARCHIVE/web" && find .build src/generated dist -type f -print0 | sort -z | xargs -0 sha256sum) > "$scratch/$mode.sha256"
done
printf '%s\n' "$scratch"

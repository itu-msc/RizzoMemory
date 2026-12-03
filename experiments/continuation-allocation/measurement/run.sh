#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
baseline="$here/../../spreadsheet-dense-followup/baseline"
scratch=$(realpath "${1:?Usage: run.sh SCRATCH register|time ...}")
command=${2:?Missing command}
shift 2
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
case "$command" in
  register)
    # A variant provides its exact raw C, counted C, runtime and both Wasm module pairs.
    mode=${1:?Missing alternative name}
    profile=${2:?Missing lean base profile}
    archive=$(realpath "${3:?Missing exact source archive}")
    fusion=${4:?Specify delay-fusion flag 0 or 1 used for the Wasm build}
    [[ $fusion == 0 || $fusion == 1 ]]
    [[ $mode =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ && $mode != js && $mode != lean-scan && $mode != lean-ready && $mode != lean-delta ]]
    case "$profile" in
      lean-scan) scheduler=0; flags=1 ;;
      lean-ready) scheduler=4; flags=11 ;;
      lean-delta) scheduler=3; flags=9 ;;
      *) exit 2 ;;
    esac
    diff -r "$scratch/lean-ready/web/src/spreadsheet" "$archive/web/src/spreadsheet"
    cmp "$scratch/lean-ready/web/spreadsheet-host.c" "$archive/web/spreadsheet-host.c"
    cmp "$scratch/lean-ready/web/spreadsheet.rizz" "$archive/web/spreadsheet.rizz"
    cmp "$scratch/lean-ready/web/spreadsheet.html" "$archive/web/spreadsheet.html"
    test -s "$archive/web/.build/spreadsheet.c"
    test -s "$archive/web/.build/spreadsheet-counted.c"
    test -d "$archive/src/runtime"
    "$baseline/register.sh" "$scratch" "$mode" "$archive/web/src/generated" "$scheduler" "$flags"
    cp -a "$archive/src/runtime" "$scratch/$mode/runtime-input"
    mkdir -p "$scratch/$mode/src" "$scratch/$mode/web/.build"
    mv "$scratch/$mode/runtime-input" "$scratch/$mode/src/runtime"
    cp "$archive/web/spreadsheet-host.c" "$archive/web/spreadsheet.rizz" "$scratch/$mode/web/"
    cp "$archive/web/.build/"{spreadsheet.c,spreadsheet-counted.c} "$scratch/$mode/web/.build/"
    printf '%s\n' "$archive" > "$scratch/$mode.source-archive.txt"
    python3 "$here/native.py" "$scratch" build "$mode" "$scratch/$mode" --delay-fusion "$fusion"
    python3 "$here/native.py" "$scratch" verify "$scratch/$mode.native-verification.json" "$mode"
    SHEET_MODES="js,$mode" "$baseline/run.sh" "$scratch" verify "$scratch/$mode.node-verification.json"
    python3 "$here/check-verification.py" "$scratch" "$scratch/$mode.node-verification.json" "$mode"
    ;;
  time)
    [[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
      echo "Coordinate a quiet timing window with the parent before running." >&2; exit 2;
    }
    out=$(realpath "${1:?Missing fresh output directory}")
    suffix=$(basename "$out")
    [[ $suffix =~ ^[a-zA-Z0-9_-]+$ ]]
    test ! -e "$out"
    shift
    modes=( "$@" )
    (("${#modes[@]}" >= 4)) # Three baseline controls and at least one variant.
    for control in lean-scan lean-ready lean-delta; do
      [[ " ${modes[*]} " == *" $control "* ]]
    done
    for mode in "${modes[@]}"; do
      [[ $mode =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ ]]
      test ! -e "$scratch/$mode.browser-$suffix.json"
      (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
    done
    samples=${SHEET_SAMPLES:-21}
    [[ $samples =~ ^[0-9]+$ ]] && ((samples >= 1 && samples <= 101))
    mkdir "$out"
    python3 "$here/merge-verification.py" "$scratch" "$out/verification.json" "${modes[@]}"
    python3 "$here/check-verification.py" "$scratch" "$out/verification.json" "${modes[@]}"
    export SHEET_VERIFICATION="$out/verification.json"
    export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
    export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
    # These are serial; no verification builds or other benchmarks may overlap.
    python3 "$here/native.py" "$scratch" time "$out/native.json" "${modes[@]}" --samples "$samples"
    "$baseline/run.sh" "$scratch" node "$samples" 0 "$out/node.json"
    "$baseline/run.sh" "$scratch" browser "$samples" "$suffix"
    for mode in "${modes[@]}"; do
      cp "$scratch/$mode.browser-$suffix.json" "$out/$mode.browser.json"
    done
    ;;
  *) exit 2 ;;
esac

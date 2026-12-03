#!/usr/bin/env bash
set -eo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Fresh scratch directory}")
pins=$(realpath "${2:?Fresh compiler archives}")
if [[ ${RESUME_PREPARATION:-} != 1 ]]; then mkdir "$scratch"; else test -d "$scratch"; fi
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
set -u
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
export PLAYWRIGHT_PORT=43917
export REAL_EMCC=$(command -v emcc)
export HO_AUTO_HEADER="$here/../../ho-auto-policy/ho-auto.h"
unset RIZZO_SCHEDULER EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off RZ_HEAP_SCHEDULER=4
export RIZZOC="$scratch/rizzoc" EMCC="$scratch/emcc"
cat > "$RIZZOC" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
cat > "$EMCC" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
flags=(-include "$HO_AUTO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 "-DRZ_HEAP_DELAY_FUSION=$DENSE" "-DRZ_HEAP_TAIL_REPLACEMENT=$DENSE")
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$RIZZOC" "$EMCC"
{
  git -C "$repo" rev-parse 7f8980f 07cd286
  git -C "$repo" diff --cached --exit-code 07cd286 -- src dune-project rizzoc.opam
  node --version; npm --version; "$REAL_EMCC" --version; cc --version
  sha256sum "$HO_AUTO_HEADER" "$pins/"{7f8980f,07cd286}/_build/default/src/bin/main.exe
} > "$scratch/environment.txt"
modes=(lean-ready integrated-ready integrated-dense)
for mode in "${modes[@]}"; do
  if [[ ${RESUME_PREPARATION:-} == 1 && -s "$scratch/$mode.sha256" && -s "$scratch/native/$mode/build.json" ]]; then
    (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
    continue
  fi
  rev=07cd286; export DENSE=0 RIZZO_SCALAR_CONTINUATIONS=off
  if [[ $mode == lean-ready ]]; then rev=7f8980f; unset RIZZO_SCALAR_CONTINUATIONS; fi
  if [[ $mode == integrated-dense ]]; then export DENSE=1 RIZZO_SCALAR_CONTINUATIONS=int; fi
  export ARCHIVE="$scratch/$mode" PIN="$pins/$rev/_build/default/src/bin/main.exe"
  mkdir "$ARCHIVE"
  git -C "$repo" archive "$rev" src dune-project rizzoc.opam | tar -x -C "$ARCHIVE"
  git -C "$repo" archive 7f8980f web | tar -x -C "$ARCHIVE"
  diff -r --exclude=run_scheduler_publication.sh "$pins/$rev/src" "$ARCHIVE/src"
  ln -s "$repo/web/node_modules" "$ARCHIVE/web/node_modules"
  printf '[4,11]\n' > "$ARCHIVE/mode.json"
  export BUILD_ARGS="$scratch/$mode.args"
  printf 'source=%s; compiler reuse=%s perceus=%s list=%s typed=%s scalar=%s; fusion=%s retention=%s\n' "$rev" "$RIZZO_REUSE_MODE" "$RIZZO_PERCEUS" "$RIZZO_LIST_PERFORMANCE" "$RIZZO_TYPED_BACKEND" "${RIZZO_SCALAR_CONTINUATIONS:-not available}" "$DENSE" "$DENSE" > "$BUILD_ARGS"
  echo "Building and testing $mode"
  if [[ $mode == lean-ready ]]; then
    (cd "$ARCHIVE/web" && npm run build) > "$scratch/$mode.build.log" 2>&1
  else
    if (cd "$ARCHIVE/web" && npm test) > "$scratch/$mode.build.log" 2>&1; then
      printf '0\n' > "$scratch/$mode.npm-test.exit"
    else
      status=$?
      printf '%s\n' "$status" > "$scratch/$mode.npm-test.exit"
      echo "$mode npm test failed ($status); see log" >&2
      exit "$status"
    fi
  fi
  (cd "$ARCHIVE/web" && find .build src/generated dist -type f -print0 | sort -z | xargs -0 sha256sum) > "$scratch/$mode.sha256"
  (cd "$ARCHIVE" && find src web -type f ! -path 'web/test-results/*' -print0 | sort -z | xargs -0 sha256sum) > "$scratch/$mode.inputs.sha256"
  "$EMCC" -dM -E -I "$ARCHIVE/src/runtime" -I "$ARCHIVE/web/.build" -DSHEET_SCHEDULER_BUILD "$ARCHIVE/web/spreadsheet-host.c" | grep -E '^#define (RZ_HEAP_(DELAY_FUSION|TAIL_REPLACEMENT|SCHEDULER|DESTINATION|DESTINATION_HO|DEFER_BLOCKS|STABLE_TAIL|CHANNEL_HEADS)|RZ_(DELAY_FUSION|TAIL_REPLACEMENT)_METADATA) ' > "$scratch/$mode.macros.txt"
  if [[ $mode == integrated-dense ]]; then
    grep -Fx '#define RZ_DELAY_FUSION_METADATA 1' "$scratch/$mode.macros.txt"
    grep -Fx '#define RZ_TAIL_REPLACEMENT_METADATA 1' "$scratch/$mode.macros.txt"
  fi
  python3 "$here/native.py" "$scratch" build "$mode" "$ARCHIVE" --delay-fusion "$DENSE" --tail-replacement "$DENSE"
done
# Keep the exact executables used by both compilers in the archive.
# The dense build uses the same integrated compiler as integrated-ready.
for binding in lean-ready:7f8980f integrated-ready:07cd286; do
  mode=${binding%%:*}
  rev=${binding#*:}
  relative=_build/default/src/bin/main.exe
  original="$pins/$rev/$relative"
  copied="$scratch/$mode/$relative"
  mkdir -p "$(dirname "$copied")"
  if [[ -e $copied ]]; then
    cmp "$original" "$copied"
  else
    cp -p "$original" "$copied"
  fi
done
compiler_manifest=$(mktemp "$scratch/.compiler-pins.XXXXXX")
(cd "$scratch" && sha256sum lean-ready/_build/default/src/bin/main.exe integrated-ready/_build/default/src/bin/main.exe) > "$compiler_manifest"
if [[ -e $scratch/compilers.sha256 ]]; then
  cmp "$compiler_manifest" "$scratch/compilers.sha256"
  rm "$compiler_manifest"
else
  mv "$compiler_manifest" "$scratch/compilers.sha256"
fi
mkdir "$scratch/fixtures"
node "$here/../../continuation-allocation/measurement/oracle.mjs" "$scratch/lean-ready/web" "$scratch/fixtures"
python3 "$here/native.py" "$scratch" verify "$scratch/native-verification.json" "${modes[@]}"
export SHEET_MODES="js,$(IFS=,; echo "${modes[*]}")"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
"$here/../../spreadsheet-dense-followup/baseline/run.sh" "$scratch" verify "$scratch/verification.json"
python3 "$here/../../continuation-allocation/measurement/check-verification.py" "$scratch" "$scratch/verification.json" "${modes[@]}"
printf 'Prepared %s\n' "$scratch"

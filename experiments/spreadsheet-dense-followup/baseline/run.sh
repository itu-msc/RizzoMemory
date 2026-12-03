#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Usage: run.sh SCRATCH register|verify|node|browser|phase-prepare|phase [...]}")
command=${2:?Missing command}
shift 2
if [[ $command == register ]]; then exec "$here/register.sh" "$scratch" "$@"; fi
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
export SHEET_MODES=${SHEET_MODES:-js,published-scan,published-ready,candidate-default-scan,lean-scan,lean-ready,lean-delta,lean-ready-no-ho,lean-ready-no-dest}
IFS=, read -ra modes <<< "$SHEET_MODES"
anchor="$scratch/lean-ready/web"
test -d "$anchor"
for mode in "${modes[@]}"; do
  [[ $mode == js ]] && continue
  test -d "$scratch/$mode/web"
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") > /dev/null
done
cp "$here/replay.mjs" "$anchor/bench/dense-baseline-replay.mjs"
case "$command" in
  verify)
    output=${1:-"$scratch/verification.json"}
    test ! -e "$output"
    set -o noclobber
    node "$anchor/bench/dense-baseline-replay.mjs" verify-node > "$output"
    for mode in "${modes[@]}"; do
      [[ $mode == js ]] && continue
      # Prior archive verification is copied by prepare.sh; don't repeat it.
      [[ -s "$scratch/$mode.browser-verification.json" ]] && continue
      web="$scratch/$mode/web"
      cp "$here/replay.mjs" "$web/bench/dense-baseline-replay.mjs"
      node "$web/bench/dense-baseline-replay.mjs" verify-browser > "$scratch/$mode.browser-verification.json"
    done ;;
  node)
    output=${3:-"$scratch/node-focused.json"}
    test ! -e "$output"
    test -s "${SHEET_VERIFICATION:-$scratch/verification.json}"
    set -o noclobber
    node "$anchor/bench/dense-baseline-replay.mjs" time-node "${1:-21}" "${2:-0}" > "$output" ;;
  browser|phase)
    samples=${1:-21}; suffix=${2:-first}
    for mode in "${modes[@]}"; do
      [[ $mode == js ]] && continue
      test -s "$scratch/$mode.browser-verification.json"
      test ! -e "$scratch/$mode.$command-$suffix.json"
    done
    set -o noclobber
    for mode in "${modes[@]}"; do
      [[ $mode == js ]] && continue
      web="$scratch/$mode/web"
      if [[ $command == phase ]]; then
        test -s "$scratch/$mode.phase-dom-verification.json"
        web="$scratch/phase-$mode/web"
        cmp "$web/src/generated/spreadsheet.wasm" "$scratch/$mode/web/src/generated/spreadsheet.wasm"
        cmp "$web/src/generated/spreadsheet.mjs" "$scratch/$mode/web/src/generated/spreadsheet.mjs"
      fi
      cp "$here/browser.mjs" "$web/bench/dense-baseline-browser.mjs"
      node "$web/bench/dense-baseline-browser.mjs" "$command" "$samples" "$mode" > "$scratch/$mode.$command-$suffix.json"
    done ;;
  phase-prepare)
    prior="$here/../../web-research-evaluation/spreadsheet"
    for mode in "${modes[@]}"; do
      [[ $mode == js ]] && continue
      web="$scratch/$mode/web"
      variant="$scratch/phase-$mode/web"
      if [[ -s "$scratch/$mode.phase-dom-verification.json" ]]; then
        cmp "$variant/src/generated/spreadsheet.wasm" "$web/src/generated/spreadsheet.wasm"
        cmp "$variant/src/generated/spreadsheet.mjs" "$web/src/generated/spreadsheet.mjs"
        continue
      fi
      test ! -e "$variant"
      mkdir -p "$variant"
      cp -a "$web"/{src,bench,tests,*.html,package*.json,vite.config.js,node_modules} "$variant/"
      cp "$here/replay.mjs" "$variant/bench/dense-baseline-replay.mjs"
      (cd "$variant" && patch -p1 < "$prior/phase-instrumentation.patch" && node_modules/.bin/vite build) > "$scratch/$mode.phase-build.log" 2>&1
      cmp "$variant/src/generated/spreadsheet.wasm" "$web/src/generated/spreadsheet.wasm"
      cmp "$variant/src/generated/spreadsheet.mjs" "$web/src/generated/spreadsheet.mjs"
      node "$variant/bench/dense-baseline-replay.mjs" verify-browser > "$scratch/$mode.phase-dom-verification.json"
      cmp "$scratch/$mode.browser-verification.json" "$scratch/$mode.phase-dom-verification.json"
    done ;;
  *) exit 2 ;;
esac

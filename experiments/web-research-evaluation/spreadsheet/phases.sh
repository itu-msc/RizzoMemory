#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Usage: phases.sh SCRATCH prepare-verify|time [warm-count] [startup-count]}")
command=${2:?Missing command}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
if [[ $command == time ]]; then
  for mode in published-scan published-ready lean-ready; do
    test ! -e "$scratch/$mode.phase-timings.json" || { echo "Output already exists: $mode.phase-timings.json" >&2; exit 2; }
  done
  set -o noclobber
fi
for mode in published-scan published-ready lean-ready; do
  original="$scratch/$mode/web"
  variant="$scratch/phase-$mode/web"
  case "$command" in
    prepare-verify)
      # Never modify the prepared production directory or rebuild the Wasm.
      rm -f "$scratch/$mode.phase-verification.json" "$scratch/$mode.phase-dom-verification.json"
      mkdir -p "$variant"
      cp -a "$original"/{src,bench,tests,*.html,package*.json,vite.config.js} "$variant/"
      if [[ ! -L "$variant/node_modules" ]]; then cp -a "$original/node_modules" "$variant/"; fi
      cp "$here/replay.mjs" "$variant/bench/research-replay.mjs"
      cp "$here/phase-browser.mjs" "$variant/bench/research-phases.mjs"
      (cd "$variant" && patch -p1 < "$here/phase-instrumentation.patch" && node_modules/.bin/vite build) > "$scratch/$mode.phase-build.log" 2>&1
      cmp "$variant/src/generated/spreadsheet.wasm" "$original/src/generated/spreadsheet.wasm"
      cmp "$variant/src/generated/spreadsheet.mjs" "$original/src/generated/spreadsheet.mjs"
      # Existing independent full DOM verification, then phase schema and publication checks.
      node "$variant/bench/research-replay.mjs" verify-browser > "$scratch/$mode.phase-dom-verification.json"
      cmp "$scratch/$mode.browser-verification.json" "$scratch/$mode.phase-dom-verification.json"
      node "$variant/bench/research-phases.mjs" verify > "$scratch/$mode.phase-verification.json"
      ;;
    time)
      test -s "$scratch/$mode.phase-verification.json"
      test -s "$scratch/$mode.phase-dom-verification.json"
      node "$variant/bench/research-phases.mjs" time "${3:-21}" "${4:-7}" > "$scratch/$mode.phase-timings.json"
      ;;
    *) echo "Unknown command $command" >&2; exit 2;;
  esac
done

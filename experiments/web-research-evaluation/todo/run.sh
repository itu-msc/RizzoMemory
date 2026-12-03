#!/usr/bin/env bash
# Run a single variant and mode. Timing, startup and memory require the serial window.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
label=${1:?baseline or candidate}
mode=${2:?verify, timing, startup, memory or oracle}
shift 2
case "$label" in baseline|candidate) ;; *) exit 2 ;; esac
archive=${ARCHIVE_ROOT:-$(cat "$here/archive-path.txt")}
source "${TOOLCHAIN_ENV:-/tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh}"
export PLAYWRIGHT_BROWSERS_PATH=${PLAYWRIGHT_BROWSERS_PATH:-/tmp/rizzo-web.hFZAnf/playwright}
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=${PLAYWRIGHT_CHROMIUM_EXECUTABLE:-"$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"}
export PLAYWRIGHT_PORT=${PLAYWRIGHT_PORT:-43892}
cd "$archive/$label/web"
if [[ $mode == oracle ]]; then
  exec ./node_modules/.bin/playwright test tests/todo.spec.js --workers=1 --grep-invert 'corrupt local storage' "$@"
fi
cp "$here/replay.mjs" bench/evaluation-todo.mjs
exec node bench/evaluation-todo.mjs --mode "$mode" "$@"

#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared archive}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
for mode in lean-ready integrated-ready integrated-dense; do
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
  cp "$here/../../web-research-evaluation/todo/replay.mjs" "$scratch/$mode/web/bench/evaluation-todo.mjs"
  (cd "$scratch/$mode/web" && node bench/evaluation-todo.mjs --mode verify --counts 500 --renderers dom,react --output "$scratch/$mode.todo-verification.json")
done

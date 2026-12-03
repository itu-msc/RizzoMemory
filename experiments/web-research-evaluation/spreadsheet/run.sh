#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Usage: run.sh SCRATCH verify|node|browser [samples...]}")
command=${2:?Missing command}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
modes=(published-scan published-ready lean-ready)
for mode in "${modes[@]}"; do
  cp "$here/replay.mjs" "$scratch/$mode/web/bench/research-replay.mjs"
done
case "$command" in
  verify)
    node "$scratch/lean-ready/web/bench/research-replay.mjs" verify-node > "$scratch/node-verification.json"
    for mode in "${modes[@]}"; do
      node "$scratch/$mode/web/bench/research-replay.mjs" verify-browser > "$scratch/$mode.browser-verification.json"
      export PLAYWRIGHT_PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
      (cd "$scratch/$mode/web" && node_modules/.bin/playwright test tests/spreadsheet.spec.js --workers=1 --reporter=line) > "$scratch/$mode.playwright.log" 2>&1
    done
    ;;
  node)
    # This command records timings. Run only in the coordinated quiet period.
    test -s "$scratch/node-verification.json"
    output=${5:-"$scratch/node-timings.json"}
    test ! -e "$output" || { echo "Output already exists: $output" >&2; exit 2; }
    set -o noclobber
    node "$scratch/lean-ready/web/bench/research-replay.mjs" time-node "${3:-21}" "${4:-7}" > "$output"
    ;;
  browser)
    # Each mode pairs its own JS and Wasm production pages. Never run modes concurrently.
    warm=${3:-21}; inputs=${4:-21}; profile=${5:-500}
    for count in "$warm" "$inputs" "$profile"; do [[ $count =~ ^[1-9][0-9]*$ ]]; done
    (( warm <= 101 && inputs <= 101 && profile <= 5000 ))
    suffix=${6:-first}
    if [[ $suffix == reverse ]]; then modes=(lean-ready published-ready published-scan); fi
    for mode in "${modes[@]}"; do
      test ! -e "$scratch/$mode.browser-$suffix.json" || { echo "Output already exists: $mode.browser-$suffix.json" >&2; exit 2; }
    done
    for mode in "${modes[@]}"; do
      test -s "$scratch/$mode.browser-verification.json"
      node "$scratch/$mode/web/bench/spreadsheet-browser.mjs" --warm-samples "$warm" \
        --input-samples "$inputs" --profile-ms "$profile" --output "$scratch/$mode.browser-$suffix.json"
    done
    ;;
  *) echo "Unknown command $command" >&2; exit 2 ;;
esac

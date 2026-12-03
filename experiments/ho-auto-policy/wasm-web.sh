#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
root=$PWD
out="$root/experiments/ho-auto-policy"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export REAL_EMCC=$(command -v emcc)
export RIZZOC="$root/_build/default/src/bin/main.exe"
export HO_AUTO_HEADER="$out/ho-auto.h"
export EMCC="$out/wasm-emcc.sh"
export PLAYWRIGHT_BROWSERS_PATH=/tmp/rizzo-web.hFZAnf/playwright
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$PLAYWRIGHT_BROWSERS_PATH/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
export PLAYWRIGHT_PORT=43873
export RZ_HEAP_SCHEDULER=4
unset RIZZO_SCHEDULER RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS
printf '%s  %s\n' b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798 "$RIZZOC" | sha256sum -c
backup=$(mktemp -d)
dirs=(web/.build web/src/generated web/dist web/test-results)
hash_tree() {
    for d in "${dirs[@]}"; do
        if [[ -d $d ]]; then find "$d" -type f -print0 | sort -z | xargs -0 -r sha256sum; fi
    done
}
hash_tree > "$out/wasm-web-original.sha256"
restore() {
    for d in "${dirs[@]}"; do
        if [[ -d "$backup/$d" ]]; then
            rm -rf "$d"
            mv "$backup/$d" "$d"
        elif [[ -f "$backup/$d.absent" ]]; then
            rm -rf "$d"
        fi
    done
    hash_tree > "$out/wasm-web-restored.sha256"
    cmp "$out/wasm-web-original.sha256" "$out/wasm-web-restored.sha256"
    rm -rf "$backup"
}
trap restore EXIT
for d in "${dirs[@]}"; do
    mkdir -p "$backup/$(dirname "$d")"
    if [[ -d $d ]]; then mv "$d" "$backup/$d"; else touch "$backup/$d.absent"; fi
done
{
    git rev-parse HEAD
    sha256sum "$RIZZOC" "$HO_AUTO_HEADER"
    node --version
    "$REAL_EMCC" --version
} > "$out/wasm-web-environment.txt"
status=0
for config in default combined; do
    if [[ $config == combined ]]; then
        export RIZZO_LIST_PERFORMANCE=both RIZZO_PERCEUS=both-stores RIZZO_REUSE_MODE=hybrid RIZZO_TYPED_BACKEND=int
    fi
    for mode in auto 0 1; do
        # One full npm test for each auto / explicit 0 configuration;
        # explicit 1 is a build + scheduler/core check and binary comparison.
        export HO_MODE=$mode
        export HO_LOG="$out/wasm-web-$config-$mode.args"
        : > "$HO_LOG"
        echo "web $config $mode"
        (
            cd web
            if [[ $mode == 1 ]]; then npm run build; else npm test; fi
        ) > "$out/wasm-web-$config-$mode.log" 2>&1 || { status=1; continue; }
        node web/tests/spreadsheet-core.mjs "{\"wasmDirectory\":\"$root/web/src/generated\",\"schedulerMode\":4}" --json > "$out/wasm-web-$config-$mode-scheduler.json" 2>> "$out/wasm-web-$config-$mode.log" || status=1
        sha256sum web/.build/*.c web/src/generated/*.wasm > "$out/wasm-web-$config-$mode.sha256"
    done
    if [[ -f "$out/wasm-web-$config-auto.sha256" && -f "$out/wasm-web-$config-1.sha256" ]]; then
        cmp "$out/wasm-web-$config-auto.sha256" "$out/wasm-web-$config-1.sha256" || status=1
    fi
done
exit "$status"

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
export RZ_HEAP_SCHEDULER=4
unset RIZZO_SCHEDULER RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS
# Preserve the original directories. Use the same relative paths as npm
# because Wasm assertions and generated C can include build paths.
d=$(mktemp -d "$root/web/.ho-backup.XXXXXX")
dirs=(web/.build web/src/generated)
restore() {
    status=$?
    trap - EXIT
    set +e
    failed=0
    for path in "${dirs[@]}"; do
        if [[ -e "$d/$path" || -L "$d/$path" ]]; then
            rm -rf -- "$path" && mv -- "$d/$path" "$path" || failed=1
        elif [[ -f "$d/$path.absent" ]]; then
            rm -rf -- "$path" || failed=1
        fi
    done
    if (( failed )); then
        printf 'Restore incomplete; originals retained at %s\n' "$d" >&2
        exit 1
    fi
    rm -rf -- "$d"
    exit "$status"
}
trap restore EXIT
for path in "${dirs[@]}"; do
    mkdir -p "$d/$(dirname "$path")"
    if [[ -e "$path" || -L "$path" ]]; then
        mv -- "$path" "$d/$path"
    else
        touch "$d/$path.absent"
    fi
done
unset SHEET_BUILD_DIR SHEET_GENERATED_DIR
for cfg in default combined; do
    if [[ $cfg == combined ]]; then
        export RIZZO_LIST_PERFORMANCE=both RIZZO_PERCEUS=both-stores RIZZO_REUSE_MODE=hybrid RIZZO_TYPED_BACKEND=int
    fi
    for mode in auto 0; do
        export HO_MODE=$mode
        export HO_LOG="$out/wasm-web-scheduler-$cfg-$mode.args"
        : > "$HO_LOG"
        bash web/build-spreadsheet.sh
        # Confirm these are the same binaries tested by npm.
        for file in spreadsheet.wasm spreadsheet-counted.wasm; do
            actual=$(sha256sum "web/src/generated/$file" | cut -d' ' -f1)
            expected=$(awk -v path="web/src/generated/$file" '$2==path {print $1}' "$out/wasm-web-$cfg-$mode.sha256")
            [[ $actual == "$expected" ]]
        done
        echo "$cfg $mode"
        node "$out/wasm-web-scheduler.mjs" "$root/web/src/generated"
    done
done

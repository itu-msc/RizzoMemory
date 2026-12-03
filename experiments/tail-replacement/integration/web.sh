#!/usr/bin/env bash
set -euxo pipefail
cd "${1:?isolated archive root}"
export RIZZOC="$PWD/_build/default/src/bin/main.exe"
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off RIZZO_SCALAR_CONTINUATIONS=int
export REAL_EMCC=/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc
export PLAYWRIGHT_CHROMIUM_EXECUTABLE=/tmp/rizzo-web.hFZAnf/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell
export PLAYWRIGHT_PORT=4189
export HO_HEADER="$PWD/experiments/ho-auto-policy/ho-auto.h"
export EMCC="$PWD/lean-emcc"
export BUILD_ARGS="$PWD/web-build.args"
cat > "$EMCC" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
flags=(-include "$HO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT="$TAIL")
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$EMCC"
export RZ_HEAP_SCHEDULER=4
cd web
for tail in 0 1; do
    export TAIL="$tail"
    npm test -- --workers=2
    sha256sum .build/*.c src/generated/*.mjs src/generated/*.wasm > "../web-$tail.sha256"
done

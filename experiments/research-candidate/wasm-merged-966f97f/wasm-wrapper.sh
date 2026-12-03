#!/usr/bin/env bash
set -eo pipefail
out=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$out/../../.." && pwd)
pins=${PINS:-$(cat /tmp/rizzo-research-candidate-build.latest)}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch=$(mktemp -d /tmp/rizzo-wasm-wrapper.XXXXXX)
trap 'rm -rf "$scratch"' EXIT
git -C "$root" archive f782759 | tar -x -C "$scratch"
cp -a "$root/web/node_modules" "$scratch/web/node_modules"
export RIZZOC="$scratch/rizzoc"
printf '#!/usr/bin/env bash\nexec %q --overwrite-stdpath %q "$@"\n' "$pins/966f97f/_build/default/src/bin/main.exe" "$scratch/src/stdlib" > "$RIZZOC"
chmod +x "$RIZZOC"
cd "$scratch/web"
unset RIZZO_SCHEDULER RZ_HEAP_SCHEDULER RZ_HEAP_DESTINATION RZ_HEAP_DEFER_BLOCKS RZ_HEAP_STABLE_TAIL RZ_HEAP_CHANNEL_HEADS RZ_HEAP_DESTINATION_HO RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_TYPED_BACKEND RIZZO_LIST_PERFORMANCE EMCC_CFLAGS EMCC
(
  set -e
  ../experiments/research-candidate/profile-run.sh ready npm run build:wasm
  node tests/wasm-smoke.mjs
  node tests/spreadsheet-core.mjs '{"wasmDirectory":"src/generated","schedulerMode":4,"experimentFlags":11}' --json
  cd ..
  sha256sum web/.build/*.c web/src/generated/*.wasm > "$out/wasm-wrapper.sha256"
  cmp "$out/wasm-wrapper.sha256" "$out/wasm-web-966f97f-hybrid-auto.sha256"
) > "$out/wasm-wrapper.log" 2>&1

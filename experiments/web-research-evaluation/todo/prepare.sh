#!/usr/bin/env bash
# Reuse the recorded compiler pins and build only in isolated archive directories.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
pins=${PINS:-/tmp/rizzo-research-candidate-build.RfXRJI}
toolchain=${TOOLCHAIN_ENV:-/tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh}
emsdk=${EMSDK_ENV:-/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh}
source "$toolchain"
source "$emsdk"
scratch=${1:-$(mktemp -d /tmp/rizzo-todo-evaluation.XXXXXX)}
mkdir -p "$scratch"
scratch=$(realpath "$scratch")
if [[ -n $(find "$scratch" -mindepth 1 -maxdepth 1 -print -quit) ]]; then
  echo "Prepare requires an empty scratch directory" >&2; exit 2
fi
echo "Archives: $scratch"
export REAL_EMCC=$(command -v emcc)
printf '%s  %s\n' \
  b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798 "$pins/966f97f/_build/default/src/bin/main.exe" \
  22bed811a9532246bfcfb71e53b2406cb5c2ab46fe7c1bd49429b037487d2d15 "$pins/c299016/_build/default/src/bin/main.exe" | sha256sum -c -
# The pinned merged compiler inputs are identical to the candidate's inputs.
git -C "$repo" diff --exit-code 966f97f 7f8980f -- dune-project rizzoc.opam src
git -C "$repo" diff --exit-code c299016 7f8980f -- web/todo.html web/todo.rizz web/todo-host.c web/src/todo.js web/src/todo-model.js web/src/todo-dom.js web/src/todo-react.js web/src/todo.css web/bench/todo.mjs web/tests/todo.spec.js web/package-lock.json web/build-wasm.sh
export HO_HEADER="$scratch/ho-auto.h"
git -C "$repo" show 7f8980f:experiments/ho-auto-policy/ho-auto.h > "$HO_HEADER"
cat > "$scratch/rizzoc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@" >> "$ARGS"
printf '\n' >> "$ARGS"
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
cat > "$scratch/emcc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
flags=()
if [[ $PROFILE == lean-ready ]]; then
  flags=(-include "$HO_HEADER" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0)
fi
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$ARGS"
printf '\n' >> "$ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
WRAP
chmod +x "$scratch/"{emcc,rizzoc}
export EMCC="$scratch/emcc" RIZZOC="$scratch/rizzoc"
{
  printf 'archive root: %s\n' "$scratch"
  node --version
  "$REAL_EMCC" --version
  sha256sum "$HO_HEADER"
  git -C "$repo" rev-parse 7f8980f c299016 966f97f
  sha256sum "$pins"/{966f97f,c299016}/_build/default/src/bin/main.exe
} > "$scratch/build-environment.txt"
for label in baseline candidate; do
  if [[ $label == baseline ]]; then
    rev=c299016
    pinrev=c299016
    export PROFILE=default
  else
    rev=7f8980f
    pinrev=966f97f
    export PROFILE=lean-ready
  fi
  export ARCHIVE="$scratch/$label"
  export PIN="$pins/$pinrev/_build/default/src/bin/main.exe"
  export ARGS="$scratch/$label-build.args"
  mkdir "$ARCHIVE"
  git -C "$repo" archive "$rev" | tar -x -C "$ARCHIVE"
  # Use the common candidate frontend, host and Rizzo todo source in both builds.
  git -C "$repo" archive 7f8980f web | tar -x -C "$ARCHIVE"
  ln -s "$repo/web/node_modules" "$ARCHIVE/web/node_modules"
  : > "$ARGS"
  # Clear all experiment environment variables so baseline uses its actual defaults.
  for var in $(compgen -e | grep -E '^(RIZZO_|RZ_HEAP_|EMCC_CFLAGS$)' || true); do unset "$var"; done
  if [[ $PROFILE == lean-ready ]]; then
    export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
    export RZ_HEAP_SCHEDULER=4
  fi
  {
    printf 'revision=%s\nprofile=%s\n' "$(git -C "$repo" rev-parse "$rev")" "$PROFILE"
    env | grep -E '^(RIZZO_|RZ_HEAP_)' | sort || true
  } >> "$ARGS"
  cd "$ARCHIVE"
  mkdir -p web/.build web/src/generated
  # Exact todo-specific invocations in web/build-wasm.sh.
  "$RIZZOC" -o web/.build/todo web/todo.rizz
  "$EMCC" -O2 --no-entry -I src/runtime -I web/.build web/todo-host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
    -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -sEXPORTED_FUNCTIONS=_todo_start,_todo_dispose,_todo_live_signals,_todo_input,_todo_step,_todo_summary,_todo_change_data,_todo_snapshot,_todo_snapshot_data \
    -o web/src/generated/todo.mjs
  # A memory-only accessor, absent in normal and timed pages. No action-path change.
  python3 - <<'PY'
from pathlib import Path
p = Path("web/src/todo.js")
s = p.read_text()
needle = "  model = createTodoModel(wasm, {"
assert s.count(needle) == 1
p.write_text(s.replace(needle, '''  if (params.get("memory") === "1") {
    Object.defineProperty(window, "todoWasmCapacityBytes", {
      value: () => wasm.HEAPU8.buffer.byteLength,
    });
  }
''' + needle))
PY
  # Build the common todo entry only. The production Vite settings otherwise match the app.
  cat > web/vite.todo-evaluation.config.js <<'VITE'
import { fileURLToPath } from "node:url";
import { defineConfig } from "vite";
export default defineConfig({
  build: { rolldownOptions: { input: { todo: fileURLToPath(new URL("./todo.html", import.meta.url)) } } },
});
VITE
  cd web
  ./node_modules/.bin/vite build --config vite.todo-evaluation.config.js
  {
    sha256sum todo.html todo.rizz todo-host.c src/todo*.js src/todo.css bench/todo.mjs tests/todo.spec.js package-lock.json vite.todo-evaluation.config.js
    sha256sum .build/todo.c src/generated/todo.{mjs,wasm}
    find dist -type f -print0 | sort -z | xargs -0 sha256sum
  } > "$scratch/$label-build.sha256"
  # Keep the existing bench unchanged and copy the focused derivative for replay.
  cp "$here/replay.mjs" bench/evaluation-todo.mjs
  sed -i 's/url: baseURL,/url: baseURL + "\/todo.html",/' playwright.config.js
done
printf '%s\n' "$scratch" > "$scratch/archive-path.txt"

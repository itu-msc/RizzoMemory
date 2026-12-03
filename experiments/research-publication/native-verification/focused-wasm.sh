#!/usr/bin/env bash
set -uo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
root="$scratch/07cd286"
pin="$root/_build/default/src/bin/main.exe"
export ORIGINAL_REPO="$repo"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
export EM_CACHE="$scratch/emscripten-cache"
mkdir -p "$EM_CACHE"
cp -a --reflink=auto "$EMSDK/upstream/emscripten/cache/." "$EM_CACHE/"
for fixture in continuation-allocation/regression scalar-continuations/automatic-regression tail-replacement/regression; do
    label=${fixture%%/*}
    python3 - "$root/experiments/$fixture" <<'PY'
import sys
from pathlib import Path
d=Path(sys.argv[1])
s=(d/"run-publication-native.py").read_text()
s=s.replace('("native",)', '("wasm",)').replace('(("cc", args.cc),)', '(("cc", args.cc), ("emcc", args.emcc), ("node", args.node))')
(d/"run-publication-wasm.py").write_text(s)
PY
    python3 "$root/experiments/$fixture/run-publication-wasm.py" --compiler "$pin" --evidence "$out/$label-wasm" > "$out/$label-wasm.log" 2>&1
    echo "$?" > "$out/$label-wasm.exit"
done

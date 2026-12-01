#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."

build_dir=web/.build
generated_dir=web/src/generated
mkdir -p "$build_dir" "$generated_dir"

if [[ -n ${RIZZOC:-} ]]; then
    "$RIZZOC" -o "$build_dir/model" web/model.rizz
else
    opam exec -- dune exec --disable-promotion rizzoc -- -o "$build_dir/model" web/model.rizz
fi

# The generated list reverse uses one C stack frame per cons node.
"${EMCC:-emcc}" -O2 --no-entry \
    -I src/runtime -I "$build_dir" web/host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
    -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -sEXPORTED_FUNCTIONS=_web_start,_web_step,_web_total,_web_doubled,_web_list_step,_web_list_snapshot,_web_list_snapshot_data,_web_heap_size,_web_dispose \
    -o "$generated_dir/rizzo.mjs"

#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."

build_dir=web/.build
generated_dir=web/src/generated
mkdir -p "$build_dir" "$generated_dir"

compile_rizzo() {
    if [[ -n ${RIZZOC:-} ]]; then
        "$RIZZOC" -o "$build_dir/$1" "web/$1.rizz"
    else
        opam exec -- dune exec --disable-promotion rizzoc -- -o "$build_dir/$1" "web/$1.rizz"
    fi
}

compile_rizzo model
compile_rizzo nested
compile_rizzo todo

# The generated list reverse uses one C stack frame per cons node.
"${EMCC:-emcc}" -O2 --no-entry \
    -I src/runtime -I "$build_dir" web/host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
    -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -sEXPORTED_FUNCTIONS=_web_start,_web_step,_web_total,_web_doubled,_web_list_step,_web_list_snapshot,_web_list_snapshot_data,_web_heap_size,_web_dispose \
    -o "$generated_dir/rizzo.mjs"

"${EMCC:-emcc}" -O2 --no-entry \
    -I src/runtime -I "$build_dir" web/nested-host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web \
    -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_FUNCTIONS=_nested_start,_nested_dispose,_nested_parent,_nested_toggle_children,_nested_row,_nested_edit,_nested_toggle,_nested_live_signals \
    -o "$generated_dir/nested.mjs"

"${EMCC:-emcc}" -O2 --no-entry \
    -I src/runtime -I "$build_dir" web/todo-host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web \
    -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -sEXPORTED_FUNCTIONS=_todo_start,_todo_dispose,_todo_live_signals,_todo_input,_todo_step,_todo_summary,_todo_change_data,_todo_snapshot,_todo_snapshot_data \
    -o "$generated_dir/todo.mjs"

bash web/build-spreadsheet.sh

#!/usr/bin/env bash
set -euo pipefail

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."

build_dir=${SHEET_BUILD_DIR:-web/.build}
generated_dir=${SHEET_GENERATED_DIR:-web/src/generated}
exports=_sheet_start,_sheet_tx_data,_sheet_apply,_sheet_collect,_sheet_dispose,_sheet_stats_data
scheduler_flags=()
counted_exports=$exports,_sheet_watch,_sheet_trace_data,_sheet_trace_count
if [[ -n ${RZ_HEAP_SCHEDULER:-} ]]; then
    case $RZ_HEAP_SCHEDULER in
        0|1|2) ;;
        *) echo 'RZ_HEAP_SCHEDULER must be 0, 1, or 2' >&2; exit 1 ;;
    esac
    scheduler_flags=(-DRZ_HEAP_SCHEDULER="$RZ_HEAP_SCHEDULER" -DSHEET_SCHEDULER_BUILD)
    exports+=,_sheet_scheduler_mode
    counted_exports+=,_sheet_scheduler_mode,_sheet_scheduler_stats_data
fi
mkdir -p "$build_dir" "$generated_dir"

if [[ -n ${RIZZOC:-} ]]; then
    "$RIZZOC" -o "$build_dir/spreadsheet" web/spreadsheet.rizz
else
    opam exec -- dune exec --disable-promotion rizzoc -- -o "$build_dir/spreadsheet" web/spreadsheet.rizz
fi

# Mark the generated formula bodies so counted runs measure actual calls, including
# initial evaluation. Check each definition in case the compiler's C layout changes.
awk '
    BEGIN {
        counter["rizz_sheet_left_value"] = "COUNT_L"
        counter["rizz_sheet_right_value"] = "COUNT_R"
        counter["rizz_sheet_diamond_value"] = "COUNT_J"
        counter["rizz_sheet_selected_value"] = "COUNT_S"
        counter["rizz_sheet_dependent_value"] = "COUNT_D"
        counter["rizz_sheet_child_value"] = "COUNT_C"
    }
    { print }
    /^rz_box_t rizz_sheet_[a-z_]+_value[(].*[)] *[{]$/ {
        split($2, signature, "[(]")
        name = signature[1]
        if (name in counter) {
            print "    ++formulas[" counter[name] "];"
            seen[name]++
        }
    }
    END {
        for (name in counter) {
            if (seen[name] != 1) {
                print "Could not uniquely locate formula body " name > "/dev/stderr"
                failed = 1
            }
        }
        exit failed
    }
' "$build_dir/spreadsheet.c" > "$build_dir/spreadsheet-counted.c"

build_wasm() {
    local name=$1 export_list=$2
    shift 2
    "${EMCC:-emcc}" -O2 --no-entry "${scheduler_flags[@]}" "$@" \
        -I src/runtime -I "$build_dir" web/spreadsheet-host.c \
        -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web \
        -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
        -sEXPORTED_RUNTIME_METHODS=HEAP32,HEAPU8 \
        -sEXPORTED_FUNCTIONS="$export_list" \
        -o "$generated_dir/$name.mjs"
}

build_wasm spreadsheet "$exports"
build_wasm spreadsheet-counted "$counted_exports" -DSHEET_INSTRUMENT

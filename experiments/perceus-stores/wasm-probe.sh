#!/usr/bin/env bash
# Reproduce the instrumented direct list-reversal Wasm probe.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
here="$PWD/experiments/perceus-stores"
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
cp -r src/runtime "$tmp/runtime"
python3 - "$tmp" <<'PY'
from pathlib import Path
import sys

tmp = Path(sys.argv[1])
p = tmp / "runtime/core.h"
s = p.read_text()
marker = "static inline rz_object_t* rz_reuse_object_preserving(rz_object_t* obj, int16_t tag, int16_t num_fields, uint64_t mask, rz_box_t* args) {"
assert s.count(marker) == 1
s = s.replace(marker, "static uint32_t preserving_attempts, preserving_hits;\n" + marker + "\n    ++preserving_attempts;")
marker = "if ((mask & ~all) != 0)\n        return rz_reuse_object(obj, tag, num_fields, args);"
assert s.count(marker) == 1
s = s.replace(marker, marker + "\n    ++preserving_hits;")
p.write_text(s)
here = Path("experiments/perceus-stores")
(tmp/"host.c").write_text("#include <assert.h>\n" + Path("web/host.c").read_text() + (here/"wasm-probe-host.inc").read_text())
(tmp/"smoke.mjs").write_text(Path("web/tests/wasm-smoke.mjs").read_text() + (here/"wasm-probe-smoke.inc").read_text())
PY
exports=_web_start,_web_step,_web_total,_web_doubled,_web_list_step,_web_list_snapshot,_web_list_snapshot_data,_web_heap_size,_web_dispose,_web_preserving_attempts,_web_preserving_hits,_web_probe_reverse
for reuse in eager drop-guided; do
    mkdir "$tmp/$reuse"
    opam exec -- dune exec --disable-promotion rizzoc -- \
        --overwrite-stdpath src/stdlib --reuse-mode "$reuse" --perceus both-stores \
        -o "$tmp/$reuse/model" web/model.rizz
    grep -q 'rz_reuse_object_preserving(' "$tmp/$reuse/model.c"
    flags=()
    if [[ $reuse == drop-guided ]]; then
        flags=(-DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1)
    fi
    "${EMCC:-emcc}" -O2 --no-entry "${flags[@]}" -I "$tmp/runtime" -I "$tmp/$reuse" "$tmp/host.c" \
        -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
        -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
        -sEXPORTED_RUNTIME_METHODS=HEAPU8 -sEXPORTED_FUNCTIONS="$exports" \
        -o "$tmp/$reuse/model.mjs"
    node "$tmp/smoke.mjs" "$tmp/$reuse/model.mjs"
done

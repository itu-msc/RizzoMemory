#!/usr/bin/env bash
set -eo pipefail
here=$(cd "$(dirname "$0")" && pwd)
runroot=$(realpath "${FRONT_ORDER_OUTPUT:?Set FRONT_ORDER_OUTPUT to a fresh experiment directory}")
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=${1:?Supply a fresh baseline scratch directory}
baseline="$scratch/lean-ready"
candidate="$scratch/lean-ready-front-order"
test -d "$runroot" && test -z "$(ls -A "$runroot")"
test ! -e "$candidate"
test ! -e "$runroot/artifacts/runtime"
mkdir -p "$runroot/artifacts"
(cd "$baseline/web" && sha256sum -c "$scratch/lean-ready.sha256") > "$runroot/artifacts/prior-check.log"
cp -a "$baseline/src/runtime" "$runroot/artifacts/runtime"
python3 - "$runroot/artifacts/runtime/heap_index.h" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1]); s=p.read_text()
old='''    bool checked_watch = false;
    for (rz_heap_edge_t *edge = source->dependents;'''
new='''    bool checked_watch = false;
#if RZ_HEAP_SCHEDULER == 4
    bool source_first = source->prev == &rz_heap_head;
#endif
    for (rz_heap_edge_t *edge = source->dependents;'''
assert s.count(old)==1
s=s.replace(old,new)
old='if (!rz_heap_block_before(source, edge->owner))'
assert s.count(old)==1
s=s.replace(old,'if (source_first ? source == edge->owner : !rz_heap_block_before(source, edge->owner))')
p.write_text(s)
PY
diff -u --label a/src/runtime/heap_index.h --label b/src/runtime/heap_index.h "$baseline/src/runtime/heap_index.h" "$runroot/artifacts/runtime/heap_index.h" > "$runroot/front-order.patch" || test "$?" -eq 1
cp -a "$baseline" "$candidate"
# The candidate build reads the only edited runtime copy, in this experiment.
mv "$candidate/src/runtime" "$runroot/artifacts/unmodified-copy"
ln -s "$runroot/artifacts/runtime" "$candidate/src/runtime"
printf '[4,11]\n' > "$candidate/mode.json"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
# Repeat the baseline's exact spreadsheet emcc commands on its emitted C.
grep 'emcc .*web/spreadsheet-host.c ' "$scratch/lean-ready.args" > "$scratch/lean-ready-front-order.args"
test "$(wc -l < "$scratch/lean-ready-front-order.args")" -eq 2
(
  cd "$candidate"
  bash "$scratch/lean-ready-front-order.args"
  cd web
  node_modules/.bin/vite build
) > "$scratch/lean-ready-front-order.build.log" 2>&1
(cd "$candidate/web" && find .build src/generated dist -type f -print0 | sort -z | xargs -0 sha256sum) > "$scratch/lean-ready-front-order.sha256"
for file in web/.build/spreadsheet.c web/.build/spreadsheet-counted.c web/spreadsheet-host.c web/spreadsheet.rizz; do
  cmp "$baseline/$file" "$candidate/$file"
done
diff -r "$baseline/web/src/spreadsheet" "$candidate/web/src/spreadsheet"
sha256sum "$baseline/web/.build/spreadsheet"{,-counted}.c "$candidate/web/.build/spreadsheet"{,-counted}.c "$runroot/artifacts/runtime/heap_index.h" > "$runroot/source-hashes.txt"
printf '%s\n' "$scratch" > "$runroot/scratch-path.txt"

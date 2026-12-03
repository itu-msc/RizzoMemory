#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
runroot=$(realpath "${FRONT_ORDER_OUTPUT:?Set FRONT_ORDER_OUTPUT to a fresh experiment directory}")
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(cat "$runroot/scratch-path.txt")
baseline="$scratch/lean-ready"
runtime="$runroot/artifacts/runtime"
out="$runroot/artifacts/native"
mkdir "$out"
# Derive the exact counter layout from the prepared runtime.
python3 - "$runtime" > "$out/driver.c" <<'PY'
import re,sys
from pathlib import Path
heap=(Path(sys.argv[1])/'heap.h').read_text()
body=re.search(r'static struct\s*\{(.*?)\}\s*rz_heap_stats;',heap,re.S)[1]
fields=[f.strip() for group in re.findall(r'uint64_t ([^;]+);',body) for f in group.split(',')]
print('#include <inttypes.h>\n#include "spreadsheet-host.c"')
print('static unsigned first_global_events;\nstatic void stats_json(void) {')
print('fprintf(stderr,"{\\"nodes\\":%zu,\\"first_global_events\\":%u", rz_heap_size,first_global_events);')
print('#ifdef SHEET_INSTRUMENT')
for f in fields: print(f'fprintf(stderr,",\\"{f}\\":%" PRIu64,rz_heap_stats.{f});')
print('fprintf(stderr,",\\"visits\\":%" PRIu64 ",\\"dense_formulas\\":%" PRIu64,scanned_nodes,formulas[COUNT_D]);\n#endif\nfputs("}",stderr);}')
print(r'''int main(void) {
 int rows; if(scanf("%d",&rows)!=1 || !sheet_start(rows)) return 1;
 fprintf(stderr,"{\"initial\":"); stats_json();
 int code,row,value;
 while(scanf("%d %d %d",&code,&row,&value)==3) {
  if(code==SET_GLOBAL && rz_heap_head.next==as_signal(global_input)) ++first_global_events;
  actions[0][0]=code; actions[0][1]=row; actions[0][2]=value;
  int32_t n=sheet_apply(1); if(n<0) return 2;
  int32_t *cells=sheet_collect(0,rows);
  if(fwrite(&n,sizeof(n),1,stdout)!=1 ||
     fwrite(cells,sizeof(*cells),rows*COLUMN_COUNT,stdout)!=(size_t)(rows*COLUMN_COUNT)) return 3;
 }
 fprintf(stderr,",\"final\":"); stats_json(); sheet_dispose();
 fprintf(stderr,",\"disposed\":"); stats_json(); fputs("}\n",stderr);
 return 0;
}''')
PY
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
lean=(-include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 -DSHEET_SCHEDULER_BUILD)
for variant in baseline front; do
  inc="$baseline/src/runtime"
  [[ $variant == front ]] && inc="$runtime"
  for build in prod counted sanitized-prod sanitized-counted; do
    flags=(-O2)
    [[ $build == *counted ]] && flags+=(-DSHEET_INSTRUMENT)
    if [[ $build == sanitized* ]]; then
      flags+=(-g -O1 -fno-pie -no-pie -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=all)
    fi
    cc -std=gnu11 "${flags[@]}" "${lean[@]}" -I "$inc" -I "$baseline/web" -I "$baseline/web/.build" "$out/driver.c" -o "$out/$variant-$build" -lm
  done
done
sha256sum "$out"/{baseline,front}-* > "$runroot/native-binaries.sha256"
ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1 node "$here/native-test.mjs" "$scratch" "$out" > "$runroot/native-results.json"

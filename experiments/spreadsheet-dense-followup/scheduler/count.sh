#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
archive=${1:-/tmp/rizzo-sheet-web-research.h3f5rt}
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
build() {
 local name=$1 mode=$2; shift 2
 local base="$archive/$mode"
 # Generate a native standalone count driver around the exact prepared counted C.
 python3 - "$base" > "$scratch/driver.c" <<'PY'
import re,sys
from pathlib import Path
base=Path(sys.argv[1]); heap=(base/'src/runtime/heap.h').read_text()
body=re.search(r'static struct\s*\{(.*?)\}\s*rz_heap_stats;',heap,re.S)[1]
fields=[f.strip() for group in re.findall(r'uint64_t ([^;]+);',body) for f in group.split(',')]
print('#include <inttypes.h>\n#define RZ_HEAP_STATS 1\n#define SHEET_INSTRUMENT 1\n#include "spreadsheet-host.c"')
print('static unsigned first_global_events;\nstatic void stats_json(void) {')
print('printf("{\\\"nodes\\\":%zu,\\\"first_global_events\\\":%u", rz_heap_size,first_global_events);')
for f in fields: print(f'printf(",\\\"{f}\\\":%" PRIu64,rz_heap_stats.{f});')
print('printf(",\\\"visits\\\":%" PRIu64 ",\\\"dense_formulas\\\":%" PRIu64 "}",scanned_nodes,formulas[COUNT_D]);}')
print('''int main(void) {
 int rows; if(scanf("%d",&rows)!=1 || !sheet_start(rows)) return 1;
 printf("{\\"initial\\":"); stats_json(); printf(",\\"events\\":[");
 int code,row,value,comma=0;
 while(scanf("%d %d %d",&code,&row,&value)==3) {
  if(code==SET_GLOBAL && rz_heap_head.next==as_signal(global_input)) ++first_global_events;
  actions[0][0]=code; actions[0][1]=row; actions[0][2]=value;
  int n=sheet_apply(1); if(n<0) return 2;
  int32_t *cells=sheet_collect(0,rows); uint32_t h=2166136261u;
  for(int i=0;i<rows*COLUMN_COUNT;i++) h=(h^(uint32_t)cells[i])*16777619u;
  printf("%s[%d,%" PRIu32 "]",comma?",":"",n,h); comma=1;
 }
 printf("],\\"final\\":"); stats_json(); sheet_dispose();
 printf(",\\"disposed\\":"); stats_json(); puts("}");
 return 0;
}''')
PY
 cc -std=gnu11 -O0 "$@" -I "$base/src/runtime" -I "$base/web" -I "$base/web/.build" "$scratch/driver.c" -o "$scratch/$name" -lm
 bins+=("$scratch/$name")
}
bins=()
lean=(-include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0)
build published-scan published-scan
build published-ready published-ready -DRZ_HEAP_SCHEDULER=4
build candidate-scan lean-ready "${lean[@]}" -DRZ_HEAP_SCHEDULER=0
build candidate-delta lean-ready "${lean[@]}" -DRZ_HEAP_SCHEDULER=3
build candidate-ready-base lean-ready -DRZ_HEAP_SCHEDULER=4
build lean-ready lean-ready "${lean[@]}" -DRZ_HEAP_SCHEDULER=4
build lean-ready-no-stable lean-ready "${lean[@]}" -URZ_HEAP_STABLE_TAIL -DRZ_HEAP_STABLE_TAIL=0 -DRZ_HEAP_SCHEDULER=4
# Count-only first-signal shortcut in a disposable copy, never the active runtime.
cp -a "$archive/lean-ready/src/runtime" "$scratch/front-runtime"
python3 - "$scratch/front-runtime/heap_index.h" <<'PY2'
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
PY2
build lean-ready-front-order lean-ready -I "$scratch/front-runtime" "${lean[@]}" -DRZ_HEAP_SCHEDULER=4
node "$here/count.mjs" "$archive" "${bins[@]}"

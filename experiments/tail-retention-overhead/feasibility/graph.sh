#!/usr/bin/env bash
# The same ordinary workbook identity and equality controls as the prior experiment.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Verified scratch}")
prior="$repo/experiments/tail-replacement/automatic"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
python3 - "$prior" "$s" <<'PY'
from pathlib import Path
import sys
p,s=map(Path,sys.argv[1:])
g=(p/'graph.c').read_text()
old='        assert(rz_tail_replacement_formula(thunk->fun) == rizz_sheet_dependent_value);'
assert g.count(old)==1
g=g.replace(old,'''#if RZ_SHARED_ROOT_INSPECTION
        rz_fun *formula = NULL;
        assert(rz_shared_root_target(thunk->fun, &formula) == rizz_map_SCALAR_CONTINUATION0);
        assert(formula == rizz_sheet_dependent_value);
#else
'''+old+'\n#endif')
(s/'graph.c').write_text(g)
g=(p/'shared-global.mjs').read_text().replace("'product-ready'","'ready-f1-a'",1)
old="['product-ready','product-scan','ready-f1-t0','ready-f1-t1','scan-f1-t0','scan-f1-t1','ready-f0-t0','ready-f0-t1']"
assert g.count(old)==1
g=g.replace(old,"(await readFile(join(root,'modes.txt'),'utf8')).trim().split(/\\s+/)")
(s/'shared-global.mjs').write_text(g)
PY
for m in ready-f1-a ready-f1-b ready-f0-a scan-f1-a scan-f1-b; do
  scheduler=4; defer=1; stable=2; fusion=1
  [[ $m != scan-* ]] || { scheduler=0; defer=0; stable=0; }
  [[ $m != *-f0-* ]] || fusion=0
  a="$s/$m"
  cc -std=gnu11 -O2 -include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER=$scheduler -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion -DRZ_HEAP_TAIL_REPLACEMENT=1 -DSHEET_SCHEDULER_BUILD -DSHEET_INSTRUMENT -I "$a/web" -I "$a/src/runtime" -I "$a/web/.build" "$s/graph.c" -o "$s/graph-$m" -lm
  "$s/graph-$m" > "$s/graph-$m.log"
done
node "$s/shared-global.mjs" "$s" > "$s/shared-global-node.json"
for mode in $(cat "$s/modes.txt"); do
  for kind in production counted; do
    for rows in 128 1280; do
      "$s/native/$mode/$kind" verify < "$s/fixtures/$rows-global-equality.bin" | python3 -c 'import json,sys; r=json.load(sys.stdin); assert r["disposed"]; print(json.dumps(dict(mode=sys.argv[1],kind=sys.argv[2],rows=int(sys.argv[3]),result=r)))' "$mode" "$kind" "$rows"
    done
  done
done > "$s/shared-global-native.jsonl"

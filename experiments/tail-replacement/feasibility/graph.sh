#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Prepared scratch}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for m in automatic-off replacement-off scan-automatic-off scan-replacement-off; do
  scheduler=4; defer=1; stable=2; replacement=0
  [[ $m != scan-* ]] || { scheduler=0; defer=0; stable=0; }
  [[ $m != *replacement* ]] || replacement=1
  a="$s/$m"
  cc -std=gnu11 -O2 -include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER=$scheduler -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=$replacement -DSHEET_SCHEDULER_BUILD -DSHEET_INSTRUMENT -I "$a/web" -I "$a/src/runtime" -I "$a/web/.build" "$here/graph.c" -o "$s/graph-$m" -lm
  "$s/graph-$m" > "$s/graph-$m.log"
done
node "$here/shared-global.mjs" "$s" > "$s/shared-global-node.json"
for mode in original-off automatic-off replacement-off scan-original-off scan-automatic-off scan-replacement-off; do
  for kind in production counted; do
    for rows in 128 1280; do
      "$s/native/$mode/$kind" verify < "$s/fixtures/$rows-global-equality.bin" | python3 -c 'import json,sys; r=json.load(sys.stdin); assert r["disposed"]; print(json.dumps(dict(mode=sys.argv[1],kind=sys.argv[2],rows=int(sys.argv[3]),result=r)))' "$mode" "$kind" "$rows"
    done
  done
done > "$s/shared-global-native.jsonl"

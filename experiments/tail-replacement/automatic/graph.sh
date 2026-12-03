#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Prepared scratch}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for m in ready-f1-t0 ready-f1-t1 scan-f1-t0 scan-f1-t1 ready-f0-t0 ready-f0-t1; do
  scheduler=4; defer=1; stable=2; tail=0; fusion=0
  [[ $m != scan-* ]] || { scheduler=0; defer=0; stable=0; }
  [[ $m != *-t1 ]] || tail=1
  [[ $m != *-f1-* ]] || fusion=1
  a="$s/$m"
  cc -std=gnu11 -O2 -include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER=$scheduler -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion -DRZ_HEAP_TAIL_REPLACEMENT=$tail -DSHEET_SCHEDULER_BUILD -DSHEET_INSTRUMENT -I "$a/web" -I "$a/src/runtime" -I "$a/web/.build" "$here/graph.c" -o "$s/graph-$m" -lm
  "$s/graph-$m" > "$s/graph-$m.log"
done
node "$here/shared-global.mjs" "$s" > "$s/shared-global-node.json"
for mode in $(cat "$s/modes.txt"); do
  for kind in production counted; do
    for rows in 128 1280; do
      "$s/native/$mode/$kind" verify < "$s/fixtures/$rows-global-equality.bin" | python3 -c 'import json,sys; r=json.load(sys.stdin); assert r["disposed"]; print(json.dumps(dict(mode=sys.argv[1],kind=sys.argv[2],rows=int(sys.argv[3]),result=r)))' "$mode" "$kind" "$rows"
    done
  done
done > "$s/shared-global-native.jsonl"

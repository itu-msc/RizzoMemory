#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Scratch}")
p=/tmp/rizzo-tail-overhead.agnsXw
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 "$here/graph.py" "$p/graph.c" "$s/graph.c"
sed "s/'ready-f1-a'/'ready-f1-b'/" "$p/shared-global.mjs" > "$s/shared-global.mjs"
for m in $(cat "$s/modes.txt") candidate-f1-direct auto-f1-direct; do
  a="$s/$m"; scheduler=4; defer=1; stable=2; direct=0
  [[ $m != *-direct ]] || direct=1
  case "$m" in
    scan-*) scheduler=0; defer=0; stable=0;;
    delta-*) scheduler=3; defer=0; stable=2;;
    candidate-*) scheduler=1; defer=0; stable=0; a="$s/ready-f1-direct";;
    auto-*) scheduler=2; defer=0; stable=0; a="$s/ready-f1-direct";;
  esac
  flags=(-std=gnu11 -O2 -include "$repo/experiments/ho-auto-policy/ho-auto.h" -DRZ_HEAP_SCHEDULER=$scheduler -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=$defer -DRZ_HEAP_STABLE_TAIL=$stable -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=1 -DRZ_TEST_DIRECT=$direct -DSHEET_SCHEDULER_BUILD -DSHEET_INSTRUMENT -I "$a/web" -I "$a/src/runtime" -I "$a/web/.build")
  cc "${flags[@]}" "$s/graph.c" -o "$s/graph-$m" -lm
  "$s/graph-$m" > "$s/graph-$m.log"
  if [[ $scheduler != 1 && $scheduler != 2 ]]; then
    emcc "${flags[@]}" "$s/graph.c" -sENVIRONMENT=node -sALLOW_MEMORY_GROWTH=1 -o "$s/graph-$m.mjs"
    node --input-type=module -e 'const {default:create}=await import(process.argv[1]); await create()' "$s/graph-$m.mjs" > "$s/graph-$m.wasm.log"
  fi
done
node "$s/shared-global.mjs" "$s" > "$s/shared-global-node.json"
for mode in $(cat "$s/modes.txt"); do
  for kind in production counted; do
    for rows in 128 1280; do
      "$s/native/$mode/$kind" verify < "$s/fixtures/$rows-global-equality.bin" | python3 -c 'import json,sys; r=json.load(sys.stdin); assert r["disposed"]; print(json.dumps(dict(mode=sys.argv[1],kind=sys.argv[2],rows=int(sys.argv[3]),result=r)))' "$mode" "$kind" "$rows"
    done
  done
done > "$s/shared-global-native.jsonl"

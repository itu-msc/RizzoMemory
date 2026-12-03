#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared scratch}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
node "$here/shared-global.mjs" "$scratch" > "$scratch/shared-global-node.json"
for mode in original-off original-int automatic-off automatic-int; do
  for kind in production counted; do
    for rows in 128 1280; do
      "$scratch/native/$mode/$kind" verify < "$scratch/fixtures/$rows-global-equality.bin" | python3 -c 'import json,sys; r=json.load(sys.stdin); assert r["disposed"]; print(json.dumps(dict(mode=sys.argv[1],kind=sys.argv[2],rows=int(sys.argv[3]),result=r)))' "$mode" "$kind" "$rows"
    done
  done
done > "$scratch/shared-global-native.jsonl"

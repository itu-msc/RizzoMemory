#!/usr/bin/env bash
set -eo pipefail
here=$(cd "$(dirname "$0")" && pwd)
runroot=$(realpath "${FRONT_ORDER_OUTPUT:?Set FRONT_ORDER_OUTPUT to a fresh experiment directory}")
scratch=$(cat "$runroot/scratch-path.txt")
out="$runroot/artifacts/wasm-counts"
mkdir "$out"
mkdir "$out"/{baseline,front}
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
for variant in baseline front; do
  mode=lean-ready
  [[ $variant == front ]] && mode=lean-ready-front-order
  # The prior counted command is unchanged except the existing extra counter exports.
  python3 - "$scratch/$mode.args" "$out/$variant/spreadsheet-counted.mjs" <<'PY' > "$out/$variant.args"
import shlex,sys
from pathlib import Path
line=next(l for l in Path(sys.argv[1]).read_text().splitlines() if 'emcc ' in l and '-DSHEET_INSTRUMENT' in l)
args=shlex.split(line)
i=next(i for i,a in enumerate(args) if a.startswith('-sEXPORTED_FUNCTIONS='))
args[i]+=',_sheet_clock_delta_stats_data,_sheet_ready_block_stats_data'
args[args.index('-o')+1]=sys.argv[2]
args.extend(['-DSHEET_CLOCK_DELTA_STATS','-DSHEET_READY_BLOCK_STATS'])
print(shlex.join(args))
PY
  (cd "$scratch/$mode" && bash "$out/$variant.args")
done
sha256sum "$out"/{baseline,front}/spreadsheet-counted.{mjs,wasm} > "$runroot/wasm-counted.sha256"
node "$here/wasm-counts.mjs" "$scratch" "$out" > "$runroot/wasm-counts.json"

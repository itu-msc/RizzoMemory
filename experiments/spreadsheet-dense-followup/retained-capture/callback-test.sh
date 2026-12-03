#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?scratch}")
out="$scratch/callback-tests"
mkdir "$out"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
base="$scratch/lean-scan-retained-capture"
compiler=/tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe
reg="$repo/experiments/list-performance"
"$compiler" --list-performance both --perceus off --reuse-mode hybrid --typed-backend off \
    --overwrite-stdpath "$base/src/stdlib" "$reg/compiler-regression.rizz" -o "$out/model"
# The existing test main is used as a renamed helper, so make its return explicit.
sed -e 's/^int main(void) {/int list_regression_main(void) {/' -e '$i\    return 0;' "$reg/compiler-regression.c" > "$out/compiler-regression.c"
set -x
for variant in baseline retained; do
  runtime="$base/src/runtime"
  [[ $variant == baseline ]] && runtime="$scratch/lean-ready/src/runtime"
  for scheduler in 0 4; do
    for dest in 0 1; do
      name="$variant-$scheduler-$dest"
      flags=(-DRZ_HEAP_SCHEDULER="$scheduler" -DRZ_HEAP_DESTINATION="$dest" -DRZ_HEAP_STATS -I"$runtime" -I"$out")
      cc -std=c11 -g -O1 -fno-omit-frame-pointer -fno-pie -no-pie -fsanitize=address,undefined -fno-sanitize-recover=all \
        "${flags[@]}" "$here/callback-oracles.c" -o "$out/$name" -lm
      ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1 "$out/$name"
      emcc -std=c11 -O2 "${flags[@]}" "$here/callback-oracles.c" -sENVIRONMENT=node -sEXIT_RUNTIME=1 \
        -o "$out/$name.mjs"
      output=$(node --input-type=module -e 'const {default:create}=await import(process.argv[1]); await create();' "$out/$name.mjs")
      printf '%s\n' "$output"
      grep -q 'PASS: retained one capture' <<< "$output"
      sha256sum "$out/$name" "$out/$name.mjs" "$out/$name.wasm"
    done
  done
done
sha256sum "$out/model.c" "$out/compiler-regression.c" "$here/callback-oracles.c" "$reg/compiler-regression.rizz" "$compiler"

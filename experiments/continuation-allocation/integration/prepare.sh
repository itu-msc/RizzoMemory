#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(git -C "$here" rev-parse --show-toplevel)
out=$(realpath "${1:?Specify a fresh external evidence directory}")
mkdir "$out"
cd "$root"
scratch=$(mktemp -d /tmp/rizzo-continuation-integration.XXXXXX)
printf '%s\n' "$scratch" > "$out/scratch-path.txt"
mkdir -p "$scratch/archive"
git archive HEAD src web experiments/destination-passing experiments/channel-heads experiments/stable-tail | tar -x -C "$scratch/archive"
cp src/lib/backend_c.ml "$scratch/archive/src/lib/backend_c.ml"
cp src/runtime/heap.h "$scratch/archive/src/runtime/heap.h"
cp src/test/test_destination_backend.ml "$scratch/archive/src/test/test_destination_backend.ml"
mkdir -p "$scratch/archive/_build/default/src/"{bin,test}
cp _build/default/src/bin/main.exe "$scratch/archive/_build/default/src/bin/"
cp _build/default/src/test/test_runner.exe "$scratch/archive/_build/default/src/test/"
cp -a --reflink=auto web/node_modules "$scratch/archive/web/node_modules"
cp experiments/ho-auto-policy/ho-auto.h "$scratch/ho-auto.h"
find web/.build web/src/generated web/dist web/test-results -type f -print0 | sort -z | xargs -0 -r sha256sum > "$out/shared-web.before.sha256"
(cd "$scratch/archive" && sha256sum _build/default/src/bin/main.exe _build/default/src/test/test_runner.exe src/runtime/heap.h src/lib/backend_c.ml src/test/test_destination_backend.ml; find src/runtime -type f -print0 | sort -z | xargs -0 sha256sum) > "$out/inputs.sha256"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
(cd "$scratch/archive/_build/default/src/test" && ./test_runner.exe list) > "$out/native-list.log"
printf '%s\n' "$scratch"

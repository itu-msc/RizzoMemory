#!/usr/bin/env bash
set -euxo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export DUNE_CACHE=disabled
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
for rev in 07cd286 7f8980f 966f97f; do
  mkdir "$scratch/$rev"
  git -C "$repo" rev-parse "$rev" "$rev^{tree}" 
  git -C "$repo" archive "$rev" src dune-project rizzoc.opam examples experiments web/spreadsheet.rizz | tar -x -C "$scratch/$rev"
  cd "$scratch/$rev"
  opam exec -- dune build -j 3 src/bin/main.exe src/test/test_runner.exe
  sha256sum _build/default/src/bin/main.exe _build/default/src/test/test_runner.exe
  find src -type f -print0 | sort -z | xargs -0 sha256sum > "$out/$rev.inputs.sha256"
done

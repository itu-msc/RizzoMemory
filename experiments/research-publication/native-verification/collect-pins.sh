#!/usr/bin/env bash
set -euo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
for rev in 07cd286 7f8980f 966f97f; do
  (cd "$scratch/$rev/_build/default/src/test" && ./test_runner.exe list) > "$out/$rev-suite-list.txt"
done
git rev-parse 07cd286^{tree} f4dd6fb^{tree} > "$out/tree-equivalence.txt"
(cd "$repo" && sha256sum -c "$out/07cd286.inputs.sha256") > "$out/workspace-source-verification.log"
for rev in 07cd286 7f8980f 966f97f; do
  (cd "$scratch" && sha256sum "$rev/_build/default/src/bin/main.exe" "$rev/_build/default/src/test/test_runner.exe")
done > "$out/compiler-pins.sha256"
{ opam --version; opam exec -- ocamlc -version; opam exec -- dune --version; gcc --version; uname -a; opam list --installed --short; opam list --installed --columns=name,version; node --version; emcc --version; } > "$out/toolchain.txt"
{ sha256sum "$(command -v gcc)" "$(command -v node)" "$(command -v emcc)" "$(command -v opam)" "$EMSDK/upstream/bin/clang"; opam exec -- sh -c 'sha256sum "$(command -v ocamlc)" "$(command -v ocamlopt)" "$(command -v dune)"'; } > "$out/toolchain-pins.sha256"
mkdir -p "$out/derived-runners"
for fixture in continuation-allocation/regression scalar-continuations/automatic-regression tail-replacement/regression; do
  label=${fixture%%/*}
  for target in native wasm; do
    cp "$scratch/07cd286/experiments/$fixture/run-publication-$target.py" "$out/derived-runners/$label-$target.py"
  done
done
cp "$scratch/07cd286/src/test/run_scheduler_publication.sh" "$out/derived-runners/run_scheduler_publication.sh"
cp "$scratch/dense-bin/gcc" "$out/derived-runners/dense-gcc"
cp "$scratch/scheduler-bin/"{cc,dune} "$out/derived-runners/"

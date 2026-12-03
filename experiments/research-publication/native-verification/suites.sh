#!/usr/bin/env bash
set -uo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export DUNE_CACHE=disabled
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
mkdir -p "$scratch/dense-bin"
cat > "$scratch/dense-bin/gcc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' /usr/bin/gcc "-DRZ_HEAP_SCHEDULER=4" "-DRZ_HEAP_DESTINATION=1" "-DRZ_HEAP_DEFER_BLOCKS=1" "-DRZ_HEAP_STABLE_TAIL=2" "-DRZ_HEAP_CHANNEL_HEADS=0" "-DRZ_HEAP_DELAY_FUSION=1" "-DRZ_HEAP_TAIL_REPLACEMENT=1" -include "$HO_HEADER" "$@" >> "$CC_LOG"
printf '\n' >> "$CC_LOG"
exec /usr/bin/gcc -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=1 -include "$HO_HEADER" "$@"
WRAP
chmod +x "$scratch/dense-bin/gcc"
export HO_HEADER="$scratch/07cd286/experiments/ho-auto-policy/ho-auto.h"
for rev in 07cd286 7f8980f 966f97f; do
  cd "$scratch/$rev"
  opam exec -- dune runtest -j 2 --force > "$out/$rev-default.log" 2>&1
  echo "$?" > "$out/$rev-default.exit"
done
cd "$scratch/07cd286"
export CC_LOG="$out/dense-cc.log"
export PATH="$scratch/dense-bin:$PATH"
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=both-stores RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=int RIZZO_SCALAR_CONTINUATIONS=int
opam exec -- dune runtest -j 2 --force > "$out/07cd286-dense.log" 2>&1
echo "$?" > "$out/07cd286-dense.exit"

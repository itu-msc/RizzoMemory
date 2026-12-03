#!/usr/bin/env bash
# Build and replay disposable exact compiler/runtime snapshots. No timing.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Usage: run.sh NEW-SCRATCH CURRENT-COMPILER PINNED-COMPILER}")
compiler=$(realpath "${2:?Stable compiler executable}")
pin=$(realpath "${3:?Compiler executable for revision 966f97f}")
mkdir "$scratch"
mkdir "$scratch"/{pinned,current,fixtures}
git -C "$repo" archive 966f97f src/runtime src/stdlib web | tar -x -C "$scratch/pinned"
cp -a "$scratch/pinned/." "$scratch/current/"
# Only compiler and runtime changes are under test. Verify workbook/stdlib inputs.
for f in web/spreadsheet-host.c web/spreadsheet.rizz web/package.json; do
  cmp "$repo/$f" "$scratch/current/$f"
done
diff -r "$repo/web/src/spreadsheet" "$scratch/current/web/src/spreadsheet"
diff -r "$repo/src/stdlib" "$scratch/current/src/stdlib"
rm -r "$scratch/current/src/runtime"
cp -a "$repo/src/runtime" "$scratch/current/src/"
sha256sum "$compiler" "$pin" "$repo/src/lib/backend_c.ml" "$repo/src/runtime/heap.h" > "$scratch/compiler.sha256"
{
  node --version
  emcc --version
  cc --version
  git -C "$repo" rev-parse HEAD 966f97f
} > "$scratch/environment.txt"
for mode in pinned current; do
  exe=$compiler
  [[ $mode == pinned ]] && exe=$pin
  archive="$scratch/$mode"
  mkdir -p "$archive/web/.build"
  (
    cd "$archive"
    export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off
    "$exe" --overwrite-stdpath "$archive/src/stdlib" --print-ast:rc -o "$archive/web/.build/spreadsheet" "$archive/web/spreadsheet.rizz" > "$archive/final-rc.txt"
  )
  (cd "$archive" && sha256sum web/.build/spreadsheet.c src/runtime/*.h > "$archive/source.sha256")
done
test "$(sha256sum "$scratch/pinned/web/.build/spreadsheet.c" | cut -d ' ' -f1)" = 3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8
node "$here/../measurement/oracle.mjs" "$scratch/current/web" "$scratch/fixtures"
for profile in lean-scan lean-ready lean-delta; do
  for source in pinned current; do
    for fusion in 0 1; do
      [[ $source == pinned && $fusion == 1 ]] && continue
      target="$scratch/$source-$profile-$fusion"
      python3 "$here/profile.py" "$target" --archive "$scratch/$source" --profile "$profile" --delay-fusion "$fusion"
      python3 "$here/profile-run.py" "$scratch" "$target"
    done
  done
done
for fusion in 0 1; do
  target="$scratch/current-no-dest-$fusion"
  python3 "$here/profile.py" "$target" --archive "$scratch/current" --profile lean-ready --destination 0 --delay-fusion "$fusion"
  python3 "$here/profile-run.py" "$scratch" "$target"
done
sha256sum -c "$scratch/compiler.sha256"
python3 "$here/compare.py" "$scratch" > "$scratch/differential.json"
printf '%s\n' "$scratch"

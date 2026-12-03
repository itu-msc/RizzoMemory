#!/usr/bin/env bash
# Real generated-C profile and override checks, no timing or product outputs.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
compiler=$(realpath "${1:?fresh integrated compiler}")
out=$(realpath -m "${2:?fresh output directory}")
mkdir "$out"
cd "$repo"
P=experiments/research-candidate/profile-run.sh
# Ignore inherited profile selections for the baseline comparisons.
while IFS='=' read -r name _; do
  case "$name" in RIZZO_*|RZ_HEAP_*) unset "$name";; esac
done < <(env)
sha256sum "$compiler" > "$out/compiler.sha256"
common=(--overwrite-stdpath "$repo/src/stdlib" web/spreadsheet.rizz)
"$P" ready "$compiler" "${common[@]}" -o "$out/ready"
"$P" dense "$compiler" "${common[@]}" -o "$out/dense"
"$P" dense "$compiler" --scalar-continuations off "${common[@]}" -o "$out/cli-off"
RIZZO_SCALAR_CONTINUATIONS=off "$P" dense "$compiler" "${common[@]}" -o "$out/env-off"
RIZZO_SCALAR_CONTINUATIONS=int RZ_HEAP_DELAY_FUSION=1 RZ_HEAP_TAIL_REPLACEMENT=1 \
  "$P" ready "$compiler" "${common[@]}" -o "$out/ready-opt-in"
cmp "$out/ready.c" "$out/cli-off.c"
cmp "$out/ready.c" "$out/env-off.c"
cmp "$out/dense.c" "$out/ready-opt-in.c"
grep -q 'define RZ_TAIL_REPLACEMENT_METADATA 1' "$out/dense.c"
if grep -q 'define RZ_TAIL_REPLACEMENT_METADATA 1' "$out/ready.c"; then
  echo "Unexpected tail replacement metadata in ready profile" >&2
  exit 1
fi
for profile in ready dense; do
  "$P" "$profile" gcc -dM -E -x c /dev/null | grep -E '^#define RZ_HEAP_(SCHEDULER|DESTINATION|DESTINATION_HO|DEFER_BLOCKS|STABLE_TAIL|DELAY_FUSION|TAIL_REPLACEMENT) ' | sort > "$out/$profile.gcc.macros"
  if command -v "${EMCC:-emcc}" >/dev/null; then
    "$P" "$profile" bash -c 'exec "$EMCC" -dM -E -x c /dev/null' | grep -E '^#define RZ_HEAP_(SCHEDULER|DESTINATION|DESTINATION_HO|DEFER_BLOCKS|STABLE_TAIL|DELAY_FUSION|TAIL_REPLACEMENT) ' | sort > "$out/$profile.emcc.macros"
    cmp "$out/$profile.gcc.macros" "$out/$profile.emcc.macros"
  fi
done
for key in DELAY_FUSION TAIL_REPLACEMENT; do
  grep -qx "#define RZ_HEAP_$key 0" "$out/ready.gcc.macros"
  grep -qx "#define RZ_HEAP_$key 1" "$out/dense.gcc.macros"
done
(cd "$out" && sha256sum *.c *.macros > generated.sha256)
echo "Real profile, scalar overrides and C flag checks passed."

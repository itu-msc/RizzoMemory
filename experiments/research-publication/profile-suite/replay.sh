#!/usr/bin/env bash
# Run unmodified Dune/Alcotest suite under the exact saved profile wrappers.
# Usage: replay.sh [new-evidence-directory] [toolchain-env-script]
set -euo pipefail
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
out=$(realpath -m "${1:-$here/run}")
mkdir "$out"
toolchain=${2:-/tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh}
source "$toolchain"
while IFS='=' read -r name _; do
  case "$name" in RIZZO_*|RZ_HEAP_*|RZ_CANDIDATE_*) unset "$name" ;; esac
done < <(env)
export DUNE_CACHE=disabled
export LC_ALL=C
rev=f4dd6fb8c27714581bba07d07ad4a4d392cace8b
tree=ce90a8c9ca7467a846617f5b8e74c2d1ba83dfbc
[[ $(git -C "$repo" rev-parse "$rev^{tree}") == "$tree" ]]
[[ $(git -C "$repo" rev-parse '07cd286^{tree}') == "$tree" ]]
scratch=$(mktemp -d /tmp/rizzo-profile-suite.XXXXXX)
printf '%s\n' "$scratch" > "$out/scratch-path.txt"
mkdir "$scratch/bin" "$scratch/tmp"
export TMPDIR="$scratch/tmp"
export PROFILE_SUITE_REAL_GCC
PROFILE_SUITE_REAL_GCC=$(command -v gcc)
{
  printf 'source commit=%s\nsource tree=%s\n' "$rev" "$tree"
  printf 'archive paths: src dune-project rizzoc.opam examples experiments web/spreadsheet.rizz\n'
  printf 'overlay: saved profile-run.sh and profile-cc.sh only\n'
  sha256sum "$here"/{profile-run.sh,profile-cc.sh} "$toolchain"
  uname -a
  opam --version
  opam exec -- ocamlc -version
  opam exec -- dune --version
  "$PROFILE_SUITE_REAL_GCC" --version
  opam list --installed
  for bin in opam gcc; do sha256sum "$(command -v "$bin")"; done
  opam exec -- bash -c 'for bin in dune ocamlc ocamlopt; do sha256sum "$(command -v "$bin")"; done'
} > "$out/toolchain-and-source.txt" 2>&1
# The wrapper resolves this logging shim as gcc. It receives the actual
# forwarded arguments; it makes no changes and execs the real compiler.
cat > "$scratch/bin/gcc" <<'GCC'
#!/usr/bin/env bash
set -euo pipefail
printf -v cmd '%q ' "$PROFILE_SUITE_REAL_GCC" "$@"
printf '%s\n' "$cmd" >> "$PROFILE_SUITE_CC_LOG"
exec "$PROFILE_SUITE_REAL_GCC" "$@"
GCC
chmod +x "$scratch/bin/gcc"
cp "$scratch/bin/gcc" "$out/gcc-logger.sh"

result=0
for profile in ready dense; do
  prefix="$out/$profile"
  set +e
  (
    set -euxo pipefail
    mkdir "$scratch/$profile"
    git -C "$repo" archive "$rev" src dune-project rizzoc.opam examples experiments web/spreadsheet.rizz | tar -x -C "$scratch/$profile"
    cd "$scratch/$profile"
    cp "$here"/{profile-run.sh,profile-cc.sh} experiments/research-candidate/
    find src -type f -print0 | sort -z | xargs -0 sha256sum > "$prefix.inputs.sha256"
    sha256sum dune-project rizzoc.opam experiments/research-candidate/{profile-run.sh,profile-cc.sh} experiments/ho-auto-policy/ho-auto.h > "$prefix.profile-inputs.sha256"
    # Build outside the profile (OCaml compiler build, not generated C).
    opam exec -- dune build -j 3 src/bin/main.exe src/test/test_runner.exe
    sha256sum _build/default/src/bin/main.exe _build/default/src/test/test_runner.exe > "$prefix.compilers.sha256"
  ) > "$prefix.build.log" 2>&1
  build_status=$?
  set -e
  printf '%s\n' "$build_status" > "$prefix.build.exit"
  if (( build_status != 0 )); then
    printf 'setup failure: %s build exit %s\n' "$profile" "$build_status"
    result=1
    continue
  fi
  set +e
  (
    set -euo pipefail
    cd "$scratch/$profile"
    export PROFILE_SUITE_CC_LOG="$prefix.gcc.log"
    : > "$PROFILE_SUITE_CC_LOG"
    export PATH="$scratch/bin:$PATH"
    opam exec -- experiments/research-candidate/profile-run.sh "$profile" bash -euo pipefail -c '
      {
        printf "cwd=%s\n" "$PWD"
        env | grep -E "^(RIZZO_|RZ_HEAP_|RZ_CANDIDATE_|PATH=|DUNE_CACHE=|OPAMROOT=|OPAMSWITCH=|TMPDIR=|EMCC=|LC_ALL=|PROFILE_SUITE_REAL_GCC=)" | sort
        printf "gcc=%s\n" "$(command -v gcc)"
        printf "wrapper target=%s\n" "$(readlink -f "$(command -v gcc)")"
      } > "$1.env"
      gcc -dM -E -x c /dev/null | grep -E "^#define RZ_HEAP_" | sort > "$1.gcc.macros"
      printf "0\n" > "$1.preflight.exit"
      exec dune runtest -j 2 --force
    ' profile-suite "$prefix"
  ) > "$prefix.tests.log" 2>&1
  test_status=$?
  set -e
  printf '%s\n' "$test_status" > "$prefix.tests.exit"
  if [[ -d "$scratch/$profile/_build/default/src/test/_build/_tests" ]]; then
    tar -czf "$prefix.alcotest.tar.gz" -C "$scratch/$profile/_build/default/src/test/_build/_tests" .
  fi
  if (( test_status != 0 )); then
    result=1
    if [[ ! -f "$prefix.preflight.exit" ]] || ! grep -q '^Testing ' "$prefix.tests.log"; then
      printf 'setup failure: %s did not start Alcotest\n' "$profile"
    else
      printf 'suite failure: %s Alcotest started and command exited %s\n' "$profile" "$test_status"
    fi
  fi
  printf '%s build=%s test=%s\n' "$profile" "$build_status" "$test_status"
  grep -E '\[FAIL\]|\[SKIP\]|Test Successful|tests run\.' "$prefix.tests.log" || true
done
if (( result == 0 )); then
  python3 "$here/verify.py" "$out" | tee "$out/verify.log"
fi
exit "$result"

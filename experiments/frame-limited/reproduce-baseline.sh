#!/usr/bin/env bash
set -euo pipefail
repo=$(git rev-parse --show-toplevel)
fixture="$repo/experiments/frame-limited/fixtures.rizz"
if [[ $# -gt 1 ]]; then
  echo "Usage: $0 [toolchain-env.sh]" >&2
  exit 2
fi
if [[ $# -eq 1 ]]; then
  source "$1"
fi
tmp=$(mktemp -d /tmp/rizzo-frame-limited.XXXXXX)
trap 'rm -rf -- "$tmp"' EXIT
mkdir "$tmp/compiler" "$tmp/standalone"
git -C "$repo" archive 59f960a098cc3ada08dfa5dbd26c3d8d1c19214d | tar -x -C "$tmp/compiler"
git -C "$repo" archive 4ae9a206717d1d2670e657f8de9beb66ce392ec5 | tar -x -C "$tmp/standalone"

printf '\n=== Standalone map ===\n'
(cd "$tmp/standalone" && opam exec -- dune exec ./bin/main.exe && opam exec -- dune runtest)
printf '\n=== Standalone Some/None ===\n'
sed -i 's/let borrowed_env, program = _map_program in/let borrowed_env, program = _reuse_program in/' "$tmp/standalone/bin/main.ml"
(cd "$tmp/standalone" && opam exec -- dune exec ./bin/main.exe)

dump_rc() {
  local name=$1
  (cd "$tmp/compiler" && opam exec -- dune exec rizzoc -- --overwrite-stdpath src/stdlib --print-ast:rc -o "$tmp/$name" "$fixture") > "$tmp/$name.raw" 2>&1
  sed -r 's/\x1B\[[0-9;]*m//g' "$tmp/$name.raw" > "$tmp/$name.txt"
  cat "$tmp/$name.txt"
}

printf '\n=== Generated RC baseline ===\n'
dump_rc baseline

python3 - "$tmp/compiler/src/lib/refcount_private/refcount_insert.ml" <<'PY'
from pathlib import Path
import sys
p = Path(sys.argv[1])
old = 'let reset_reuse_program = insert_reset_and_reuse_pairs_program p in'
source = p.read_text()
assert source.count(old) == 1
p.write_text(source.replace(old, 'let reset_reuse_program = p in'))
PY
printf '\n=== Generated RC with early reset/reuse pass disabled ===\n'
dump_rc disabled

python3 - "$tmp" <<'PY'
from pathlib import Path
import re
import sys
for name in ('baseline', 'disabled'):
    dump = (Path(sys.argv[1]) / (name + '.txt')).read_text().split('Compilation successful!')[0]
    def counts(text):
        return tuple(len(re.findall(r'\b' + op + ' ', text)) for op in ('inc', 'dec', 'reset', 'reuse'))
    print(name, '(inc, dec, reset, reuse)')
    for m in re.finditer(r'^fun (\w+)\(.*?(?=\n\n|\Z)', dump, re.M | re.S):
        print(m.group(1), counts(m.group(0)))
    print('whole dump', counts(dump))
PY

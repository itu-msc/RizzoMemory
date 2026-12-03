#!/usr/bin/env bash
# Materialize product inputs and generate one unchanged C program for the new cells.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath -m "${1:?Fresh scratch path}")
prior=/tmp/rizzo-continuation-measurement.hmBCwL/archive
compiler="$repo/_build/default/src/bin/main.exe"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
mkdir "$s"
sha256sum "$compiler" "$repo/src/runtime/heap.h" > "$s/compiler-input.sha256"
test "$(sha256sum "$compiler" | cut -d' ' -f1)" = 26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769
test "$(sha256sum "$repo/src/runtime/heap.h" | cut -d' ' -f1)" = 5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc
mkdir -p "$s/_build/default/src/bin" "$s/src"
cp "$compiler" "$s/_build/default/src/bin/main.exe"
ln -s _build/default/src/bin/main.exe "$s/compiler.exe"
cp -a "$prior/fixtures" "$s/"
python3 - "$s" <<'PY_PIN'
import hashlib,json,sys
from pathlib import Path
root=Path('/tmp/rizzo-research-candidate-build.RfXRJI')
pin=json.loads((root/'build-reference.json').read_text())['references']['966f97f']
assert pin['commit']=='966f97f9eb490d6582877c2b299e084f88e9c874'
assert hashlib.sha256(Path(pin['compiler']).read_bytes()).hexdigest()==pin['compiler_sha256']=='b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798'
(Path(sys.argv[1])/'product-compiler-pin.json').write_text(json.dumps({k:pin[k] for k in ('commit','compiler','compiler_sha256','git_trees','compiler_source_digest')},indent=2)+'\n')
PY_PIN
for sched in ready scan; do
  old="$prior/lean-$sched"
  (cd "$old/web" && sha256sum -c "$prior/lean-$sched.sha256") > "$s/product-$sched.prior-check.log"
  mkdir "$s/product-$sched"
  cp -a "$old/src" "$s/product-$sched/"
  cp -a "$old/web" "$s/product-$sched/"
  cp "$prior/lean-$sched.args" "$s/product-$sched.args"
  cp "$prior/lean-$sched.sha256" "$s/product-$sched.prior.sha256"
  python3 - "$s/product-$sched" "$prior/profile-lean-$sched/metadata.json" <<'PY'
import hashlib,json,sys
from pathlib import Path
p=Path(sys.argv[1]); m=json.load(open(sys.argv[2]))
for f,h in m['runtime_sha256'].items():
    assert hashlib.sha256((p/f).read_bytes()).hexdigest()==h,(f,h)
assert hashlib.sha256((p/'web/.build/spreadsheet.c').read_bytes()).hexdigest()==m['generated_sha256']
assert hashlib.sha256((p/'web/spreadsheet-host.c').read_bytes()).hexdigest()==m['original_host_sha256']
PY
  for f in "$old"/src/runtime/*.h "$old"/src/stdlib/* "$old"/web/{spreadsheet.rizz,spreadsheet-host.c}; do
    if [[ -f "$f" ]]; then
      rel=${f#"$old/"}
      git -C "$repo" show "7f8980f:$rel" | cmp - "$f"
    fi
  done
  printf 'source=%s\ncompiler=%s\n' "$(git -C "$repo" rev-parse 7f8980f)" "$(git -C "$repo" rev-parse 966f97f)" > "$s/product-$sched.pins"
done
# Use the same workbook/frontend/stdlib, and exact current runtime headers.
mkdir "$s/new"
git -C "$repo" archive d6bd48ac531411d758e69d03b24de9c312fb5461 src/stdlib web | tar -x -C "$s/new"
mkdir -p "$s/new/src/runtime" "$s/new/web/.build"
cp "$repo"/src/runtime/*.h "$s/new/src/runtime/"
ln -s "$s/new/src/runtime" "$s/src/runtime"
cmp "$s/new/web/spreadsheet.rizz" "$s/product-ready/web/spreadsheet.rizz"
cmp "$s/new/web/spreadsheet-host.c" "$s/product-ready/web/spreadsheet-host.c"
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off RIZZO_SCALAR_CONTINUATIONS=int
"$s/_build/default/src/bin/main.exe" --overwrite-stdpath "$s/new/src/stdlib" --scalar-continuations int --print-ast:rc -o "$s/new/web/.build/spreadsheet" "$s/new/web/spreadsheet.rizz" > "$s/new/final-rc.txt"
for m in ready-f1-t0 ready-f1-t1 scan-f1-t0 scan-f1-t1 ready-f0-t0 ready-f0-t1; do
  cp -a "$s/new" "$s/$m"
done
ln -s product-ready "$s/lean-ready"
(cd "$s" && sha256sum compiler.exe fixtures/*.bin new/src/runtime/*.h new/web/.build/spreadsheet.c) > "$s/inputs.sha256"

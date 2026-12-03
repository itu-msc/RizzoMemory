#!/usr/bin/env bash
set -uo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
root="$scratch/07cd286"
pin="$root/_build/default/src/bin/main.exe"
export PIN_SHA=$(sha256sum "$pin" | cut -d' ' -f1)
export BACKEND_SHA=$(sha256sum "$root/src/lib/backend_c.ml" | cut -d' ' -f1)
export HEAP_SHA=$(sha256sum "$root/src/runtime/heap.h" | cut -d' ' -f1)
export ROOT="$root"
export ORIGINAL_REPO="$repo"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
python3 - "$root" <<'PY'
import os, re, sys
from pathlib import Path
root = Path(sys.argv[1])
for rel, old_count, new_count in [
    ("continuation-allocation/regression/run.py", 32, 16),
    ("scalar-continuations/automatic-regression/run.py", 32, 16),
    ("tail-replacement/regression/run.py", 64, 32),
]:
    orig = root / "experiments" / rel
    s = orig.read_text()
    for key, val in (("PIN", "PIN_SHA"), ("COMPILER_PIN", "PIN_SHA"), ("BACKEND_PIN", "BACKEND_SHA"), ("HEAP_PIN", "HEAP_SHA")):
        s = re.sub(rf'(?m)^{key} = "[a-f0-9]+"$', f'{key} = "{os.environ[val]}"', s)
    s = re.sub(r'(?m)^REV = "[a-f0-9]+"$', 'REV = "07cd28629c216d8244e5d52abdb98ba15a521766"', s)
    s = s.replace('("native", "wasm")', '("native",)')
    s = s.replace('(("cc", args.cc), ("emcc", args.emcc), ("node", args.node))', '(("cc", args.cc),)')
    s = s.replace(f'== {old_count}', f'== {new_count}').replace(f'PASS {old_count} rows', f'PASS {new_count} rows')
    # The scalar runner originally snapshots its prior Git tree. Snapshot this
    # exact integrated archive instead, retaining per-file hashes.
    s = s.replace('["git", "archive", REV, "src/runtime", "src/stdlib",', '["git", "-C", os.environ["ORIGINAL_REPO"], "archive", REV, "src/runtime", "src/stdlib",')
    # Integrated compiler now also emits tail replacement metadata. Restrict
    # the Delay certificate lookup to its own generated function.
    s = s.replace('mappings = dict(re.findall(r"if \\(fn == (rizz_\\w+)\\) return (\\w+);", source))',
                  'mappings = dict(re.findall(r"if \\(fn == (rizz_\\w+)\\) return (\\w+);", source.split("static rz_fun *rz_delay_fusion_target")[1].split("}")[0]))')
    orig.with_name("run-publication-native.py").write_text(s)
PY
for fixture in continuation-allocation/regression scalar-continuations/automatic-regression tail-replacement/regression; do
    label=${fixture%%/*}
    python3 "$root/experiments/$fixture/run-publication-native.py" --compiler "$pin" --evidence "$out/$label" > "$out/$label.log" 2>&1
    echo "$?" > "$out/$label.exit"
done

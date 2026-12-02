#!/usr/bin/env bash
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
here="$PWD/experiments/perceus"
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
for reuse in eager drop-guided disabled; do
    for mode in off immediate; do
        opam exec -- dune exec --disable-promotion rizzoc -- \
            --overwrite-stdpath src/stdlib --reuse-mode "$reuse" --perceus "$mode" \
            -o "$tmp/$reuse-$mode" "$here/immediate.rizz"
        "$tmp/$reuse-$mode"
    done
done
python3 - "$tmp" <<'PY'
from pathlib import Path
import re
import sys

root = Path(sys.argv[1])
removed = {
    "imm_issue9": 1, "imm_alias": 2, "imm_call": 1,
    "imm_builtin_result": 1, "imm_unit": 2, "imm_global_pair": 2,
    "imm_tuple": 2, "imm_signal": 2, "imm_channel": 1,
}
controls = ["imm_shadow", "imm_shadow_let", "imm_poly", "imm_id",
            "imm_poly_result", "imm_indirect", "imm_bool", "imm_string",
            "imm_nil", "imm_changed_arity"]

def counts(path):
    generated = path.read_text()
    return {m[1]: len(re.findall(r"rz_refcount_(?:inc|dec)_box\(", m[2]))
            for m in re.finditer(r"^rz_box_t rizz_(imm_\w+)\([^\n]*\) \{\n(.*?)^\}",
                                 generated, re.M | re.S)}

for reuse in ("eager", "drop-guided", "disabled"):
    off = counts(root / f"{reuse}-off.c")
    immediate = counts(root / f"{reuse}-immediate.c")
    for name, expected in removed.items():
        assert off[name] - immediate[name] == expected, (reuse, name, off[name], immediate[name])
    for name in controls:
        assert off[name] == immediate[name] > 0, (reuse, name, off[name], immediate[name])
    print(reuse, sum(removed.values()), "proven RC calls omitted; all negative controls preserved")
PY

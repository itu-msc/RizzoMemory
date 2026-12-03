#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared archive}")
out=$(realpath "${2:?Fresh .tar.gz output}")
[[ $out == *.tar.gz ]] || { echo "Expected .tar.gz archive path" >&2; exit 2; }
members="${out%.tar.gz}-members.sha256"
for path in "$out" "$out.sha256" "$members" "$members.sha256"; do test ! -e "$path"; done
(cd "$scratch" && sha256sum -c compilers.sha256) >/dev/null
modes=(lean-ready integrated-ready integrated-dense)
for mode in "${modes[@]}"; do
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") >/dev/null
  (cd "$scratch/$mode" && sha256sum -c "$scratch/$mode.inputs.sha256") >/dev/null
  test -s "$scratch/$mode.todo-verification.json"
done
for mode in integrated-ready integrated-dense; do
  [[ $(cat "$scratch/$mode.npm-test.exit") == 0 ]]
done
python3 "$here/../../continuation-allocation/measurement/check-verification.py" "$scratch" "$scratch/verification.json" "${modes[@]}"
# All exact compiler inputs are included. The test dependency symlinks and
# unrelated partial setup directory are excluded.
tar --exclude='*/web/node_modules' --exclude='initial-source-check-*' -C "$scratch" -czf "$out" .
python3 - "$out" "$members" <<'PYTHON'
import hashlib
from pathlib import Path
import sys
import tarfile

archive, manifest = map(Path, sys.argv[1:])
entries = {}
with tarfile.open(archive, "r|gz") as tar:
    for member in tar:
        if member.isdir():
            continue
        if not member.isfile():
            raise ValueError(f"Non-regular archive member: {member.name}")
        name = member.name.removeprefix("./")
        if name in entries:
            raise ValueError(f"Duplicate archive member: {name}")
        entries[name] = hashlib.sha256(tar.extractfile(member).read()).hexdigest()
with manifest.open("x") as file:
    for name, digest in sorted(entries.items()):
        file.write(f"{digest}  {name}\n")
PYTHON
(cd "$(dirname "$out")" && sha256sum "$(basename "$out")" > "$(basename "$out").sha256")
(cd "$(dirname "$members")" && sha256sum "$(basename "$members")" > "$(basename "$members").sha256")

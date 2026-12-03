#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
s=$(realpath -m "${1:?Fresh scratch path}")
p=/tmp/rizzo-tail-automatic.MVgMNq
mkdir "$s"
for m in ready-f1-t1 ready-f0-t1 scan-f1-t1; do
  (cd "$p/$m" && sha256sum -c "$p/$m.inputs.sha256")
  for v in a b; do
    [[ $m != ready-f0-t1 || $v == a ]] || continue
    dest=$s/${m%-t1}-$v
    cp -a "$p/$m" "$dest"
    python3 "$here/patch.py" "$dest" "$v"
  done
done

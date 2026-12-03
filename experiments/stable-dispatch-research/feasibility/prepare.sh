#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
s=$(realpath -m "${1:?Fresh scratch path}")
p=/tmp/rizzo-tail-overhead.agnsXw
mkdir "$s"
for mode in ready scan delta; do
  base=ready; [[ $mode != scan ]] || base=scan
  (cd "$p/$base-f1-b" && sha256sum -c "$p/$base-f1-b.inputs.sha256")
  for variant in b direct; do
    cp -a "$p/$base-f1-b" "$s/$mode-f1-$variant"
    if [[ $mode == delta ]]; then echo '[3,9]' > "$s/$mode-f1-$variant/mode.json"; fi
  done
  python3 "$here/patch.py" "$s/$mode-f1-direct"
done
cp -a "$p"/{fixtures,cc-flags,emcc-flags,compiler-copy,prior-pins.sha256} "$s/"
mkdir "$s/native"
ln -s "$s/ready-f1-b" "$s/lean-ready"

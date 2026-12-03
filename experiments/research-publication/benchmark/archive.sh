#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Prepared archive}")
out=$(realpath "${2:?Fresh .tar.gz output}")
test ! -e "$out"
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
(cd "$(dirname "$out")" && sha256sum "$(basename "$out")" > "$(basename "$out").sha256")

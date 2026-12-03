#!/usr/bin/env bash
# Only run when the parent has coordinated the quiet timing window.
set -euo pipefail
[[ ${CONTINUATION_QUIET_WINDOW:-} == confirmed ]] || {
  echo "Wait for the coordinated quiet window." >&2; exit 2;
}
here=$(cd "$(dirname "$0")" && pwd)
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
archive=$(realpath "${1:?Prior verified automatic archive}")
scratch=$(realpath "${2:?Verified gate scratch}")
dest=$(realpath -m "${3:?Fresh output directory}")
samples=${SHEET_SAMPLES:-21}
mkdir "$dest"
# Reverse both lifecycle-block and engine order in the second block.
for order in forward reverse; do
  if [[ $order == forward ]]; then policies=(fresh reused); else policies=(reused fresh); fi
  for policy in "${policies[@]}"; do
    node "$here/gate-replay.mjs" time "$archive" "$scratch" "$dest/$order-$policy.json" "$policy" "$order" "$samples"
  done
done
(cd "$dest" && sha256sum ./*.json > SHA256SUMS)

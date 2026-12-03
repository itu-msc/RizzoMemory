#!/usr/bin/env bash
set -euo pipefail
[[ ${PUBLICATION_QUIET_WINDOW:-} == confirmed ]] || { echo 'No confirmed quiet window' >&2; exit 2; }
here=$(cd -- "$(dirname -- "$0")" && pwd)
scratch=${1:?Prepared scratch directory}
out=${2:?Fresh JSON output path}
order=${3:-forward}
case "$order" in
  forward|reverse) ;;
  *) echo 'Expected forward or reverse' >&2; exit 2 ;;
esac
exec python3 "$here/topology.py" time "$scratch" --output "$out" --order "$order" --samples "${SHEET_SAMPLES:-21}"

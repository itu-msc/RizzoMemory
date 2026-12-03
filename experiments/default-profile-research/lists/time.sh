#!/usr/bin/env bash
# Never run elapsed measurements before the coordinator verifies quiet.
set -eo pipefail
here=$(cd "$(dirname "$0")" && pwd)
[[ ${PUBLICATION_QUIET_WINDOW:-} == confirmed ]] || { echo "No confirmed quiet window" >&2; exit 2; }
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh >/dev/null 2>&1
set -u
work=$(cat "$here/scratch-path.txt")/prepared
output=${1:?New output JSON path}
order=${2:?forward or reverse}
cpu=${3:?CPU number}
shift 3
exec python3 "$here/run.py" time "$work" "$output" --order "$order" --cpu "$cpu" "$@"

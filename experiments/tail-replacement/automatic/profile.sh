#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Built scratch}")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
for mode in $(cat "$s/modes.txt"); do
  echo "profile $mode"
  profile=lean-ready; fusion=0; tail=0
  [[ $mode != *scan* ]] || profile=lean-scan
  [[ $mode != *-f1-* ]] || fusion=1
  [[ $mode != *-t1 ]] || tail=1
  python3 "$here/profile.py" "$s/profile-$mode" --archive "$s/$mode" --profile "$profile" --delay-fusion "$fusion" --tail "$tail"
  python3 "$repo/experiments/continuation-allocation/counts/profile-run.py" "$s" "$s/profile-$mode"
done

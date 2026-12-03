#!/usr/bin/env bash
# Preserve exact inputs, uninstrumented artifacts, counted/profile artifacts, and verification.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
s=$(realpath "${1:?Verified scratch}")
out=$(realpath -m "${2:?Specify a fresh external evidence directory}")
mkdir "$out"
(
  cd "$repo"
  sha256sum experiments/continuation-allocation/measurement/{native.py,native.c} experiments/continuation-allocation/counts/profile-run.py \
    experiments/spreadsheet-dense-followup/baseline/replay.mjs experiments/research-candidate/{runner.py,metrics.h} \
    experiments/ho-auto-policy/ho-auto.h experiments/tail-replacement/automatic/{prepare.sh,build.sh,profile.sh,profile.py,replay.mjs,graph.c,graph.sh,shared-global.mjs,check.py,archive.sh}
) > "$out/runners.sha256"
(
  cd "$s"
  printf '%s\n' compiler-input.sha256 product-compiler-pin.json inputs.sha256 modes.txt build.log profile.log graph.log check.json native-verification.json node-verification.json shared-global-native.jsonl shared-global-node.json
  find fixtures -type f | sort
  printf '%s\n' cc-flags emcc-flags compiler-copy new/final-rc.txt new/web/.build/spreadsheet.c
  for m in $(cat modes.txt); do
    printf '%s\n' "$m.args" "$m.inputs.sha256" "$m/mode.json" "$m/web/spreadsheet.rizz" "$m/web/spreadsheet-host.c"
    if [[ $m == product-* ]]; then
      printf '%s\n' "$m.pins" "$m.prior-check.log" "$m.prior.sha256"
    else
      printf '%s\n' "$m.build.log" "$m/final-rc.txt" "graph-$m.log" "graph-$m"
    fi
    find "$m/src/runtime" "$m/src/stdlib" -type f | sort
    printf '%s\n' "$m/web/.build/spreadsheet.c" "$m/web/.build/spreadsheet-counted.c" "$m/web/src/generated/spreadsheet"{,-counted}.{mjs,wasm}
    find "$m/web/src/spreadsheet" -type f | sort
    find "native/$m" "profile-$m" -type f | sort
  done
) > "$s/evidence-members.txt"
(cd "$s" && xargs -d '\n' sha256sum < evidence-members.txt) > "$out/evidence.sha256"
tar -C "$s" -czf "$out/evidence.tar.gz" -T "$s/evidence-members.txt"
cp "$s/check.json" "$out/check.json"
# Check extraction, including all compiled artifact bytes and all manifests.
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
tar -xzf "$out/evidence.tar.gz" -C "$tmp"
(cd "$tmp" && sha256sum -c "$out/evidence.sha256") > "$out/archive-check.log"

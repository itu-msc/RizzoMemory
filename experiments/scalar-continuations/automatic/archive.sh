#!/usr/bin/env bash
# Preserve the raw reports, exact generated source, build commands and hashes.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Verified scratch}")
out=$(realpath "${2:?Archive output directory}")
mkdir -p "$out"
(
  cd "$scratch"
  for prefix in "" "no-fusion/"; do
    sha256sum "${prefix}"_build/default/src/bin/main.exe \
      "${prefix}"base/src/runtime/heap.h "${prefix}"base/web/spreadsheet.rizz \
      "${prefix}"base/web/spreadsheet-host.c "${prefix}"fixtures/*.bin
  done
) > "$out/input.sha256"
(
  cd "$scratch"
  for prefix in "" "no-fusion/"; do
    printf '%s\n' "${prefix}"{native-verification.json,node-verification.json,shared-global-node.json,shared-global-native.jsonl,run.log}
    for mode in original-off original-int automatic-off automatic-int; do
      printf '%s\n' "${prefix}$mode"/{web/spreadsheet.rizz,web/.build/spreadsheet.c,web/.build/spreadsheet-counted.c,final-rc.txt,mode.json} \
        "${prefix}$mode".{args,inputs.sha256,build.log} \
        "${prefix}native/$mode"/{build.json,verification.json} \
        "${prefix}profile-$mode"/{metadata.json,native-counts.json,wasm-counts.json,commands.txt,spreadsheet-counted.c}
    done
  done
  printf '%s\n' prediction-check.json
) > "$scratch/evidence-members.txt"
(
  cd "$scratch"
  xargs -d '\n' sha256sum < evidence-members.txt
) > "$out/evidence.sha256"
tar -C "$scratch" -czf "$out/evidence.tar.gz" -T "$scratch/evidence-members.txt"
gzip -n -c "$scratch/differential.json" > "$out/differential.json.gz"

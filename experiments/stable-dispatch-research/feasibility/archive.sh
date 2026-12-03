#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
s=$(realpath "${1:?Verified scratch}")
out=$(realpath -m "${2:?fresh evidence directory}")
mkdir "$out"
cd "$s"
{
  printf '%s\n' build.log build-instrumentation-retry.log graph-build.log toolchain.txt prior-pins.sha256 modes.txt cc-flags emcc-flags compiler-copy check.json native-verification.json node-verification.json graph.c shared-global.mjs shared-global-native.jsonl shared-global-node.json
  find fixtures -type f
  find . -maxdepth 1 -type f -name 'graph-*' -printf '%P\n'
  while read -r mode; do
    printf '%s\n' "$mode.args" "$mode.inputs.sha256" "$mode/mode.json" "$mode/prebuild.c" "$mode/web/spreadsheet-host.c" "$mode/web/spreadsheet.rizz" "$mode/web/build-spreadsheet.sh" "$mode/web/.build/spreadsheet.c" "$mode/web/.build/spreadsheet-counted.c"
    find "$mode/src/runtime" "$mode/src/stdlib" "$mode/web/src/spreadsheet" "$mode/web/src/generated" "native/$mode" "profile-$mode" -type f
  done < modes.txt
} | sort -u > "$out/evidence-members.txt"
# Optional record of the initial profiler setup retry.
if [[ ! -f build-instrumentation-retry.log ]]; then sed -i '/^build-instrumentation-retry.log$/d' "$out/evidence-members.txt"; fi
while IFS= read -r f; do sha256sum "$f"; done < "$out/evidence-members.txt" > "$out/evidence.sha256"
tar -czf "$out/evidence.tar.gz" -T "$out/evidence-members.txt"
verify=$(mktemp -d /tmp/rizzo-stable-dispatch-archive.XXXXXX)
trap 'rm -rf "$verify"' EXIT
tar -xzf "$out/evidence.tar.gz" -C "$verify"
(cd "$verify" && sha256sum -c "$out/evidence.sha256") > "$out/archive-check.log"
cp "$s/check.json" "$out/check.json"

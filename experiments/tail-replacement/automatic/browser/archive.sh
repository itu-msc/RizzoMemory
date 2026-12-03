#!/usr/bin/env bash
# Preserve oracle inputs and exact browser bundles, without elapsed benchmark output.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
scratch=$(realpath "${1:?Verified automatic scratch root}")
for file in evidence.sha256 evidence.tar.gz archive-check.log; do
  test ! -e "$here/$file"
done
stage=$(mktemp -d)
trap 'rm -rf -- "$stage"' EXIT
mapfile -t modes < "$scratch/modes.txt"
(
  cd "$scratch"
  {
    printf '%s\n' modes.txt node-verification.json native-verification.json
    find fixtures -maxdepth 1 -name '*.bin' -type f
    printf '%s\n' browser/{prepare.log,reference-check.log,runners.sha256,toolchain.txt,lean-ready.sha256,input-oracle-check.log,oracle-check.log,modes.txt,node-verification.json,native-verification.json}
    # Retain the JS anchor used by the report checker and the complete reference manifest inputs.
    sed -E 's/^[[:xdigit:]]{64}  /browser\/lean-ready\/web\//' browser/lean-ready.sha256
    printf '%s\n' browser/lean-ready/web/{spreadsheet.rizz,spreadsheet.html,package.json,package-lock.json,vite.config.js}
    find browser/lean-ready/web/src -type f
    for mode in "${modes[@]}"; do
      printf '%s\n' "$mode.inputs.sha256" "$mode/mode.json" "native/$mode/"{build.json,verification.json,production,counted}
      sed -E "s/^[[:xdigit:]]{64}  /$mode\//" "$mode.inputs.sha256"
      printf '%s\n' "browser/$mode".{browser-verification.json,browser-verification.stderr,build.log,bundle-check.log,frontend.sha256,imported-path.txt,imported.sha256,import-check.log,input-check.log,inputs.sha256,sha256}
      printf '%s\n' "browser/$mode/mode.json" "browser/$mode/web/"{spreadsheet.rizz,spreadsheet.html,package.json,package-lock.json,vite.config.js,bench/dense-baseline-replay.mjs,bench/dense-baseline-browser.mjs}
      find "browser/$mode/web/"{src,dist} -type f
    done
  } | LC_ALL=C sort -u > "$stage/files"
  xargs -d '\n' sha256sum < "$stage/files" > "$stage/evidence.sha256"
  tar -czf "$stage/evidence.tar.gz" -T "$stage/files"
)
mkdir "$stage/check"
tar -xzf "$stage/evidence.tar.gz" -C "$stage/check"
(cd "$stage/check" && sha256sum -c "$stage/evidence.sha256") > "$stage/archive-check.log"
python3 "$here/check-inputs.py" "$stage/check" >> "$stage/archive-check.log"
python3 "$repo/experiments/continuation-allocation/measurement/check-verification.py" "$stage/check/browser" "$stage/check/browser/node-verification.json" "${modes[@]}" >> "$stage/archive-check.log"
for mode in "${modes[@]}"; do
  (
    cd "$stage/check/browser/$mode/web"
    sha256sum -c "../../$mode.sha256"
    sha256sum -c "../../$mode.frontend.sha256"
  ) >> "$stage/archive-check.log"
done
for file in evidence.sha256 evidence.tar.gz archive-check.log; do
  cp --no-clobber "$stage/$file" "$here/$file"
done
printf 'Verified %s archive members.\n' "$(wc -l < "$here/evidence.sha256")"

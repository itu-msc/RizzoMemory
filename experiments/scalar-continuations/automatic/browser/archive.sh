#!/usr/bin/env bash
# Preserve the verified browser artifacts, not elapsed benchmark output.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
scratch=$(realpath "${1:?Verified automatic scratch root}")
browser="$scratch/browser"
modes=(original-off original-int automatic-off automatic-int)
for file in evidence.sha256 evidence.tar.gz archive-check.log; do
  test ! -e "$here/$file"
done
stage=$(mktemp -d)
trap 'rm -rf -- "$stage"' EXIT
(
  cd "$browser"
  {
    printf '%s\n' prepare.log reference-check.log runners.sha256 toolchain.txt
    for fusion in 1 0; do
      dst="fusion-$fusion"
      printf '%s\n' "$dst"/{lean-ready.sha256,input-oracle-check.log,oracle-check.log,node-verification.json,native-verification.json}
      for mode in "${modes[@]}"; do
        printf '%s\n' "$dst/$mode".{browser-verification.json,browser-verification.stderr,build.log,bundle-check.log,frontend.sha256,imported-path.txt,imported.sha256,import-check.log,input-check.log,inputs.sha256,sha256}
        printf '%s\n' "$dst/$mode/mode.json" "$dst/$mode/web/"{spreadsheet.rizz,spreadsheet.html,package.json,package-lock.json,vite.config.js,bench/dense-baseline-replay.mjs,bench/dense-baseline-browser.mjs}
        find "$dst/$mode/web/"{src,dist} -type f
      done
    done
  } | LC_ALL=C sort > "$stage/files"
  xargs -d '\n' sha256sum < "$stage/files" > "$stage/evidence.sha256"
  tar -czf "$stage/evidence.tar.gz" -T "$stage/files"
)
mkdir "$stage/check"
tar -xzf "$stage/evidence.tar.gz" -C "$stage/check"
(cd "$stage/check" && sha256sum -c "$stage/evidence.sha256") > "$stage/archive-check.log"
for file in evidence.sha256 evidence.tar.gz archive-check.log; do
  cp --no-clobber "$stage/$file" "$here/$file"
done
printf 'Verified %s archive members.\n' "$(wc -l < "$here/evidence.sha256")"

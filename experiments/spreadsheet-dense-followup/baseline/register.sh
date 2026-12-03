#!/usr/bin/env bash
# Register externally compiled production and counted spreadsheet modules.
# The original artifacts are read-only. The browser build uses the lean-ready frontend.
set -euo pipefail
scratch=$(realpath "${1:?Usage: register.sh SCRATCH MODE MODULE-PATH [SCHEDULER] [FLAGS]}")
mode=${2:?Missing mode name}
source_path=$(realpath "${3:?Missing module directory or file}")
scheduler=${4:-4}
flags=${5:-11}
[[ $mode =~ ^[a-zA-Z0-9][a-zA-Z0-9_-]*$ && $mode != js && $mode != phase-* ]]
[[ $scheduler =~ ^[0-4]$ && $flags =~ ^[0-9]+$ ]]
if [[ -f $source_path ]]; then source_path=$(dirname "$source_path"); fi
if [[ -d "$source_path/web/src/generated" ]]; then source_path="$source_path/web/src/generated"; fi
if [[ -d "$source_path/src/generated" ]]; then source_path="$source_path/src/generated"; fi
artifacts=(spreadsheet.mjs spreadsheet.wasm spreadsheet-counted.mjs spreadsheet-counted.wasm)
for artifact in "${artifacts[@]}"; do test -s "$source_path/$artifact"; done
baseline="$scratch/lean-ready/web"
test -d "$baseline"
(cd "$baseline" && sha256sum -c "$scratch/lean-ready.sha256") >/dev/null
target="$scratch/$mode"
for file in "$target" "$scratch/$mode.sha256" "$scratch/$mode.imported.sha256" "$scratch/$mode.imported-path.txt" "$scratch/$mode.build.log"; do
  test ! -e "$file" || { echo "Registration would overwrite $file" >&2; exit 2; }
done
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
stage=$(mktemp -d "$scratch/.register-$mode.XXXXXX")
trap 'rm -rf -- "$stage"' EXIT
mkdir "$stage/web"
cp -a "$baseline"/{src,bench,tests,*.html,package*.json,vite.config.js,node_modules} "$stage/web/"
(cd "$source_path" && sha256sum "${artifacts[@]}") > "$stage/imported.sha256"
for artifact in "${artifacts[@]}"; do
  # Dereference any input symlink, so later edits elsewhere cannot change this build.
  cp -L "$source_path/$artifact" "$stage/web/src/generated/$artifact"
done
(cd "$stage/web/src/generated" && sha256sum -c "$stage/imported.sha256") >/dev/null
printf '[%s,%s]\n' "$scheduler" "$flags" > "$stage/mode.json"
(cd "$stage/web" && node_modules/.bin/vite build) > "$stage/build.log" 2>&1
diff -r "$baseline/src/spreadsheet" "$stage/web/src/spreadsheet"
cmp "$baseline/spreadsheet.html" "$stage/web/spreadsheet.html"
(cd "$stage/web" && find src/generated dist -type f -print0 | sort -z | xargs -0 sha256sum) > "$stage/manifest"
mkdir "$stage/archive"
mv "$stage/web" "$stage/mode.json" "$stage/archive/"
mv -T "$stage/archive" "$target"
mv "$stage/manifest" "$scratch/$mode.sha256"
mv "$stage/build.log" "$scratch/$mode.build.log"
mv "$stage/imported.sha256" "$scratch/$mode.imported.sha256"
printf '%s\n' "$source_path" > "$scratch/$mode.imported-path.txt"
printf 'Registered %s at %s; run complete verification before timing.\n' "$mode" "$target"

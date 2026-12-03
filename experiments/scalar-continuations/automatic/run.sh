#!/usr/bin/env bash
# Build and verify only. Timing requires a separate quiet window.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
measurement="$repo/experiments/continuation-allocation/measurement"
counts="$repo/experiments/continuation-allocation/counts"
scratch=$(realpath "${1:?Prepared scratch}")
fusion=${2:-1}
[[ $fusion == 0 || $fusion == 1 ]]
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export RZ_HEAP_SCHEDULER=4
export FLAGS="-include $repo/experiments/ho-auto-policy/ho-auto.h -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_DEFER_BLOCKS=1 -DRZ_HEAP_STABLE_TAIL=2 -DRZ_HEAP_CHANNEL_HEADS=0 -DRZ_HEAP_DELAY_FUSION=$fusion"
export REAL_EMCC=$(command -v emcc)
export EMCC="$scratch/emcc-wrapper" RIZZOC="$scratch/compiler-wrapper"
export COMPILER="$scratch/_build/default/src/bin/main.exe"
export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both
unset RIZZO_SCHEDULER EMCC_CFLAGS SHEET_BUILD_DIR SHEET_GENERATED_DIR SHEET_CLOCK_DELTA_WORKLOAD SHEET_CLOCK_DELTA_STATS SHEET_READY_BLOCK_STATS
cat > "$EMCC" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
read -r -a flags <<< "$FLAGS"
printf '%q ' "$REAL_EMCC" "${flags[@]}" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$REAL_EMCC" "${flags[@]}" "$@"
EOF
cat > "$RIZZOC" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
printf '%q ' "$COMPILER" --overwrite-stdpath "$ARCHIVE/src/stdlib" --scalar-continuations "$RIZZO_SCALAR_CONTINUATIONS" "$@" >> "$BUILD_ARGS"
printf '\n' >> "$BUILD_ARGS"
exec "$COMPILER" --overwrite-stdpath "$ARCHIVE/src/stdlib" --scalar-continuations "$RIZZO_SCALAR_CONTINUATIONS" "$@"
EOF
chmod +x "$EMCC" "$RIZZOC"
modes=(original-off original-int automatic-off automatic-int)
ln -s original-off "$scratch/lean-ready"
for mode in "${modes[@]}"; do
  export ARCHIVE="$scratch/$mode" BUILD_ARGS="$scratch/$mode.args" RIZZO_TYPED_BACKEND="${mode##*-}"
  export RIZZO_SCALAR_CONTINUATIONS=off
  [[ $mode != automatic-* ]] || export RIZZO_SCALAR_CONTINUATIONS=int
  echo '[4,11]' > "$ARCHIVE/mode.json"
  printf 'compiler reuse=hybrid perceus=off list=both typed=%s scalar=%s\n' "$RIZZO_TYPED_BACKEND" "$RIZZO_SCALAR_CONTINUATIONS" > "$BUILD_ARGS"
  cp "$ARCHIVE/web/.build/spreadsheet.c" "$ARCHIVE/prebuild.c"
  (cd "$ARCHIVE/web" && bash build-spreadsheet.sh) > "$scratch/$mode.build.log" 2>&1
  cmp "$ARCHIVE/prebuild.c" "$ARCHIVE/web/.build/spreadsheet.c"
  python3 "$measurement/native.py" "$scratch" build "$mode" "$ARCHIVE" --delay-fusion "$fusion"
  (cd "$ARCHIVE" && find src/runtime src/stdlib web/src/spreadsheet -type f -print0 | sort -z | xargs -0 sha256sum; sha256sum web/spreadsheet.rizz web/spreadsheet-host.c web/.build/spreadsheet*.c web/src/generated/spreadsheet*.{mjs,wasm}) > "$scratch/$mode.inputs.sha256"
done
python3 "$measurement/native.py" "$scratch" verify "$scratch/native-verification.json" "${modes[@]}"
cp "$repo/experiments/spreadsheet-dense-followup/baseline/replay.mjs" "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs"
SHEET_MODES=js,original-off,original-int,automatic-off,automatic-int node "$scratch/lean-ready/web/bench/dense-baseline-replay.mjs" verify-node > "$scratch/node-verification.json"
for mode in "${modes[@]}"; do
  python3 "$here/../clone/profile.py" "$scratch/profile-$mode" --archive "$scratch/$mode" --profile lean-ready --delay-fusion "$fusion"
  python3 "$counts/profile-run.py" "$scratch" "$scratch/profile-$mode"
done

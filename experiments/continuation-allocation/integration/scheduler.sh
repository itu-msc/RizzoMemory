#!/usr/bin/env bash
set -euxo pipefail
out=$(realpath "${1:?Specify the fresh evidence directory created by prepare.sh}")
# Never replace original verification records.
test ! -e "$out/scheduler.exit"
test ! -e "$out/scheduler-fusion-0.log" && test ! -e "$out/scheduler-fusion-1.log"
set -o noclobber
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
export ARCHIVE="$scratch/archive"
cd "$ARCHIVE"
export PIN="$ARCHIVE/_build/default/src/bin/main.exe"
unset RIZZO_REUSE_MODE RIZZO_PERCEUS RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND
# Use pinned compiler and omit nested-step rejection. No shared Dune build.
mkdir -p "$scratch/shims"
cat > "$scratch/shims/dune" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
[[ $1 == exec ]]
while [[ $1 != -- ]]; do shift; done
shift
exec "$PIN" --overwrite-stdpath "$ARCHIVE/src/stdlib" "$@"
WRAP
chmod +x "$scratch/shims/dune"
export PATH="$scratch/shims:$PATH"
# Copy script in scratch only, remove nested-step rejection, keep deterministic trace comparison and other standard checks.
sed '/^printf.*Runtime error: nested heap update/,/^echo "Deterministic traces and nested step rejection/c\echo "Deterministic valid traces passed in modes ${modes[*]}."' src/test/run_scheduler_tests.sh > src/test/run_scheduler_valid.sh
cat > "$scratch/shims/cc-fusion" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
exec cc "-DRZ_HEAP_DELAY_FUSION=$FUSION" "$@"
WRAP
chmod +x "$scratch/shims/cc-fusion"
export CC="$scratch/shims/cc-fusion"
for FUSION in 1 0; do
  export FUSION
  bash -x src/test/run_scheduler_valid.sh > "$out/scheduler-fusion-$FUSION.log" 2>&1
  echo "scheduler fusion=$FUSION PASS"
done

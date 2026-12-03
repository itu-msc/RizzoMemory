#!/usr/bin/env bash
# Copy only the existing verified baselines into a fresh scratch.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
prior=${BASELINE_SCRATCH:-/tmp/rizzo-spreadsheet-dense-baseline.wtSFYy}
scratch=$(realpath "${1:?Usage: prepare.sh NEW-NONEXISTENT-SCRATCH}")
mkdir "$scratch"
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
for mode in lean-scan lean-ready lean-delta; do
  (cd "$prior/$mode/web" && sha256sum -c "$prior/$mode.sha256") > "$scratch/$mode.prior-check.log"
  cp -a "$prior/$mode" "$scratch/"
  cp "$prior/$mode."{args,sha256,browser-verification.json} "$scratch/"
  (cd "$scratch/$mode/web" && sha256sum -c "$scratch/$mode.sha256") > "$scratch/$mode.copy-check.log"
done
cmp <(gzip -dc "$here/../../spreadsheet-dense-followup/baseline/verification-combined.json.gz") "$prior/verification-combined.json"
cp "$prior/verification-combined.json" "$scratch/baseline-verification.json"
python3 "$here/check-verification.py" "$scratch" "$scratch/baseline-verification.json" lean-scan lean-ready lean-delta
mkdir "$scratch/fixtures"
node "$here/oracle.mjs" "$scratch/lean-ready/web" "$scratch/fixtures"
for mode in lean-scan lean-ready lean-delta; do
  python3 "$here/native.py" "$scratch" build "$mode" "$scratch/$mode"
done
python3 "$here/native.py" "$scratch" verify "$scratch/native-baseline-verification.json" lean-scan lean-ready lean-delta
printf '%s\n' "$scratch"

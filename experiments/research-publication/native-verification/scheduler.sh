#!/usr/bin/env bash
set -uo pipefail
repo=$(git rev-parse --show-toplevel)
out="$repo/experiments/research-publication/native-verification"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
root="$scratch/07cd286"
export PIN="$root/_build/default/src/bin/main.exe"
mkdir -p "$scratch/scheduler-bin"
cat > "$scratch/scheduler-bin/dune" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
[[ $1 == exec ]]
while [[ $1 != -- ]]; do shift; done
shift
exec "$PIN" "$@"
WRAP
cat > "$scratch/scheduler-bin/cc" <<'WRAP'
#!/usr/bin/env bash
set -euo pipefail
if [[ "$PROFILE" == dense ]]; then
  exec /usr/bin/gcc -DRZ_HEAP_DELAY_FUSION=1 -DRZ_HEAP_TAIL_REPLACEMENT=1 -include "$HO_HEADER" "$@"
else
  exec /usr/bin/gcc "$@"
fi
WRAP
chmod +x "$scratch/scheduler-bin/"{dune,cc}
export PATH="$scratch/scheduler-bin:$PATH"
export CC="$scratch/scheduler-bin/cc"
export HO_HEADER="$root/experiments/ho-auto-policy/ho-auto.h"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS RIZZO_SCALAR_CONTINUATIONS
# Preserve hashes before the canonical test overwrites its trace files for
# the next seed. Only diagnostics/evidence additions, not test selection.
python3 - "$root" <<'PY'
from pathlib import Path
import sys
p=Path(sys.argv[1])/"src/test/run_scheduler_tests.sh"
s=p.read_text().replace('compare_traces\nprintf', 'compare_traces\nsha256sum "$tmp"/trace-* "$tmp"/effect-* "$tmp"/*.c\nprintf')
s=s.replace('    compare_traces "$seed" "$steps"', '    compare_traces "$seed" "$steps"\n    sha256sum "$tmp"/trace-*')
p.with_name("run_scheduler_publication.sh").write_text(s)
PY
cd "$root"
for PROFILE in default dense; do
  export PROFILE
  if [[ $PROFILE == dense ]]; then
    export RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=both-stores RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=int RIZZO_SCALAR_CONTINUATIONS=int
  fi
  for mode in production sanitize; do
    bash -x src/test/run_scheduler_publication.sh --"$mode" > "$out/scheduler-$PROFILE-$mode.log" 2>&1
    echo "$?" > "$out/scheduler-$PROFILE-$mode.exit"
  done
done

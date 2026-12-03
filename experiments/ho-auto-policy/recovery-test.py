#!/usr/bin/env python3
"""Exercise the supplemental browser script's backup/restore in temporary dirs."""
from pathlib import Path
import subprocess
import tempfile

script = (Path(__file__).parent / "wasm-web-scheduler.sh").read_text()
block = script[script.index('d=$(mktemp -d "$root/web/'):script.index("unset SHEET_BUILD_DIR")]
for state in ("both", "missing-generated", "failed-second-move"):
    with tempfile.TemporaryDirectory(prefix="ho-recovery-") as tmp:
        root = Path(tmp)
        (root / "web/.build").mkdir(parents=True)
        (root / "web/.build/witness").write_text("build original")
        if state != "missing-generated":
            (root / "web/src/generated").mkdir(parents=True)
            (root / "web/src/generated/witness").write_text("generated original")
        else:
            (root / "web/src").mkdir()
        # Fail only the second source move, not restoration.
        fail = '''mv() {
    if [[ "$2" == web/src/generated ]]; then return 17; fi
    command mv "$@"
}
''' if state == "failed-second-move" else ""
        code = "set -euo pipefail\nroot=$PWD\n" + fail + block + '''
mkdir -p web/.build web/src/generated
printf new >web/.build/new
printf new >web/src/generated/new
exit 19
'''
        result = subprocess.run(["bash", "-c", code], cwd=root, capture_output=True, text=True)
        assert result.returncode == (17 if state == "failed-second-move" else 19)
        assert (root / "web/.build/witness").read_text() == "build original"
        assert not (root / "web/.build/new").exists()
        if state != "missing-generated":
            assert (root / "web/src/generated/witness").read_text() == "generated original"
            assert not (root / "web/src/generated/new").exists()
        else:
            assert not (root / "web/src/generated").exists()
        assert not list((root / "web").glob(".ho-backup.*"))
        print(state, "PASS", result.returncode)

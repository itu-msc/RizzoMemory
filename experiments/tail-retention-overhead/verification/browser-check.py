#!/usr/bin/env python3
"""Bind exact browser artifacts to the earlier native/Node and DOM reports."""
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
s = Path(sys.argv[1]).resolve()
p = Path("/tmp/rizzo-tail-automatic.MVgMNq")
b = s / "browser"
here = Path(__file__).resolve().parent
repo = here.parents[2]
read = lambda f: json.loads(f.read_text())
sha = lambda f: hashlib.sha256(f.read_bytes()).hexdigest()
modes = (b / "modes.txt").read_text().splitlines()
assert modes == ["product-scan", "ready-f1-t0", "ready-f1-t1", "scan-f1-t0", "scan-f1-t1", "ready-f1-a", "ready-f1-b", "scan-f1-a", "scan-f1-b"]
assert (b / "timing-modes.txt").read_text().splitlines() == ["product-scan", "ready-f1-t0", "ready-f1-t1", "ready-f1-b", "scan-f1-t0", "scan-f1-t1", "scan-f1-b"]
n, prior_n = read(s / "node-verification.json"), read(p / "node-verification.json")
native, prior_native = read(s / "native-verification.json"), read(p / "native-verification.json")
assert native["fixtures"] == prior_native["fixtures"]
for name, h in native["fixtures"].items():
    assert sha(s / "fixtures" / name) == h
js = n["production"]["js"]
for phase in ("production", "counted"):
    for key in ("events", "lifetimes", "sha256", "artifact"):
        assert n[phase]["js"][key] == prior_n[phase]["js"][key]
combined = {phase: {"js": n[phase]["js"]} for phase in n}
for m in modes:
    root = p if m == "product-scan" else s
    for manifest in (f"{m}.sha256", f"{m}.frontend.sha256"):
        subprocess.run(["sha256sum", "-c", str(b / manifest)], cwd=b / m / "web", check=True, stdout=subprocess.DEVNULL)
    for line in (b / f"{m}.inputs.sha256").read_text().splitlines():
        h, path = line.split("  ", 1)
        assert sha(root / m / path) == h
    selected_native = prior_native if m == "product-scan" else native
    build = selected_native["builds"][m]
    for phase, h in build["binaries"].items():
        assert sha(root / "native" / m / phase) == h
    assert len(selected_native["cases"]) == 10
    for case in selected_native["cases"]:
        for phase in ("production", "counted"):
            assert case["results"][m][phase]["disposed"]
    for phase in ("production", "counted"):
        name = "spreadsheet" if phase == "production" else "spreadsheet-counted"
        for ext in ("mjs", "wasm"):
            path = f"web/src/generated/{name}.{ext}"
            assert sha(root / m / path) == sha(b / m / path)
        combined[phase][m] = (prior_n if m == "product-scan" else n)[phase][m]
    for f in (b / m / "web/src").rglob("*"):
        if f.is_file() and "generated" not in f.relative_to(b / m / "web/src").parts:
            assert sha(f) == sha(b / "lean-ready/web/src" / f.relative_to(b / m / "web/src"))
    report = read(b / f"{m}.browser-verification.json")
    assert not (b / f"{m}.browser-verification.stderr").read_text()
    assert "wasmSha256" not in report["js"]
    assert report["js"]["chromium"] == report["wasm"]["chromium"] == "159.0.8154.6"
    assert read(b / m / "mode.json") == read(root / m / "mode.json")
out = b / "node-verification.json"
serialized = json.dumps(combined, indent=2) + "\n"
if out.exists():
    assert out.read_text() == serialized
else:
    out.write_text(serialized)
subprocess.run(["python3", str(repo / "experiments/continuation-allocation/measurement/check-verification.py"), str(b), str(out), *modes], check=True)
print("Verified 9 bundles, 4 new and 5 pinned controls; 344 DOM batches per JS/Wasm engine.")

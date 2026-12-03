#!/usr/bin/env python3
"""Bind prior or new oracle reports to exactly the selected modules and JS."""
import hashlib
import json
from pathlib import Path
import sys

scratch, report = map(Path, sys.argv[1:3])
modes = sys.argv[3:]
sha = lambda path: hashlib.sha256(path.read_bytes()).hexdigest()
digest = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
dom_digest = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
verification = json.loads(report.read_text())
for phase in ["production", "counted"]:
    for mode in ["js", *modes]:
        entry = verification[phase][mode]
        assert (entry["events"], entry["lifetimes"], entry["sha256"]) == (970, 20, digest)
        path = (scratch / "lean-ready/web/src/spreadsheet/js-engine.js" if mode == "js"
                else scratch / mode / "web/src/generated" /
                ("spreadsheet.wasm" if phase == "production" else "spreadsheet-counted.wasm"))
        assert entry["artifact"] == sha(path), (phase, mode)
for mode in modes:
    browser = json.loads((scratch / f"{mode}.browser-verification.json").read_text())
    for engine in ["js", "wasm"]:
        assert (browser[engine]["batches"], browser[engine]["sha256"]) == (344, dom_digest)
    assert browser["wasm"]["wasmSha256"] == sha(scratch / mode / "web/src/generated/spreadsheet.wasm")
print("Oracle reports match JS and all selected production/counting Wasm artifacts.")

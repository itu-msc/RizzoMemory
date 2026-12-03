#!/usr/bin/env python3
"""Select baseline and newly verified variants without rerunning old oracles."""
import json
from pathlib import Path
import sys

scratch, out = map(Path, sys.argv[1:3])
modes = sys.argv[3:]
assert len(set(modes)) == len(modes) and "js" not in modes
base = json.loads((scratch / "baseline-verification.json").read_text())
merged = {phase: {"js": base[phase]["js"]} for phase in ["production", "counted"]}
for mode in modes:
    report = base if mode in ["lean-scan", "lean-ready", "lean-delta"] else json.loads(
        (scratch / f"{mode}.node-verification.json").read_text())
    for phase in merged:
        assert report[phase]["js"] == base[phase]["js"]
        merged[phase][mode] = report[phase][mode]
with out.open("x") as file:
    json.dump(merged, file, indent=2)
    file.write("\n")

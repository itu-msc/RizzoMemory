#!/usr/bin/env python3
"""Compact exact count/verification evidence, without any timing samples."""
import json
import pathlib
import sys

scratch = pathlib.Path(sys.argv[1])
report = json.loads((scratch / "verification.json").read_text())
counted = report["counted"]
reference = counted["js"]["counts"]
formula_keys = (
    "effective", "published", "steps", "derivedComputations", "leftComputations",
    "rightComputations", "diamondComputations", "selectedComputations",
    "childComputations", "denseComputations",
)
out = {"seed": "0x9b3472a1", "oracle": [], "modes": {}}
for case in reference:
    out["oracle"].append({
        "rows": case["rows"], "scenario": case["scenario"],
        "batches": [{"batch": batch["batch"], **{k: batch[k] for k in formula_keys}}
                    for batch in case["batches"]],
        "totals": {k: case["totals"][k] for k in formula_keys},
    })
for mode, data in counted.items():
    cases = []
    for case, expected in zip(data["counts"], reference, strict=True):
        assert (case["rows"], case["scenario"]) == (expected["rows"], expected["scenario"])
        for batch, expected_batch in zip(case["batches"], expected["batches"], strict=True):
            assert batch["batch"] == expected_batch["batch"]
            assert all(batch[k] == expected_batch[k] for k in formula_keys), (mode, case["scenario"])
        cases.append({
            "rows": case["rows"], "scenario": case["scenario"],
            "initial": case["initial"], "totals": case["totals"],
            "scannedNodesByBatch": [batch["scannedNodes"] for batch in case["batches"]],
        })
    entry = {
        "production": {k: v for k, v in report["production"][mode].items() if k not in ("capacity", "schedulerIndex")},
        "counted": {k: v for k, v in data.items() if k not in ("counts", "capacity", "schedulerIndex")},
        "counts": cases,
    }
    if mode != "js":
        entry["browser"] = json.loads((scratch / f"{mode}.browser-verification.json").read_text())
        path = scratch / f"{mode}.phase-dom-verification.json"
        if path.exists():
            entry["phaseDom"] = json.loads(path.read_text())
    out["modes"][mode] = entry
json.dump(out, sys.stdout, separators=(",", ":"))
print()

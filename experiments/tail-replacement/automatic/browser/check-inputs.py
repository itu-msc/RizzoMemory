#!/usr/bin/env python3
"""Check the exact native, JS and Wasm artifacts behind the oracle reports."""
import hashlib
import json
from pathlib import Path
import sys

scratch = Path(sys.argv[1]).resolve()
modes = ["product-ready", "product-scan", "ready-f1-t0", "ready-f1-t1",
         "scan-f1-t0", "scan-f1-t1", "ready-f0-t0", "ready-f0-t1"]
assert (scratch / "modes.txt").read_text().splitlines() == modes
digest = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
sha = lambda path: hashlib.sha256(path.read_bytes()).hexdigest()
read_json = lambda path: json.loads(path.read_text())
oracle = read_json(scratch / "node-verification.json")
native = read_json(scratch / "native-verification.json")
assert native["phase"] == "verify"
scenarios = {"dense": (12, 1), "sparse": (64, 1), "switch": (32, 2),
             "churn": (32, 1), "diamond": (32, 1)}
fixtures = {f"{rows}-{scenario}.bin" for rows in [128, 1280] for scenario in scenarios}
assert set(native["fixtures"]) == fixtures
assert {case["fixture"] for case in native["cases"]} == fixtures
assert len(native["cases"]) == len(fixtures)
for fixture, hash_value in native["fixtures"].items():
    assert sha(scratch / "fixtures" / fixture) == hash_value
assert set(native["builds"]) == set(modes)
for mode in modes:
    path = scratch / mode
    assert sha(path / "web/spreadsheet.rizz") == sha(scratch / "product-ready/web/spreadsheet.rizz")
    manifest = {}
    for line in (scratch / f"{mode}.inputs.sha256").read_text().splitlines():
        hash_value, file = line.split("  ", 1)
        assert sha(path / file) == hash_value, (mode, file)
        manifest[file] = hash_value
    build = native["builds"][mode]
    assert build == read_json(scratch / "native" / mode / "build.json")
    fusion = int("-f1-" in mode)
    expected_mode = (0, 1) if "scan" in mode else (4, 11)
    assert tuple(read_json(path / "mode.json")) == expected_mode
    assert build["delayFusion"] == fusion
    assert (build["scheduler"], build["flags"]) == expected_mode
    verification = read_json(scratch / "native" / mode / "verification.json")
    assert verification["fixtures"] == native["fixtures"]
    assert verification["builds"] == {mode: build}
    assert {case["fixture"]: case["results"] for case in verification["cases"]} == {
        case["fixture"]: case["results"][mode] for case in native["cases"]}
    for file, hash_value in build["inputs"].items():
        assert manifest[file] == hash_value
    for phase in ["production", "counted"]:
        assert sha(scratch / "native" / mode / phase) == build["binaries"][phase]
        entry = oracle[phase][mode]
        assert (entry["events"], entry["lifetimes"], entry["sha256"]) == (970, 20, digest)
        file = "web/src/generated/spreadsheet" + ("-counted" if phase == "counted" else "") + ".wasm"
        assert entry["artifact"] == manifest[file]
    for case in native["cases"]:
        expected = scenarios[case["fixture"].split("-")[1].removesuffix(".bin")]
        for phase in ["production", "counted"]:
            result = case["results"][mode][phase]
            assert (result["scheduler"], result["flags"]) == expected_mode
            assert (result["verifiedBatches"], result["verifiedResetBatches"]) == expected
            assert result["disposed"]
for phase in ["production", "counted"]:
    assert set(oracle[phase]) == {"js", *modes}
    entry = oracle[phase]["js"]
    assert (entry["events"], entry["lifetimes"], entry["sha256"]) == (970, 20, digest)
    assert entry["artifact"] == sha(scratch / "product-ready/web/src/spreadsheet/js-engine.js")
print("Native and Node oracle reports match all eight immutable input manifests.")

#!/usr/bin/env python3
"""Check retained spreadsheet reports and print recomputed statistics as JSON.

No benchmark execution or external dependencies.
"""
import hashlib
import json
import math
from pathlib import Path
from statistics import median

ROOT = Path(__file__).resolve().parent
MODES = ("published-scan", "published-ready", "lean-ready")
ENGINES = ("js", *MODES)
SIZES = (128, 1280)
TRACES = {
    "sparse": (64, 68),
    "dense": (12, 13),
    "switch": (32, 96),
    "churn": (32, 72),
    "diamond": (32, 64),
}
CASES = [(rows, scenario) for rows in SIZES for scenario in TRACES]
PUBS = dict(zip(CASES, (3, 11, 4, 20, 3, 2, 11, 1, 0, 0)))
ORACLE = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM_ORACLE = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"


def read(name):
    return json.loads((ROOT / name).read_text())


def near(a, b):
    assert math.isclose(a, b, rel_tol=0, abs_tol=1e-6), (a, b)


def stats(record, count):
    samples = record["samples"]
    assert len(samples) == count
    result = {}
    for key, reported in record["summary"].items():
        values = sorted(sample[key] for sample in samples)
        assert all(math.isfinite(x) and x >= 0 for x in values), key
        calculated = {"median": median(values), "p95": values[math.ceil(count * .95) - 1]}
        for field, value in calculated.items():
            near(value, reported[field])
        result[key] = calculated
    return result


def check_cases(report, browser=False):
    assert [(c["rows"], c["scenario"]) for c in report["cases"]] == CASES
    for case in report["cases"]:
        keys = ("batchesPerReplay", "actionsPerReplay") if browser else ("batches", "actions")
        assert tuple(case[k] for k in keys) == TRACES[case["scenario"]]
    meta = report["metadata"]
    assert meta["warmSamples"] == 21 and meta["preconditionReplays"] == 3
    assert meta["seed"] == 0x9B3472A1 and meta["visibleRows"] == 12


def check_bridge(record):
    for sample in record["samples"]:
        near(sample["core"] + sample["bridge"], sample["total"])


def case_key(case):
    return f'{case["rows"]}/{case["scenario"]}'


def manifest(mode, phase=False):
    suffix = ".phase" if phase else ""
    return {path: digest for digest, path in (
        line.split(maxsplit=1) for line in (ROOT / f"verification/{mode}{suffix}.sha256").read_text().splitlines()
    )}


def main():
    output = {"node": {}, "browser": {}, "phases": {}, "startup": {}, "inputs": {}, "resources": {}, "profiles": {}}
    node = read("results/node-timings.json")
    check_cases(node)
    assert node["metadata"]["coldSamples"] == 7
    for case in node["cases"]:
        assert list(case["engines"]) == list(ENGINES)
        output["node"][case_key(case)] = {}
        for engine, record in case["engines"].items():
            check_bridge(record["warm"])
            for s in record["cold"]["samples"]:
                near(s["firstCore"] + s["firstBridge"], s["firstTotal"])
                near(s["load"] + s["setup"] + s["firstTotal"], s["throughFirst"])
            output["node"][case_key(case)][engine] = {k: stats(v, 21 if k == "warm" else 7) for k, v in record.items()}

    for mode in MODES:
        browser = read(f"results/{mode}.browser-first.json")
        phase = read(f"results/{mode}.phase-timings.json")
        check_cases(browser, browser=True)
        check_cases(phase)
        assert browser["metadata"]["inputSamples"] == 21 and browser["metadata"]["preconditionInputs"] == 3
        assert phase["metadata"]["coldSamples"] == 7
        prod, instr = manifest(mode), manifest(mode, True)
        wasm_hash = prod["src/generated/spreadsheet.wasm"]
        for part in ("mjs", "wasm"):
            name = f"src/generated/spreadsheet.{part}"
            assert node["metadata"]["artifacts"][mode][part] == prod[name]
            if name in instr:
                assert prod[name] == instr[name]
        assert wasm_hash == phase["metadata"]["wasmSha256"]
        for report, files in ((browser, prod), (phase, instr)):
            assert report["metadata"]["distSpreadsheetHtmlSha256"] == files["dist/spreadsheet.html"]
            assert wasm_hash == next(v for k, v in files.items() if k.startswith("dist/assets/spreadsheet-") and k.endswith(".wasm"))
            assert report["metadata"]["visibleCells"] == 96
        verification = read(f"verification/{mode}.browser-verification.json")
        assert verification == read(f"verification/{mode}.phase-dom-verification.json")
        for engine, record in verification.items():
            assert record["batches"] == 344 and record["sha256"] == DOM_ORACLE
            assert record.get("wasmSha256") == (wasm_hash if engine == "wasm" else None)
        assert read(f"verification/{mode}.phase-verification.json") == {
            "startupCases": 4, "replayCases": 20, "wasmSha256": wasm_hash, "verified": True
        }
        assert "8 passed" in (ROOT / f"verification/{mode}.playwright.log").read_text()
        output["browser"][mode] = {}
        output["phases"][mode] = {}
        for category, report in (("browser", browser), ("phases", phase)):
            for case in report["cases"]:
                key = case_key(case)
                output[category][mode][key] = {}
                assert set(case["engines"]) == {"js", "wasm"}
                for engine, record in case["engines"].items():
                    if category == "browser":
                        record = record["warm"]
                    else:
                        for sample in record["samples"]:
                            near(sample["dom"], sample["subscriber"] + sample["controls"])
                            near(sample["total"], sum(sample[k] for k in ("preparation", "core", "projection", "publication", "dom", "other")))
                            assert sample["published"] == PUBS[(case["rows"], case["scenario"])]
                    check_bridge(record)
                    output[category][mode][key][engine] = stats(record, 21)
        output["inputs"][mode] = {}
        assert [(c["rows"], c["edit"]) for c in browser["inputs"]] == [(r, e) for r in SIZES for e in ("A1", "global")]
        for case in browser["inputs"]:
            key = f'{case["rows"]}/{case["edit"]}'
            output["inputs"][mode][key] = {}
            for engine, record in case["engines"].items():
                check_bridge(record)
                output["inputs"][mode][key][engine] = stats(record, 21)
        output["profiles"][mode] = browser["profile"]
        for profile in browser["profile"]["engines"].values():
            assert sum(profile["leafSampleCategories"].values()) == profile["samples"]
        output["startup"][mode] = {}
        output["resources"][mode] = {}
        assert [c["rows"] for c in phase["startup"]] == list(SIZES)
        for case in phase["startup"]:
            rows = case["rows"]
            output["startup"][mode][rows] = {}
            for engine, record in case["engines"].items():
                output["startup"][mode][rows][engine] = stats(record, 7)
                for sample in record["samples"]:
                    assert sample["rows"] == rows and sample["engine"] == engine
                    assert len(sample["navigation"]) == 1
                    near(sample["initialSetup"] + sample["loadEnd"], sample["initialReady"])
                    assert sample["initialReady"] >= sample["loadEnd"] >= sample["loadStart"]
                    if engine == "wasm":
                        near(sample["loadEnd"] - sample["loadStart"], sample["wasmLoad"])
                        assert len(sample["wasmResources"]) == 1
                        assert sample["wasmResources"][0]["decodedBodySize"] == phase["metadata"]["wasmBytes"]
                        assert sample["linearMemoryBytes"] == 16908288
                    else:
                        assert sample["wasmResources"] == [] and sample["linearMemoryBytes"] is None and sample["wasmLoad"] == 0
                if engine == "wasm":
                    resources = [s["wasmResources"][0] for s in record["samples"]]
                    output["resources"][mode][rows] = {
                        k: {"median": median(r[k] for r in resources), "min": min(r[k] for r in resources), "max": max(r[k] for r in resources)}
                        for k in ("transferSize", "encodedBodySize", "decodedBodySize", "duration")
                    }

    oracle = read("verification/node-verification.json")
    for kind, records in oracle.items():
        assert set(records) == set(ENGINES)
        for engine, record in records.items():
            assert (record["events"], record["lifetimes"], record["sha256"]) == (970, 20, ORACLE)
            if kind == "production" and engine != "js":
                assert len(record["capacity"]) == 10
                for sample in record["capacity"]:
                    assert all(sample[k] == 16908288 for k in ("started", "finished", "disposed"))
    assert oracle["counted"]["published-ready"]["schedulerIndex"] == oracle["counted"]["lean-ready"]["schedulerIndex"]
    output["verification"] = oracle
    evidence = [*ROOT.glob("results/*.json"), *ROOT.glob("verification/*.json"), *ROOT.glob("verification/*.sha256"),
                *ROOT.glob("verification/*.sizes.txt"), *ROOT.glob("verification/*.playwright.log")]
    output["evidenceSha256"] = {str(path.relative_to(ROOT)): hashlib.sha256(path.read_bytes()).hexdigest() for path in sorted(evidence)}
    print(json.dumps(output, indent=2))


if __name__ == "__main__":
    main()

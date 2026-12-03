#!/usr/bin/env python3
"""Recompute replay statistics and ratios from retained samples, with no timing runs.

Run from any directory: python3 path/to/analyze.py > path/to/summary.json
"""
from hashlib import sha256
from itertools import permutations
from pathlib import Path
import gzip
import json
import math
import statistics

ROOT = Path(__file__).resolve().parent


def metrics(samples, stored, browser, batches):
    values = [sample["sum"] if browser else sample for sample in samples]
    assert len(values) == 21
    result = {}
    for name, reported in stored.items():
        ordered = sorted(value[name] for value in values)
        if name != "outer":
            for sample, value in zip(samples, values):
                assert len(sample["batches"]) == batches
                assert math.isclose(
                    value[name], sum(batch[name] for batch in sample["batches"]),
                    rel_tol=1e-10, abs_tol=1e-10
                ), name
        result[name] = {
            "median": statistics.median(ordered),
            "p95": ordered[math.ceil(.95 * len(ordered)) - 1],
        }
        assert result[name] == reported, (name, result[name], reported)
    return result


def ratio(numerator, denominator):
    return {
        metric: numerator[metric]["median"] / denominator[metric]["median"]
        if denominator[metric]["median"] else None
        for metric in numerator.keys() & denominator.keys()
        if metric != "published"
    }


def main():
    sets = {name: {} for name in ("node", "browser-fixed", "browser-reverse", "phase")}
    sources = {}
    oracle = json.loads((ROOT.parent / "baseline/verification-summary.json").read_text())
    oracle_cases = {f"{c['rows']}/{c['scenario']}": c for c in oracle["oracle"]}
    verification = json.loads(gzip.decompress(
        (ROOT.parent / "baseline/verification-combined.json.gz").read_bytes()))
    expected_traces = {}
    hashes = {}
    for path in sorted(ROOT.glob("*.json.gz")):
        raw = gzip.decompress(path.read_bytes())
        data = json.loads(raw)
        meta = data["metadata"]
        assert meta["warmSamples"] == 21
        assert meta["seed"] == 2603905697
        assert meta["preconditionReplays"] == 3
        sources[path.name] = {"sha256": sha256(path.read_bytes()).hexdigest(),
                              "metadata": meta}
        if "node" in path.name:
            kind = "node"
            hashes.update(meta["artifacts"])
        elif ".phase-" in path.name:
            kind = "phase"
        elif "-reverse." in path.name:
            kind = "browser-reverse"
        else:
            kind = "browser-fixed"
        for case in data["cases"]:
            key = f"{case['rows']}/{case['scenario']}"
            assert case["trace"] == [b["batch"] for b in oracle_cases[key]["batches"]]
            expected = (case["trace"], case["reset"])
            assert expected_traces.setdefault(key, expected) == expected
            case_out = sets[kind].setdefault(key, {})
            if kind == "node":
                for mode, engine in case["engines"].items():
                    warm = engine["warm"]
                    assert mode not in case_out
                    case_out[mode] = {
                        "source": path.name,
                        "stats": metrics(warm["samples"], warm["summary"], False,
                                         len(case["trace"])),
                    }
            else:
                mode = meta["mode"]
                assert mode not in case_out
                for engine in ("js", "wasm"):
                    record = case["engines"][engine]
                    name = mode if engine == "wasm" else f"js@{mode}"
                    case_out[name] = {
                        "source": path.name,
                        "stats": metrics(record["samples"], record["summary"], True,
                                         len(case["trace"])),
                    }
    for source in sources.values():
        meta = source["metadata"]
        if "mode" in meta:
            assert hashes[meta["mode"]]["wasm"] == meta["wasmSha256"]
            assert hashes[meta["mode"]]["mjs"] == meta["loaderSha256"]
    for mode, artifact in hashes.items():
        assert verification["production"][mode]["artifact"] == artifact["wasm"]
    for build in verification.values():
        for mode in ["js", *hashes]:
            report = build[mode]
            assert report["events"] == 970 and report["lifetimes"] == 20
            assert report["sha256"] == "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
    comparisons = {}
    for kind, cases in sets.items():
        comparisons[kind] = {}
        for key, modes in cases.items():
            wasm = [mode for mode in modes if not mode.startswith("js")]
            comparisons[kind][key] = {
                "mode_over_mode": {
                    f"{a}/{b}": ratio(modes[a]["stats"], modes[b]["stats"])
                    for a, b in permutations(wasm, 2)
                },
                "wasm_over_matched_js": {
                    mode: ratio(modes[mode]["stats"],
                                modes["js" if kind == "node" else f"js@{mode}"]["stats"])
                    for mode in wasm
                },
            }
    return {"method": {
        "unit": "ms per replay, except published count",
        "samples": 21,
        "p95": "nearest rank, 20th ordered value",
        "ratios": "ratio of independently computed medians, not median of paired ratios; "
                  "numerator over denominator; null for zero denominator",
        "browser": "JS is matched within each mode bundle; cross-mode samples are not paired",
        "node": "engine order rotates; cold results are absent",
        "phase": "separate instrumented frontend, no cross-report subtraction",
    }, "sources": sources, "oracle_totals": {
        key: case["totals"] for key, case in oracle_cases.items()
    }, "statistics": sets, "ratios": comparisons}


if __name__ == "__main__":
    print(json.dumps(main(), indent=2, sort_keys=True, allow_nan=False))

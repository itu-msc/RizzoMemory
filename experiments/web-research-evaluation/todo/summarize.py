#!/usr/bin/env python3
"""Summarize retained raw todo samples without running a browser."""
import json
import math
from collections import defaultdict
from pathlib import Path
from statistics import median

ROOT = Path(__file__).resolve().parent
LABELS = ("baseline", "candidate")


def read(label, name):
    return json.loads((ROOT / f"{label}-{name}.json").read_text())


def stats(values):
    ordered = sorted(values)
    n = len(ordered)
    quantile = lambda p: ordered[math.ceil(p * n) - 1]
    return {
        "n": n, "min": ordered[0], "p25": quantile(.25),
        "median": median(ordered), "p75": quantile(.75),
        "p95": quantile(.95), "max": ordered[-1],
        "over16_7ms": sum(v > 16.7 for v in ordered),
    }


def summarize_actions(samples):
    return {
        action: {key: stats([sample[key] for sample in rows])
                 for key in rows[0] if key != "type"}
        for action, rows in samples.items()
    }


def case_key(case):
    return f"{case['count']}/{case['renderer']}"


def timing(label):
    pooled = defaultdict(lambda: defaultdict(list))
    blocks = {}
    for block in (1, 2):
        cases = {}
        for case in read(label, f"timing-block{block}")["cases"]:
            key = case_key(case)
            samples = case["samples"]
            assert all(len(rows) == case["repetitions"] for rows in samples.values())
            for action, rows in samples.items():
                pooled[key][action].extend(rows)
            cases[key] = {
                "meta": {k: v for k, v in case.items() if k not in ("samples", "summary")},
                "actions": summarize_actions(samples),
            }
        blocks[str(block)] = cases
    return {"blocks": blocks,
            "pooled": {key: summarize_actions(samples) for key, samples in pooled.items()}}


def startup(label):
    cases = {}
    for case in read(label, "startup")["cases"]:
        samples = case["samples"]
        assert all(sample["rows"] == case["count"] for sample in samples)
        resources = defaultdict(list)
        for sample in samples:
            for resource in sample["resources"]:
                resources[resource["name"]].append(resource)
        cases[case_key(case)] = {
            "navigationToReadyMs": stats([s["navigationToReadyMs"] for s in samples]),
            "navigationResponseEndMs": stats([s["navigationResponseEndMs"] for s in samples]),
            "resources": {
                name: {
                    "decodedBodySize": sorted({r["decodedBodySize"] for r in rows}),
                    "transferSize": sorted({r["transferSize"] for r in rows}),
                    "startTimeMs": stats([r["startTime"] for r in rows]),
                    "responseEndMs": stats([r["responseEnd"] for r in rows]),
                    "durationMs": stats([r["responseEnd"] - r["startTime"] for r in rows]),
                }
                for name, rows in resources.items()
            },
            "totalResourceDecodedBytes": sorted({sum(r["decodedBodySize"] for r in s["resources"]) for s in samples}),
            "totalResourceTransferBytes": sorted({sum(r["transferSize"] for r in s["resources"]) for s in samples}),
        }
    return cases


def main():
    result = {}
    for label in LABELS:
        result[label] = {
            "timing": timing(label),
            "startup": startup(label),
            "memory": {case_key(c): c for c in read(label, "memory")["cases"]},
            "verification": {case_key(c): c for c in read(label, "verification")["cases"]},
        }
    print(json.dumps(result, indent=2, sort_keys=True))


if __name__ == "__main__":
    main()

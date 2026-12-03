#!/usr/bin/env python3
"""Recompute and validate the two completed warm timing runs. No engine execution."""
from datetime import datetime
from decimal import Decimal
from fractions import Fraction
from hashlib import sha256
import json
from pathlib import Path
import struct
import tarfile

HERE = Path(__file__).resolve().parent
MODES = ["lean-scan", "lean-ready", "lean-delta", "fusion-lean-scan-1",
         "fusion-lean-ready-0", "fusion-lean-ready-1", "fusion-lean-delta-1"]
CASES = [(r, s) for r in (128, 1280)
         for s in ("dense", "sparse", "switch", "churn", "diamond")]
KEYS = ("core", "bridge", "total", "outer")
RUNS = ("comparison-first", "comparison-reverse")
DIGEST = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
FILES = {}
with tarfile.open(HERE / "evidence.tar.gz", "r:gz") as archive:
    for member in archive:
        assert member.isfile() and member.name not in FILES
        FILES[member.name] = archive.extractfile(member).read()
def digest(path):
    return sha256(FILES[path]).hexdigest()

def manifest(path, prefix="", absolute_prefix=None):
    for line in FILES[path].decode().splitlines():
        expected, name = line.split(None, 1)
        if absolute_prefix:
            assert name.startswith(absolute_prefix)
            name = name.removeprefix(absolute_prefix)
        assert digest(prefix + name) == expected, (path, name)

manifest_expected = dict(line.split(None, 1)[::-1]
                         for line in (HERE / "evidence.sha256").read_text().splitlines())
assert {name: digest(name) for name in FILES} == manifest_expected

def load(path):
    return json.loads(FILES[path], parse_float=Decimal)

def close(a, b):
    assert abs(a - b) < Decimal("1e-8"), (a, b)

def fixture(name):
    """Read the exact int32 little-endian oracle file, including reset edits."""
    words = struct.unpack("<" + "i" * (len(FILES[name]) // 4), FILES[name])
    rows, n = words[:2]
    width = 8 * rows
    initial = words[2:2 + width]
    pos = 2 + width
    last = initial
    def batches(count):
        nonlocal pos, last
        edits, effective = [], []
        for _ in range(count):
            size, effect = words[pos:pos + 2]
            pos += 2
            edits.append([list(words[i:i + 3]) for i in range(pos, pos + size * 3, 3)])
            pos += size * 3
            effective.append(effect)
            last = words[pos:pos + width]
            pos += width
        return edits, effective
    trace, effective = batches(n)
    resets = words[pos]
    pos += 1
    reset, _ = batches(resets)
    assert pos == len(words) and last == initial
    return rows, trace, reset, effective

def stats(samples, reported):
    assert len(samples) == 21 and all(Decimal(x).is_finite() and x >= 0 for x in samples)
    ordered = sorted(samples)
    result = {"median": ordered[10], "p95": ordered[19]}
    for key, value in result.items():
        assert value == reported[key], (value, reported[key])
    return result

def sample_stats(entry, trace, browser=False):
    samples = entry["samples"]
    for s in samples:
        sums = s["sum"] if browser else s
        assert len(s["batches"]) == len(trace)
        for key in KEYS[:-1]:
            close(sum(b[key] for b in s["batches"]), sums[key])
        for b in s["batches"]:
            close(b["core"] + b["bridge"], b["total"])
        close(sums["core"] + sums["bridge"], sums["total"])
        assert sums["outer"] >= 0
    return {k: stats([(s["sum"] if browser else s)[k] for s in samples], entry["summary"][k]) for k in KEYS}

def ratio(a, b):
    # Fractions use the exact decimal values serialized in the original JSON,
    # or exact native integer nanoseconds. No rounded table values enter ratios.
    if b == 0:
        return None
    f = Fraction(a) / Fraction(b)
    return {"value": float(f), "exact": f"{f.numerator}/{f.denominator}"}

def ratios(a, b):
    return {k: {q: ratio(a[k][q], b[k][q]) for q in ("median", "p95")} for k in a}

builds = {}
base = load("baseline-verification.json")
for mode in MODES:
    prefix = mode + "/web/"
    manifest(mode + ".sha256", prefix)
    if mode.startswith("fusion-"):
        manifest(mode + ".inputs.sha256", mode + "/")
        manifest(mode + ".imported.sha256", prefix + "src/generated/")
    build = load(f"native/{mode}/build.json")
    builds[mode] = build
    assert build["driverSha256"] == digest("repo-input/experiments/continuation-allocation/measurement/native.c")
    assert build["hoSha256"] == digest("repo-input/experiments/ho-auto-policy/ho-auto.h")
    for rel, h in build["inputs"].items():
        assert digest(f"{mode}/{rel}") == h
    for kind, h in build["binaries"].items():
        assert digest(f"native/{mode}/{kind}") == h
    f = mode.rsplit("-", 1)[-1]
    if mode.startswith("fusion-"):
        assert build["delayFusion"] == int(f)
        assert all(f"-DRZ_HEAP_DELAY_FUSION={f}" in cmd for cmd in build["commands"].values())
        assert f"-DRZ_HEAP_DELAY_FUSION={f}" in FILES[mode + ".args"].decode()
    else:
        assert not any("RZ_HEAP_DELAY_FUSION" in flag for cmd in build["commands"].values() for flag in cmd)
    profile = mode.removeprefix("fusion-").removesuffix("-0").removesuffix("-1")
    assert (build["scheduler"], build["flags"]) == {
        "lean-scan": (0, 1), "lean-ready": (4, 11), "lean-delta": (3, 9)}[profile]
    assert not any("SHEET_INSTRUMENT" in flag for flag in build["commands"]["production"])
    assert "-DSHEET_INSTRUMENT" in build["commands"]["counted"]

compiler_prefix = FILES["fusion-input-final-path.txt"].decode().strip() + "/"
manifest("compiler-input/source.sha256", "compiler-input/", compiler_prefix)
for prior, entries in load("fusion-off-comparison.json").items():
    for rel, hashes in entries.items():
        assert digest(f"{prior}/{rel}") == hashes["prior"]
        assert digest(f"fusion-{prior}-1/{rel}") == hashes["on"]
        off = f"fusion-{prior}-0"
        assert digest((off if off in MODES else "compiler-input/" + off) + "/" + rel) == hashes["off"]
        if rel.endswith(".c"):
            assert hashes["off"] == hashes["on"]

fixture_hashes = {f"{r}-{s}.bin": digest(f"fixtures/{r}-{s}.bin") for r, s in CASES}
traces = {name: fixture("fixtures/" + name) for name in fixture_hashes}
verified = {}
for mode in MODES:
    path = f"native/{mode}/verification.json"
    v = load(path)
    assert v["fixtures"] == fixture_hashes and v["builds"] == {mode: builds[mode]}
    assert [c["fixture"] for c in v["cases"]] == list(fixture_hashes)
    for c in v["cases"]:
        _, trace, reset, _ = traces[c["fixture"]]
        assert set(c["results"]) == {"production", "counted"}
        for result in c["results"].values():
            assert result["disposed"]
            assert result["verifiedBatches"] == len(trace)
            assert result["verifiedResetBatches"] == len(reset)
            assert [result["scheduler"], result["flags"]] == [builds[mode]["scheduler"], builds[mode]["flags"]]
    verified[mode] = digest(path)

log = FILES["timing-window.log"].decode()
boundaries = [datetime.fromisoformat(line) for line in log.splitlines()
              if line.startswith("2026-")]
assert len(boundaries) == 3 and boundaries == sorted(boundaries)
assert log.count("Oracle reports match JS and all selected production/counting Wasm artifacts.") == 2
assert [line for line in log.splitlines() if line.startswith("Measured ")] == [
    f"Measured {r}/{s}" for _ in RUNS for r, s in CASES]

output = {"sample_count": 21, "p95_rank": 20, "units": "ms",
          "ratio_definition": "numerator median / denominator median (or p95 / p95); decimal input fractions retained exactly",
          "native_fixture_hashes": fixture_hashes,
          "native_verification_hashes": verified,
          "oracle_digest": DIGEST, "browser_dom_digest": DOM, "runs": {}}
for run in RUNS:
    native, node, verification = [load(f"{run}/{n}.json") for n in ("native", "node", "verification")]
    browsers = {m: load(f"{run}/{m}.browser.json") for m in MODES}
    order = MODES if run == RUNS[0] else MODES[::-1]
    assert native["fixtures"] == fixture_hashes and native["builds"] == builds
    assert native["verification"] == verified and native["phase"] == "time"
    assert node["metadata"]["names"] == ["js"] + order
    assert verification == load("comparison-first/verification.json")
    assert node["metadata"]["warmSamples"] == 21 and node["metadata"]["coldSamples"] == 0
    assert node["metadata"]["preconditionReplays"] == 3
    assert node["metadata"]["seed"] == 2603905697
    assert sorted(MODES, key=lambda m: browsers[m]["metadata"]["startedAt"]) == order
    for phase, kind in (("production", "spreadsheet"), ("counted", "spreadsheet-counted")):
        assert set(verification[phase]) == {"js", *MODES}
        for m, v in verification[phase].items():
            original = base if not m.startswith("fusion-") else load(m + ".node-verification.json")
            assert v == original[phase][m]
            assert (v["events"], v["lifetimes"], v["sha256"]) == (970, 20, DIGEST)
            path = ("lean-ready/web/src/spreadsheet/js-engine.js" if m == "js" else
                    f"{m}/web/src/generated/{kind}.wasm")
            assert v["artifact"] == digest(path)
    for mode, browser in browsers.items():
        meta = browser["metadata"]
        assert meta["mode"] == mode and meta["warmSamples"] == 21 and meta["preconditionReplays"] == 3
        assert meta["seed"] == node["metadata"]["seed"]
        prefix = f"{mode}/web/"
        wasm = digest(prefix + "src/generated/spreadsheet.wasm")
        loader = digest(prefix + "src/generated/spreadsheet.mjs")
        assert node["metadata"]["artifacts"][mode] == {"wasm": wasm, "mjs": loader}
        assert meta["wasmSha256"] == wasm and meta["loaderSha256"] == loader
        assert meta["htmlSha256"] == digest(prefix + "dist/spreadsheet.html")
        dist = [n for n in FILES if n.startswith(prefix + "dist/assets/spreadsheet-") and n.endswith(".wasm")]
        assert len(dist) == 1 and digest(dist[0]) == wasm
        report = load(mode + ".browser-verification.json")
        for engine in ("js", "wasm"):
            assert (report[engine]["batches"], report[engine]["sha256"]) == (344, DOM)
        assert report["wasm"]["wasmSha256"] == wasm
        assert digest(prefix + "src/spreadsheet/js-engine.js") == verification["production"]["js"]["artifact"]
        assert [(c["rows"], c["scenario"]) for c in browser["cases"]] == CASES
    starts = {"native": native["startedAt"], "node": node["metadata"]["startedAt"],
              **{m: browsers[m]["metadata"]["startedAt"] for m in order}}
    dates = [datetime.fromisoformat(v.replace("Z", "+00:00")) for v in starts.values()]
    assert dates == sorted(dates) and len(set(dates)) == len(dates)
    index = RUNS.index(run)
    assert boundaries[index] <= dates[0] <= dates[-1] <= boundaries[index + 1]
    assert [(c["rows"], c["scenario"]) for c in node["cases"]] == CASES
    assert [c["fixture"] for c in native["cases"]] == list(fixture_hashes)
    results = {}
    for i, (rows, scenario) in enumerate(CASES):
        name = f"{rows}-{scenario}"
        n, j = native["cases"][i], node["cases"][i]
        _, trace, reset, effective = traces[name + ".bin"]
        rotated = order[i % len(order):] + order[:i % len(order)]
        assert n["order"] == rotated and list(n["results"]) == rotated
        assert j["trace"] == trace and j["reset"] == reset and j["batches"] == len(trace)
        assert j["actions"] == sum(map(len, trace))
        s = {"trace_batches": len(trace), "trace_actions": j["actions"], "effective_actions": sum(effective),
             "reset_batches": len(reset), "native": {}, "node": {}, "browser": {}}
        for m in MODES:
            assert set(n["results"][m]) == {"production"}
            entry = n["results"][m]["production"]
            assert entry["disposed"]
            assert [entry["scheduler"], entry["flags"]] == [builds[m]["scheduler"], builds[m]["flags"]]
            for sample in entry["samples"]:
                assert len(sample["batchNs"]) == len(trace) and sum(sample["batchNs"]) == sample["coreNs"]
            s["native"][m] = {"core": stats([Decimal(x["coreNs"]) / 1000000 for x in entry["samples"]], entry["summaryMs"])}
            b = browsers[m]["cases"][i]
            assert b["trace"] == trace and b["reset"] == reset
            s["browser"][m] = {e: sample_stats(b["engines"][e], trace, True) for e in ("js", "wasm")}
        for m in ["js", *MODES]:
            assert not j["engines"][m]["cold"]["samples"]
            s["node"][m] = sample_stats(j["engines"][m]["warm"], trace)
        # Numerators are the measured modes, denominators their declared controls.
        pairs = [("fusion-lean-ready-1", "fusion-lean-ready-0"),
                 ("fusion-lean-ready-0", "lean-ready"),
                 ("fusion-lean-ready-1", "lean-ready"),
                 ("fusion-lean-scan-1", "lean-scan"),
                 ("fusion-lean-delta-1", "lean-delta")]
        s["comparisons"] = {}
        for a, b in pairs:
            s["comparisons"][f"{a}/{b}"] = {
                t: ratios(s[t][a], s[t][b]) if t != "browser" else ratios(s[t][a]["wasm"], s[t][b]["wasm"])
                for t in ("native", "node", "browser")}
        s["matched_js"] = {
            m: {"node": ratios(s["node"][m], s["node"]["js"]),
                "browser": ratios(s["browser"][m]["wasm"], s["browser"][m]["js"])}
            for m in MODES}
        results[name] = s
    output["runs"][run] = {"starts": starts, "base_order": order, "cases": results}
# Include between-run noise for every mode/metric; browser JS is separate per bundle.
output["reverse_over_first"] = {}
for name in output["runs"][RUNS[0]]["cases"]:
    a, b = (output["runs"][r]["cases"][name] for r in RUNS)
    output["reverse_over_first"][name] = {
        "native": {m: ratios(b["native"][m], a["native"][m]) for m in MODES},
        "node": {m: ratios(b["node"][m], a["node"][m]) for m in ["js", *MODES]},
        "browser": {m: {e: ratios(b["browser"][m][e], a["browser"][m][e]) for e in ("js", "wasm")} for m in MODES}}
# Decimal summary values are converted only at serialization, after ratio arithmetic.
print(json.dumps(output, indent=2, default=lambda x: float(x) if isinstance(x, Decimal) else x))

#!/usr/bin/env python3
"""Offline analysis of retained aggregates. Never execute a measured binary."""
import argparse
from collections import Counter
from datetime import datetime
import hashlib
import io
import json
import math
from pathlib import Path
import re
from statistics import median
import struct
import tarfile

HERE = Path(__file__).resolve().parent
RESEARCH = HERE.parents[1]
PHASES = RESEARCH / "phases"
NATIVE = ("other", "queue", "notification", "dispatch", "formula", "refresh")
WASM = ("queue", "notification", "dispatch", "formula", "refresh", "other")
JS = ("notification", "formula", "bookkeeping", "other")
WASM_PATTERNS = {
    "queue": r"rz_heap_(seed|block_(enqueue|pop|before|insert|remove|clear|dequeue))",
    "notification": r"rz_heap_notify",
    "dispatch": r"rz_heap_advance_current|set_attachment",
    "formula": r"rizz_sheet_(left|right|diamond|selected|dependent|child)_value$",
    "refresh": r"rz_heap_delta_update",
}
JS_PATTERNS = {
    "formula": r"^formulaValue$",
    "notification": r"^enqueueDependents$",
    "bookkeeping": r"^(recompute|storeValue|propagate|applyAction|addEdge|removeEdge)$",
}
VARIANTS = ["baseline-0", "markers-0", "markers-100", "markers-257"]
for tag in ("js", "js-noinline", "wasm", "wasm-named", "wasm-optimized"):
    VARIANTS.append(tag + "-control")
    if tag != "wasm":
        VARIANTS.extend(tag + "-profile-" + str(i) for i in (100, 257))


def sha(data):
    return hashlib.sha256(data).hexdigest()


def hash_list(path):
    pairs = [line.split("  ", 1) for line in path.read_text().splitlines()]
    assert len({name for _, name in pairs}) == len(pairs), path
    return {name: digest for digest, name in pairs}


def checked_files(root, sums):
    for name, digest in sums.items():
        assert sha((root / name).read_bytes()) == digest, name


def checked_archive(path, sums):
    files = {}
    with tarfile.open(path, "r:gz") as archive:
        for member in archive:
            assert member.isfile() and member.name not in files, member.name
            data = archive.extractfile(member).read()
            assert sha(data) == sums[member.name], member.name
            files[member.name] = data
    assert files.keys() == sums.keys(), path
    return files


def fixture_shape(data):
    source = io.BytesIO(data)
    def word():
        return struct.unpack("<i", source.read(4))[0]
    def cells():
        assert len(source.read(rows * 8 * 4)) == rows * 8 * 4
    def batches(count):
        effective = 0
        for _ in range(count):
            edits, eff = word(), word()
            assert 0 <= eff <= edits
            assert len(source.read(edits * 3 * 4)) == edits * 3 * 4
            cells()
            effective += eff
        return effective
    rows, trace = word(), word()
    cells()
    effective = batches(trace)
    reset = word()
    batches(reset)
    assert not source.read()
    return dict(rows=rows, batches=trace, resetBatches=reset, effective=effective)


def evidence():
    checked_files(HERE, hash_list(HERE / "SHA256SUMS"))
    checked_files(PHASES, hash_list(PHASES / "evidence.sha256"))
    phase_sums = hash_list(PHASES / "artifacts.members.sha256")
    files = checked_archive(PHASES / "artifacts.tar.gz", phase_sums)
    manifest_bytes = (PHASES / "build-manifest.json").read_bytes()
    manifest = json.loads(manifest_bytes)
    verification = json.loads(files["verification.json"])
    assert files["manifest.json"] == manifest_bytes
    assert files["verification.json"] == (PHASES / "verification.json").read_bytes()
    assert verification["manifest"] == sha(manifest_bytes) and verification["mode"] == "verify"
    assert set(manifest["files"]) == set(files) - {"manifest.json", "verification.json"}
    for name, digest in manifest["files"].items():
        assert sha(files[name]) == digest, name
    for name in ("run.py", "node.mjs"):
        assert (HERE / "scripts" / name).read_bytes() == files[name]
    for name in ("prepare.py", "native.c", "phase.h"):
        assert (HERE / "scripts" / name).read_bytes() == (PHASES / name).read_bytes()
    for name, digest in manifest["sourceHashes"].items():
        original = files["wasm-optimized/" + name]
        assert sha(original) == digest, name
        native_source = named_source = original.decode()
        for fn, cat in manifest["sites"].get(name, {}).items():
            pattern = r"(?m)^([^\n;{}]*\b" + fn + r"\([^;{}]*?\)\s*\{)"
            native_source, n = re.subn(pattern, lambda m: m[1]+"\n    PHASE_SCOPE("+cat+");", native_source)
            assert n == 1, fn
            named_source, n = re.subn(pattern, lambda m: "__attribute__((noinline)) " + m[1], named_source)
            assert n == 1, fn
        assert native_source.encode() == files["native/" + name], name
        assert named_source.encode() == files["wasm/" + name], name
    for name, digest in manifest["jsSourceHashes"].items():
        assert sha(files["js/" + name]) == digest, name

    feasibility = RESEARCH / "feasibility"
    prior = checked_archive(feasibility / "evidence.tar.gz", hash_list(feasibility / "evidence.sha256"))
    native_oracle = json.loads(prior["native-verification.json"])
    node_oracle = json.loads(prior["node-verification.json"])["production"]
    check = json.loads(prior["check.json"])
    assert check["oracle"] == "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
    for name in ("spreadsheet.mjs", "spreadsheet.wasm"):
        assert files[name] == prior["ready-f1-b/web/src/generated/" + name]
        assert sha(files[name]) == check["builds"]["ready-f1-b"]["wasm"][name]["sha256"]
    for name in manifest["jsSourceHashes"]:
        assert files["js/" + name] == prior["ready-f1-b/web/src/spreadsheet/" + name]
    for name, artifact in (("js", "js/js-engine.js"), ("ready-f1-b", "spreadsheet.wasm")):
        oracle = node_oracle[name]
        assert oracle["sha256"] == check["oracle"]
        assert oracle["artifact"] == sha(files[artifact])
        assert (oracle["events"], oracle["lifetimes"]) == (970, 20)
    assert len(verification["cases"]) == len(native_oracle["fixtures"]) == 10
    assert verification["cases"].keys() == native_oracle["fixtures"].keys()
    prior_cases = {c["fixture"]: c for c in native_oracle["cases"]}
    shapes = {}
    for name, variants in verification["cases"].items():
        data = files["fixtures/" + name]
        assert data == prior["fixtures/" + name]
        assert sha(data) == native_oracle["fixtures"][name]
        shape = shapes[name] = fixture_shape(data)
        assert set(variants) == {"baseline", "markers", "counts", "js", "js-counted", "wasm", "wasm-named", "wasm-optimized"}
        for variant, result in variants.items():
            assert result["disposed"] is True
            assert (result["verifiedBatches"], result["verifiedResetBatches"]) == (shape["batches"], shape["resetBatches"])
            if variant in ("baseline", "markers", "counts"):
                assert (result["scheduler"], result["flags"]) == (4, 11)
                assert len(result["counts"]) == len(NATIVE)
                assert all(type(x) is int and x >= 0 for x in result["counts"])
                if variant != "counts":
                    assert not any(result["counts"])
        assert variants["counts"]["counts"][4] == variants["js-counted"]["counts"]["formulaValue"]
        assert prior_cases[name]["results"]["ready-f1-b"]["production"] == {
            key: value for key, value in variants["baseline"].items() if key != "counts"
        }
    return {
        "manifest": sha(manifest_bytes),
        "phaseArchiveMembers": len(files),
        "feasibilityArchiveMembers": len(prior),
        "fixtureShapes": shapes,
        "oracle": check["oracle"],
        "verifiedVariantCases": sum(map(len, verification["cases"].values())),
        "artifactHashes": {name: sha(files[name]) for name in (
            "baseline", "markers", "counts", "spreadsheet.mjs", "spreadsheet.wasm",
            "named.mjs", "named.wasm", "optimized.mjs", "optimized.wasm", "js/js-engine.js",
            "fixtures/1280-dense.bin"
        )},
        "denseVerification": verification["cases"]["1280-dense.bin"],
    }


def wilson(k, n):
    """Illustrative 95% iid binomial interval, not a calibrated sampling CI."""
    p, z = k / n, 1.959963984540054
    denom = 1 + z*z/n
    midpoint = (p + z*z/(2*n))/denom
    half = z * math.sqrt(p*(1-p)/n + z*z/(4*n*n))/denom
    return [max(0, midpoint-half), min(1, midpoint+half)]


def summarize(report, reps):
    assert report["mode"] == "time"
    assert list(report["cases"]) == ["1280-dense.bin"]
    records = report["cases"]["1280-dense.bin"]
    assert list(records) == VARIANTS
    summaries = {}
    for variant, result in records.items():
        assert result["disposed"] is True
        native = variant.startswith(("baseline-", "markers-"))
        profiled = "-profile-" in variant
        sampled = native and variant in ("markers-100", "markers-257")
        categories = NATIVE if native else WASM if variant.startswith("wasm") else JS
        if native:
            assert (result["scheduler"], result["flags"]) == (4, 11)
        samples = result["samples"]
        assert len(samples) == 5
        total_hits, outside_hits, leaf_totals = Counter(), [], Counter()
        details = []
        for record in samples:
            core = record["coreNs"]
            assert type(core) is int and core > 0
            detail = {"coreNs": core, "msPerReplay": core / (reps * 1e6)}
            if native or profiled:
                assert type(record["totalHits"]) is int and record["totalHits"] >= 0
                if native:
                    assert len(record["hits"]) == len(NATIVE)
                    hits = dict(zip(NATIVE, record["hits"]))
                else:
                    hits = record["hits"]
                assert set(hits) <= set(categories)
                assert all(type(v) is int and v >= 0 for v in hits.values())
                assert sum(hits.values()) == record["totalHits"]
                assert bool(record["totalHits"]) == (sampled or profiled)
                total_hits.update(hits)
                detail.update(hits=hits, totalHits=record["totalHits"])
                if profiled:
                    leaves = record["functions"]
                    outside = record["outsideHits"]
                    assert all(type(v) is int and v > 0 for v in leaves.values())
                    assert sum(leaves.values()) == record["totalHits"]
                    assert type(outside) is int and outside >= 0
                    # A recognized leaf is its own deepest category. Other
                    # leaves may have any recognized ancestor; raw stacks
                    # are not retained, so only this lower bound is checkable.
                    patterns = WASM_PATTERNS if variant.startswith("wasm") else JS_PATTERNS
                    recognized = Counter()
                    for leaf, count in leaves.items():
                        for category, pattern in patterns.items():
                            if re.search(pattern, leaf):
                                recognized[category] += count
                                break
                    assert all(count <= hits.get(category, 0) for category, count in recognized.items())
                    leaf_totals.update(leaves)
                    outside_hits.append(outside)
                    detail.update(outsideHits=outside, recognizedLeafHits=dict(recognized),
                                  functions=leaves)
            else:
                assert set(record) == {"coreNs"}
            details.append(detail)
        times = [d["msPerReplay"] for d in details]
        summary = dict(samples=details, medianMs=median(times), rangeMs=[min(times), max(times)])
        n = sum(total_hits.values())
        if n:
            summary.update(
                coreHits=n, outsideHits=sum(outside_hits), coreHitsPerSample=[d["totalHits"] for d in details],
                aggregateCoreWallMs=sum(d["coreNs"] for d in details)/1e6,
                coreWallMsPerHit=sum(d["coreNs"] for d in details)/1e6/n,
                categories={
                    c: dict(hits=total_hits[c], share=total_hits[c]/n,
                            iidWilson95=wilson(total_hits[c], n),
                            sampleShareRange=[
                                min(d["hits"].get(c, 0)/d["totalHits"] for d in details),
                                max(d["hits"].get(c, 0)/d["totalHits"] for d in details)])
                    for c in categories
                },
                leafHits=dict(leaf_totals),
            )
            if not native and variant.startswith("js"):
                summary["unresolvedCategories"] = ["queue/order (mixed into notification/bookkeeping)", "dispatch/representation (no separate label)", "refresh (no separate label)"]
            assert math.isclose(sum(c["share"] for c in summary["categories"].values()), 1)
        summaries[variant] = summary
    comparisons = {}
    def compare(v, base):
        comparisons[v] = {"reference": base, "medianRatio": summaries[v]["medianMs"]/summaries[base]["medianMs"]}
    compare("markers-0", "baseline-0")
    compare("markers-100", "markers-0")
    compare("markers-257", "markers-0")
    compare("wasm-control", "js-control")
    compare("js-noinline-control", "js-control")
    compare("wasm-named-control", "wasm-control")
    compare("wasm-optimized-control", "wasm-control")
    for variant in VARIANTS:
        if "-profile-" in variant:
            compare(variant, variant.split("-profile-")[0] + "-control")
    comparisons["wasm-control"]["medianDifferenceMs"] = summaries["wasm-control"]["medianMs"] - summaries["js-control"]["medianMs"]
    return summaries, comparisons


def window():
    lines = (HERE / "timing-window.log").read_text().splitlines()
    dates = [datetime.fromisoformat(l) for l in lines if re.fullmatch(r"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d[+-]\d\d:\d\d", l)]
    assert len(dates) == 8 and dates == sorted(dates)
    expected_cases = [f"Measured {r}/{s}" for r in (128,1280) for s in ("dense","sparse","switch","churn","diamond")]
    assert [l for l in lines if l.startswith("Measured ")] == expected_cases * 2
    assert lines.count("1280-dense.bin") == 1
    oracle = ["Oracle reports match JS and all selected production/counting Wasm artifacts.",
              "Verified 6 exact registered bundles; 344 DOM batches per JS/Wasm engine."]
    assert lines[0] == dates[0].isoformat()
    assert lines[2] == dates[1].isoformat()
    assert lines[3:13] == expected_cases
    assert lines[13] == dates[2].isoformat()
    assert lines[14:24] == expected_cases
    assert lines[24:33] == [dates[3].isoformat(), dates[4].isoformat(), *oracle,
                           dates[5].isoformat(), *oracle, dates[6].isoformat(), "1280-dense.bin"]
    assert lines[33] == dates[7].isoformat() and len(lines) == 35
    return {"timestamps": [d.isoformat() for d in dates],
            "elapsedSeconds": [(b-a).total_seconds() for a,b in zip(dates, dates[1:])],
            "phaseVariantsExpectedOrder": VARIANTS,
            "note": "Stage order verified against log; phase variant order is runner/report order, not independently timestamped."}


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("output", type=Path, help="new JSON output path")
    cli.add_argument("--reps", type=int, default=200, help="replays per sample (runner default; raw report does not encode it)")
    args = cli.parse_args()
    assert args.reps > 0 and not args.output.exists()
    ev = evidence()
    raw = (HERE / "phase-dense.json").read_bytes()
    report = json.loads(raw)
    assert report["manifest"] == ev["manifest"]
    summary, comparisons = summarize(report, args.reps)
    result = dict(rawSHA256=sha(raw), windowLogSHA256=sha((HERE / "timing-window.log").read_bytes()),
                  replaysPerSampleAssumed=args.reps, evidence=ev, window=window(),
                  sampleCount=sum(len(v["samples"]) for v in summary.values()),
                  variants=summary, comparisons=comparisons)
    with args.output.open("x") as out:
        json.dump(result, out, indent=2)
        out.write("\n")


if __name__ == "__main__":
    main()

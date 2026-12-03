#!/usr/bin/env python3
"""Check exact archived production DOM observations and regenerate CSVs offline."""
import argparse
import csv
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
from posixpath import normpath
import statistics
import struct
import tarfile

HERE = Path(__file__).resolve().parent
EXPERIMENT = HERE.parents[1]
REPO = HERE.parents[3]
PRIOR = EXPERIMENT.parent / "tail-replacement/automatic"
MODES = ["product-scan", "ready-f1-t0", "ready-f1-t1", "ready-f1-b",
         "scan-f1-t0", "scan-f1-t1", "scan-f1-b"]
ORDERS = ["forward", "reverse"]
CASES = [(r, s) for r in (128, 1280)
         for s in ("dense", "sparse", "switch", "churn", "diamond")]
METRICS = ["core", "bridge", "total", "outer"]
JS = "4395016d5e7732aeeb9b9d419634266e8d0ddae51e62db37960a477184dd611a"
DOM = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
NODE = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"


def sha(data):
    return hashlib.sha256(data).hexdigest()


def manifest(data):
    entries = {}
    for line in data.decode().splitlines():
        digest, name = line.split("  ", 1)
        assert name not in entries
        entries[name] = digest
    return entries


def archive(path, sums):
    expected = manifest(sums.read_bytes())
    files = {}
    with tarfile.open(path, "r:gz") as tar:
        for member in tar:
            assert member.isfile() and member.name not in files
            data = tar.extractfile(member).read()
            assert sha(data) == expected[member.name], (path, member.name)
            files[member.name] = data
    assert files.keys() == expected.keys()
    return files


def check_manifest(files, prefix, name):
    for path, digest in manifest(files[name]).items():
        assert sha(files[normpath(prefix + path)]) == digest, (name, path)


def fixture(data, rows):
    words = struct.unpack(f"<{len(data)//4}i", data)
    cursor = 0

    def take(n):
        nonlocal cursor
        assert 0 <= n <= len(words) - cursor
        result = words[cursor:cursor+n]
        cursor += n
        return result

    def batches(n):
        actions, states = [], []
        for _ in range(n):
            count, effective = take(2)
            assert 0 <= effective <= count <= 64
            actions.append([list(take(3)) for _ in range(count)])
            states.append(take(rows * 8))
        return actions, states

    r, n = take(2)
    assert r == rows
    initial = take(rows * 8)
    trace, final = batches(n)
    reset, reset_states = batches(take(1)[0])
    assert cursor == len(words) and (reset_states or final)[-1] == initial
    # Independently reconstruct reset actions from the trace.
    touched = {}
    for batch in trace:
        for kind, row, value in batch:
            assert kind in range(6) and 0 <= row < rows
            touched[kind, row] = value
    edits = []
    for (kind, row), value in touched.items():
        original = row % 31 if kind == 0 else -(row % 17) if kind == 1 else 0
        if value != original:
            edits.append([kind, row, original])
    assert reset == [edits[i:i+64] for i in range(0, len(edits), 64)]
    return trace, reset


def close(a, b):
    assert math.isclose(a, b, rel_tol=1e-10, abs_tol=1e-9), (a, b)


def timestamp(s):
    return datetime.fromisoformat(s.replace("Z", "+00:00"))


def export(path, header, rows):
    with path.open("x", newline="") as f:
        w = csv.writer(f)
        w.writerow(header)
        w.writerows(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="fresh CSV output directory")
    args = parser.parse_args()
    rawpath = HERE / "raw.tar.gz"
    assert sha(rawpath.read_bytes()) == manifest((HERE / "archive.sha256").read_bytes())[rawpath.name]
    raw = archive(rawpath, HERE / "raw.sha256")
    assert sorted(raw) == (HERE / "raw-members.txt").read_text().splitlines()
    assert set(raw) == {"dom-window.log", *[
        f"dom-{order}/{name}" for order in ORDERS
        for name in ["modes.txt", *(m + ".browser.json" for m in MODES)]]}
    ver = EXPERIMENT / "verification"
    bdir = ver / "archive"
    for name in ("browser-evidence.sha256", "browser-evidence.tar.gz"):
        assert sha((bdir / name).read_bytes()) == manifest((ver / "SHA256SUMS").read_bytes())["./archive/" + name]
    browser = archive(bdir / "browser-evidence.tar.gz", bdir / "browser-evidence.sha256")
    prior = archive(PRIOR / "evidence.tar.gz", PRIOR / "evidence.sha256")
    prior_browser = archive(PRIOR / "browser/evidence.tar.gz", PRIOR / "browser/evidence.sha256")
    fdir = EXPERIMENT / "feasibility"
    feasibility = archive(fdir / "evidence.tar.gz", fdir / "evidence.sha256")
    assert browser["timing-modes.txt"].decode().splitlines() == MODES
    for path, digest in manifest(browser["runners.sha256"]).items():
        assert sha((REPO / path).read_bytes()) == digest
    node = json.loads(browser["node-verification.json"])
    f_native = json.loads(feasibility["native-verification.json"])
    p_native = json.loads(prior["native-verification.json"])
    assert f_native["fixtures"] == p_native["fixtures"]
    traces = {}
    trace_rows = []
    for rows, scenario in CASES:
        name = f"{rows}-{scenario}.bin"
        data = prior["fixtures/" + name]
        assert sha(data) == f_native["fixtures"][name]
        trace, reset = traces[rows, scenario] = fixture(data, rows)
        trace_rows.append([rows, scenario, sha(data), len(trace), sum(map(len, trace)),
                           len(reset), sum(map(len, reset))])
    assert len(traces) == 10 and sum(len(trace) for trace, _ in traces.values()) == 344
    # Bind both production and counted artifacts to their earlier verification.
    # No counted timing is included in this analysis.
    artifacts = {}
    oracle_rows = []
    for mode in MODES:
        web = f"{mode}/web/"
        source = feasibility if mode.endswith("-b") else prior
        oracle_source = json.loads(source["node-verification.json"])
        assert browser[mode+".inputs.sha256"] == source[mode+".inputs.sha256"]
        check_manifest(browser, web, mode+".sha256")
        check_manifest(browser, web, mode+".frontend.sha256")
        check_manifest(browser, web+"src/generated/", mode+".imported.sha256")
        for name in ("src/generated/spreadsheet.wasm", "src/generated/spreadsheet.mjs",
                     "src/generated/spreadsheet-counted.wasm", "src/generated/spreadsheet-counted.mjs"):
            assert browser[web+name] == source[web+name]
        for name in ("src/spreadsheet/js-engine.js",):
            assert sha(browser[web+name]) == JS == sha(browser["lean-ready/web/"+name])
        if mode in MODES[:3] or mode in ("scan-f1-t0", "scan-f1-t1"):
            for path, data in browser.items():
                if path.startswith(web+"dist/") or path == mode+".browser-verification.json":
                    assert data == prior_browser["browser/"+path]
        # Scheduler configuration and exact registered artifact.
        sched = [0, 1] if "scan" in mode else [4, 11]
        assert json.loads(browser[mode+"/mode.json"]) == sched == json.loads(source[mode+"/mode.json"])
        artifact = {key: sha(browser[web+name]) for key, name in (
            ("wasmSha256", "src/generated/spreadsheet.wasm"),
            ("loaderSha256", "src/generated/spreadsheet.mjs"),
            ("htmlSha256", "dist/spreadsheet.html"))}
        artifacts[mode] = artifact
        dist_wasm = [sha(data) for path, data in browser.items()
                     if path.startswith(web+"dist/assets/spreadsheet-") and path.endswith(".wasm")]
        assert dist_wasm == [artifact["wasmSha256"]]
        bv = json.loads(browser[mode+".browser-verification.json"])
        assert not browser[mode+".browser-verification.stderr"]
        assert "wasmSha256" not in bv["js"]
        assert bv["wasm"]["wasmSha256"] == artifact["wasmSha256"]
        for engine in ("js", "wasm"):
            assert (bv[engine]["batches"], bv[engine]["sha256"], bv[engine]["chromium"]) == (344, DOM, "159.0.8154.6")
            oracle_rows.append([mode, engine, 344, DOM, artifact["wasmSha256"] if engine == "wasm" else JS])
        for phase, stem in (("production", "spreadsheet"), ("counted", "spreadsheet-counted")):
            for engine, digest in ((mode, sha(browser[web+f"src/generated/{stem}.wasm"])), ("js", JS)):
                record = node[phase][engine]
                assert record == oracle_source[phase][engine]
                assert (record["events"], record["lifetimes"], record["sha256"], record["artifact"]) == (970, 20, NODE, digest)
    log = raw["dom-window.log"].decode().splitlines()
    assert log.count("Oracle reports match JS and all selected production/counting Wasm artifacts.") == 2
    assert log.count("Verified 9 bundles, 4 new and 5 pinned controls; 344 DOM batches per JS/Wasm engine.") == 2
    bounds = [timestamp(s) for s in log if s.startswith("2026-")]
    assert len(bounds) == 4 and bounds[0] == bounds[1] < bounds[2] < bounds[3]
    stats, starts, artifact_rows = {}, [], []
    sample_count = batch_count = 0
    for oi, order in enumerate(ORDERS):
        prefix = f"dom-{order}/"
        modes = MODES if order == "forward" else MODES[::-1]
        assert raw[prefix+"modes.txt"].decode().splitlines() == modes
        for position, mode in enumerate(modes, 1):
            report_name = prefix+mode+".browser.json"
            report = json.loads(raw[report_name])
            meta = report["metadata"]
            assert (meta["mode"], meta["command"], meta["warmSamples"], meta["preconditionReplays"],
                    meta["seed"], meta["visibleRows"], meta["viewport"]) == (
                        mode, "browser", 21, 3, 2603905697, 12, {"width": 1440, "height": 900})
            assert (meta["node"], meta["chromium"], meta["vite"]) == ("v24.21.0", "159.0.8154.6", "8.4.0")
            assert meta["sampler"] == "serial JS/Wasm paired rotation"
            assert meta["units"] == "milliseconds except published"
            for key, digest in artifacts[mode].items():
                assert meta[key] == digest
            start = timestamp(meta["startedAt"])
            assert bounds[oi+1] <= start < bounds[oi+2]
            starts.append(start)
            artifact_rows.append([order, position, mode, meta["startedAt"], sha(raw[report_name]),
                                  *(meta[key] for key in ("wasmSha256", "loaderSha256", "htmlSha256")), JS])
            assert [(c["rows"], c["scenario"]) for c in report["cases"]] == CASES
            for case in report["cases"]:
                rows, scenario = case["rows"], case["scenario"]
                trace, reset = traces[rows, scenario]
                assert (case["trace"], case["reset"]) == (trace, reset)
                assert list(case["engines"]) == ["js", "wasm"]
                for engine, entry in case["engines"].items():
                    samples = entry["samples"]
                    assert len(samples) == 21 and set(entry["summary"]) == set(METRICS)
                    sample_count += len(samples)
                    for sample in samples:
                        batches, totals = sample["batches"], sample["sum"]
                        assert len(batches) == len(trace) and set(totals) == set(METRICS)
                        batch_count += len(batches)
                        for batch in batches:
                            assert set(batch) == set(METRICS[:3])
                            assert all(math.isfinite(v) and v >= 0 for v in batch.values())
                            close(batch["core"] + batch["bridge"], batch["total"])
                        assert all(math.isfinite(v) and v >= 0 for v in totals.values())
                        for metric in METRICS[:3]:
                            close(totals[metric], sum(b[metric] for b in batches))
                    for metric in METRICS:
                        values = sorted(s["sum"][metric] for s in samples)
                        summary = (statistics.median(values), values[math.ceil(.95*len(values))-1])
                        for actual, key in zip(summary, ("median", "p95")):
                            close(actual, entry["summary"][metric][key])
                        stats[order, rows, scenario, mode, engine, metric] = summary
    assert len(starts) == 14 and starts == sorted(set(starts))
    assert sample_count == 5880 and batch_count == 202272
    assert len(stats) == 1120
    out = args.output
    out.mkdir()
    export(out/"stats.csv", ["order", "rows", "scenario", "mode", "engine", "metric", "median_ms", "p95_ms"],
           [(*key, *values) for key, values in stats.items()])
    export(out/"artifacts.csv", ["order", "mode_position", "mode", "started_at", "report_sha256",
                                "wasm_sha256", "loader_sha256", "html_sha256", "js_sha256"], artifact_rows)
    export(out/"traces.csv", ["rows", "scenario", "fixture_sha256", "trace_batches", "trace_actions",
                             "reset_batches", "reset_actions"], trace_rows)
    export(out/"oracles.csv", ["mode", "engine", "verified_batches", "dom_sha256", "artifact_sha256"], oracle_rows)
    ratios = []
    for order in ORDERS:
        for rows, scenario in CASES:
            for metric in METRICS:
                for scheduler in ("ready", "scan"):
                    b = scheduler+"-f1-b"
                    for comparison, ref, engine in (
                        ("B/t1", scheduler+"-f1-t1", "wasm"),
                        ("B/t0", scheduler+"-f1-t0", "wasm"),
                        ("B/product-scan", "product-scan", "wasm"),
                        ("B/paired JS", b, "js"),
                    ):
                        a = stats[order, rows, scenario, b, "wasm", metric]
                        z = stats[order, rows, scenario, ref, engine, metric]
                        ratio = tuple(x/y if y else None for x, y in zip(a, z))
                        ratios.append([order, rows, scenario, metric, scheduler, comparison, b, ref, engine, *ratio])
    header = ["order", "rows", "scenario", "metric", "scheduler", "comparison",
              "candidate", "reference", "reference_engine", "median_ratio", "p95_ratio"]
    export(out/"ratios.csv", header, ratios)
    export(out/"adverse.csv", header, [r for r in ratios if any(x is not None and x > 1 for x in r[-2:])])
    grouped = []
    for workload in ("dense", "non-dense"):
        for scheduler in ("ready", "scan"):
            for metric in METRICS:
                for comparison in ("B/t1", "B/t0", "B/product-scan", "B/paired JS"):
                    selected = [r for r in ratios if (r[2] == "dense") == (workload == "dense")
                                and (r[3], r[4], r[5]) == (metric, scheduler, comparison)]
                    for index, statistic in ((-2, "median"), (-1, "p95")):
                        vals = [r[index] for r in selected if r[index] is not None]
                        grouped.append([workload, scheduler, metric, comparison, statistic, len(selected),
                                        len(vals), sum(v > 1 for v in vals), sum(v > 1.01 for v in vals),
                                        min(vals), max(vals)])
    export(out/"grouped.csv", ["workload", "scheduler", "metric", "comparison", "statistic",
                              "cases", "defined", "ratio_gt_1", "ratio_gt_1_01", "min_ratio", "max_ratio"],
           grouped)
    print(f"Verified {len(raw)} exact raw archive members, {len(browser)} registered browser members,"
          f" {len(prior)} prior build members, {len(prior_browser)} prior browser members,"
          f" {len(feasibility)} feasibility members.")
    print("Verified 14 serial production report starts, artifact hashes, 10 oracle fixtures and exact trace/reset actions.")
    print(f"Verified {len(oracle_rows)} separate DOM oracle engine reports ({sum(r[2] for r in oracle_rows)} batches),"
          f" production/counting Node oracle digests, {sample_count} warm replays, {batch_count} timed batch records.")
    print("Pinned runner asserts each reset/replay start and end snapshot and zero JS/one exact Wasm fetch.")
    print("14 reports imply 840 unarchived precondition replays in addition to the 5,880 retained warm replays.")
    print(f"Recomputed {len(stats)} median/p95 pairs and {len(ratios)} matched ratio pairs. All reported summaries match.")


if __name__ == "__main__":
    main()

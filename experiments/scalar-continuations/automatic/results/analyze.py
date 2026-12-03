#!/usr/bin/env python3
"""Recompute timings and validate the archived serial scalar experiment; no execution of artifacts."""
import argparse
import csv
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
import statistics
import struct

RUN = "automatic-comparison-1796270845"
MODES = ["original-off", "original-int", "automatic-off", "automatic-int"]
SCENARIOS = ["dense", "sparse", "switch", "churn", "diamond"]
CASES = [(rows, scenario) for rows in (128, 1280) for scenario in SCENARIOS]
BLOCKS = [(1, "forward"), (0, "forward"), (0, "reverse"), (1, "reverse")]
KEYS = ["core", "bridge", "total", "outer"]
NODE_DIGEST = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM_DIGEST = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
HERE = Path(__file__).resolve().parent
CLONE_RESULTS = HERE / "../../results"
WORKBOOK_DIGEST = "b3ff58a879a0b92a0d5a5940e1a62cf64ea89062e6094923d79562dd864e6acc"
JS_DIGEST = "4395016d5e7732aeeb9b9d419634266e8d0ddae51e62db37960a477184dd611a"


def manifest_entries(path):
    return dict((name, digest) for digest, name in
                (line.split("  ", 1) for line in path.read_text().splitlines()))


def read(path):
    return json.loads(path.read_text())


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def check_manifest(root, manifest):
    checked = {}
    for line in manifest.read_text().splitlines():
        digest, name = line.split("  ", 1)
        assert sha(root / name) == digest, (manifest, name)
        checked[name] = digest
    return checked


def timestamp(s):
    return datetime.fromisoformat(s.replace("Z", "+00:00"))


def fixture(path, rows):
    """Decode the exact little-endian native oracle fixture, including reset."""
    data = path.read_bytes()
    words = struct.unpack(f"<{len(data)//4}i", data)
    cursor = 0

    def take(n):
        nonlocal cursor
        assert n >= 0 and cursor + n <= len(words)
        result = words[cursor:cursor+n]
        cursor += n
        return result

    def batches(n):
        actions, cell_states = [], []
        for _ in range(n):
            count, effective = take(2)
            assert 0 <= effective <= count <= 64
            actions.append([list(take(3)) for _ in range(count)])
            cell_states.append(take(rows * 8))
        return actions, cell_states

    r, n = take(2)
    assert r == rows
    initial = take(rows * 8)
    trace, final = batches(n)
    reset, reset_states = batches(take(1)[0])
    assert cursor == len(words)
    assert (reset_states or final)[-1] == initial
    # Independently derive edits which restore every touched input.
    touched = {}
    for batch in trace:
        for kind, row, value in batch:
            touched[kind, row] = value
    edits = []
    for (kind, row), value in touched.items():
        original = row % 31 if kind == 0 else -(row % 17) if kind == 1 else 0
        if value != original:
            edits.append([kind, row, original])
    assert reset == [edits[i:i+64] for i in range(0, len(edits), 64)]
    return trace, reset


def close(x, y):
    assert math.isclose(x, y, rel_tol=1e-10, abs_tol=1e-9), (x, y)


def summary(values):
    assert len(values) == 21 and all(math.isfinite(v) and v >= 0 for v in values)
    return {"median": statistics.median(values), "p95": sorted(values)[19]}


def record_stats(stats, key, samples, reported):
    result = summary(samples)
    for k, v in result.items():
        close(v, reported[k])
    assert key not in stats
    stats[key] = result


def js_stats(stats, prefix, entry, trace_length, browser=False):
    samples = entry["samples"]
    assert len(samples) == 21
    for sample in samples:
        totals = sample["sum"] if browser else sample
        batches = sample["batches"]
        assert len(batches) == trace_length
        for batch in batches:
            assert all(math.isfinite(batch[k]) and batch[k] >= 0 for k in KEYS[:3])
            close(batch["core"] + batch["bridge"], batch["total"])
        for k in KEYS[:3]:
            close(totals[k], sum(b[k] for b in batches))
    for k in KEYS:
        record_stats(stats, (*prefix, k),
                     [(s["sum"] if browser else s)[k] for s in samples],
                     entry["summary"][k])


def export(path, header, rows):
    with path.open("x", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(header)
        writer.writerows(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("raw", type=Path, help="extracted raw.tar.gz")
    parser.add_argument("browser", type=Path, help="extracted ../browser/evidence.tar.gz")
    parser.add_argument("output", type=Path, help="fresh output directory")
    args = parser.parse_args()
    raw, browser, out = args.raw, args.browser, args.output
    raw_manifest = check_manifest(raw, HERE / "raw.sha256")
    browser_manifest = check_manifest(browser, HERE / "../browser/evidence.sha256")
    # Retained runner sources are checked against their original hashes.
    repo = HERE.parents[3]
    runner_manifest = check_manifest(repo, browser / "runners.sha256")
    assert len(raw_manifest) == 385 and len(browser_manifest) == 574
    pinned = check_manifest(raw, HERE / "../input.sha256")
    assert len(pinned) == 32
    clone_hashes = manifest_entries(CLONE_RESULTS / "SHA256SUMS")
    for name in ["raw.sha256", "stats/ratios.csv"]:
        assert sha(CLONE_RESULTS / name) == clone_hashes[name]
    clone_inputs = manifest_entries(CLONE_RESULTS / "raw.sha256")
    assert sha(raw / "_build/default/src/bin/main.exe") == "1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb"
    assert sha(raw / "no-fusion/_build/default/src/bin/main.exe") == pinned["_build/default/src/bin/main.exe"]
    stats, artifact_checks, order_checks = {}, [], []
    fixture_hashes = {}
    timestamps = []
    for fusion, order in BLOCKS:
        src = raw if fusion else raw / "no-fusion"
        bsrc = browser / f"fusion-{fusion}"
        block = raw / RUN / f"fusion-{fusion}-{order}"
        modes = MODES if order == "forward" else MODES[::-1]
        native = read(block / "native.json")
        node = read(block / "node.json")
        browser_reports = {mode: read(next(block.glob(f"browser-*/{mode}.browser.json")))
                           for mode in modes}
        nt, bt = node["metadata"], {m: r["metadata"] for m, r in browser_reports.items()}
        timestamps.extend([timestamp(native["startedAt"]), timestamp(nt["startedAt"]),
                           *(timestamp(bt[m]["startedAt"]) for m in modes)])
        assert native["phase"] == "time" and list(native["builds"]) == modes
        assert nt["names"] == ["js", *modes]
        assert (nt["warmSamples"], nt["coldSamples"], nt["preconditionReplays"], nt["seed"], nt["visibleRows"]) == (21, 0, 3, 2603905697, 12)
        assert [(c["rows"], c["scenario"]) for c in node["cases"]] == CASES
        verification = read(src / "node-verification.json")
        browser_verification = read(bsrc / "node-verification.json")
        assert verification == browser_verification
        js_hash = sha(src / "original-off/web/src/spreadsheet/js-engine.js")
        assert js_hash == JS_DIGEST == clone_inputs["original-off/web/src/spreadsheet/js-engine.js"]
        assert sha(src / "base/web/spreadsheet.rizz") == WORKBOOK_DIGEST
        assert sha(src / "original-off/web/bench/dense-baseline-replay.mjs") == runner_manifest[
            "experiments/spreadsheet-dense-followup/baseline/replay.mjs"]
        native_oracle = read(src / "native-verification.json")
        assert native_oracle == read(bsrc / "native-verification.json")
        assert native_oracle["fixtures"] == native["fixtures"]
        assert timestamp(native_oracle["startedAt"]) < timestamp(native["startedAt"])
        for mode in modes:
            manifest = check_manifest(src / mode, src / f"{mode}.inputs.sha256")
            assert manifest["web/spreadsheet.rizz"] == WORKBOOK_DIGEST
            args = (src / f"{mode}.args").read_text().splitlines()
            scalar = "off" if mode.startswith("original") else "int"
            typed = mode.split("-")[1]
            assert f"typed={typed} scalar={scalar}" in args[0]
            assert f"--scalar-continuations {scalar}" in args[1]
            if scalar == "off":
                for filename in ["spreadsheet.c", "spreadsheet-counted.c"]:
                    name = f"web/.build/{filename}"
                    assert manifest[name] == clone_inputs[str((src / mode / name).relative_to(raw))]
            build = native["builds"][mode]
            assert native_oracle["builds"][mode] == build
            path = src / "native" / mode
            assert read(path / "build.json") == build
            assert build["delayFusion"] == fusion
            assert (build["scheduler"], build["flags"]) == (4, 11)
            assert sha(repo / "experiments/continuation-allocation/measurement/native.c") == build["driverSha256"]
            assert sha(repo / "experiments/ho-auto-policy/ho-auto.h") == build["hoSha256"]
            assert all(manifest[k] == v for k, v in build["inputs"].items())
            for kind, digest in build["binaries"].items():
                assert sha(path / kind) == digest
            vpath = path / "verification.json"
            assert sha(vpath) == native["verification"][mode]
            verified = read(vpath)
            assert verified["fixtures"] == native["fixtures"]
            assert all(c["results"] == aggregate["results"][mode] for c, aggregate in zip(verified["cases"], native_oracle["cases"], strict=True))
            assert verified["builds"][mode] == build
            assert [c["fixture"] for c in verified["cases"]] == [f"{r}-{s}.bin" for r,s in CASES]
            for c in verified["cases"]:
                trace, reset = fixture(src / "fixtures" / c["fixture"], int(c["fixture"].split("-")[0]))
                for kind in ["production", "counted"]:
                    entry = c["results"][kind]
                    assert (entry["verifiedBatches"], entry["verifiedResetBatches"], entry["disposed"]) == (len(trace), len(reset), True)
            web = bsrc / mode / "web"
            bundle_manifest = check_manifest(web, bsrc / f"{mode}.sha256")
            check_manifest(web, bsrc / f"{mode}.frontend.sha256")
            assert sha(web / "spreadsheet.rizz") == WORKBOOK_DIGEST
            assert sha(web / "src/spreadsheet/js-engine.js") == js_hash
            for name in ["app.js", "store.js", "workbook.js", "wasm-engine.js", "app.css"]:
                key = f"web/src/spreadsheet/{name}"
                assert sha(web / "src/spreadsheet" / name) == manifest[key] == clone_inputs["original-off/" + key]
            assert manifest["web/src/spreadsheet/js-engine.js"] == js_hash
            for phase, filename in [("production", "spreadsheet.wasm"), ("counted", "spreadsheet-counted.wasm")]:
                for name, digest in [(mode, manifest[f"web/src/generated/{filename}"]), ("js", js_hash)]:
                    v = verification[phase][name]
                    assert (v["events"], v["lifetimes"], v["sha256"], v["artifact"]) == (970, 20, NODE_DIGEST, digest)
                assert sha(web / "src/generated" / filename) == manifest[f"web/src/generated/{filename}"]
            meta = bt[mode]
            assert (meta["mode"], meta["command"], meta["warmSamples"], meta["preconditionReplays"], meta["seed"], meta["visibleRows"]) == (mode, "browser", 21, 3, nt["seed"], 12)
            assert meta["sampler"] == "serial JS/Wasm paired rotation"
            assert meta["viewport"] == {"width": 1440, "height": 900}
            for part, name in [("mjs", "loaderSha256"), ("wasm", "wasmSha256")]:
                digest = nt["artifacts"][mode][part]
                assert digest == manifest[f"web/src/generated/spreadsheet.{part}"] == meta[name]
                assert bundle_manifest[f"src/generated/spreadsheet.{part}"] == digest
            assert bundle_manifest["dist/spreadsheet.html"] == meta["htmlSha256"]
            assert [v for k,v in bundle_manifest.items() if k.startswith("dist/assets/spreadsheet-") and k.endswith(".wasm")] == [meta["wasmSha256"]]
            bv = read(bsrc / f"{mode}.browser-verification.json")
            for engine in ["js", "wasm"]:
                assert (bv[engine]["batches"], bv[engine]["sha256"], bv[engine]["chromium"]) == (344, DOM_DIGEST, meta["chromium"])
            assert bv["wasm"]["wasmSha256"] == meta["wasmSha256"]
            assert [(c["rows"], c["scenario"]) for c in browser_reports[mode]["cases"]] == CASES
            artifact_checks.append([fusion, order, mode, build["binaries"]["production"], native["verification"][mode],
                                    meta["wasmSha256"], meta["loaderSha256"], meta["htmlSha256"], js_hash])
        for i, (rows, scenario) in enumerate(CASES):
            name = f"{rows}-{scenario}.bin"
            fc = src / "fixtures" / name
            digest = sha(fc)
            assert native["fixtures"][name] == digest == clone_inputs[f"fixtures/{name}"]
            assert fixture_hashes.setdefault(name, digest) == digest
            trace, reset = fixture(fc, rows)
            nc, jc = native["cases"][i], node["cases"][i]
            assert nc["fixture"] == name
            rotation = modes[i % 4:] + modes[:i % 4]
            assert nc["order"] == rotation == list(nc["results"])
            order_checks.append([fusion, order, rows, scenario, " ".join(rotation),
                                 " ".join(nt["names"]), len(trace), sum(map(len, trace)), len(reset)])
            assert (jc["trace"], jc["reset"], jc["batches"], jc["actions"]) == (trace, reset, len(trace), sum(map(len, trace)))
            assert list(jc["engines"]) == nt["names"]
            for mode in modes:
                assert list(nc["results"][mode]) == ["production"]
                entry = nc["results"][mode]["production"]
                assert entry["disposed"] and (entry["scheduler"], entry["flags"]) == (4, 11)
                for sample in entry["samples"]:
                    assert len(sample["batchNs"]) == len(trace)
                    assert all(isinstance(v, int) and v >= 0 for v in sample["batchNs"])
                    assert sum(sample["batchNs"]) == sample["coreNs"]
                record_stats(stats, (fusion, order, "native", rows, scenario, mode, "core"),
                             [s["coreNs"]/1e6 for s in entry["samples"]], entry["summaryMs"])
                bc = browser_reports[mode]["cases"][i]
                assert (bc["trace"], bc["reset"]) == (trace, reset)
                assert list(bc["engines"]) == ["js", "wasm"]
                for engine, label in [("wasm", mode), ("js", mode + "/js")]:
                    js_stats(stats, (fusion, order, "chromium", rows, scenario, label),
                             bc["engines"][engine], len(trace), browser=True)
            for mode in nt["names"]:
                entry = jc["engines"][mode]
                assert entry["cold"] == {"samples": [], "summary": {}}
                js_stats(stats, (fusion, order, "node", rows, scenario, mode), entry["warm"], len(trace))
    assert timestamps == sorted(timestamps) and len(set(timestamps)) == 24
    log = (raw / f"{RUN}.log").read_text().splitlines()
    assert log.count("Oracle reports match JS and all selected production/counting Wasm artifacts.") == 4
    for rows, scenario in CASES:
        assert log.count(f"Measured {rows}/{scenario}") == 4
    out.mkdir()
    export(out / "stats.csv", ["fusion", "order", "target", "rows", "scenario", "engine", "metric",
                                "median_ms", "p95_ms"],
           [(*k, v["median"], v["p95"]) for k,v in stats.items()])
    export(out / "artifacts.csv", ["fusion", "order", "mode", "native_production_sha256",
                                    "native_verification_sha256", "wasm_sha256", "loader_sha256",
                                    "browser_html_sha256", "js_source_sha256"], artifact_checks)
    export(out / "orders.csv", ["fusion", "order", "rows", "scenario", "native_case_order",
                                 "node_base_order", "trace_batches", "trace_actions", "reset_batches"], order_checks)
    ratios = []
    def compare(fusion, order, target, rows, scenario, metric, name, candidate, reference):
        a = stats[(fusion, order, target, rows, scenario, candidate, metric)]
        b = stats[(fusion, order, target, rows, scenario, reference, metric)]
        ratios.append((fusion, order, target, rows, scenario, metric, name,
                       candidate, reference, *(a[k]/b[k] if b[k] else None for k in ["median", "p95"])))
    for fusion, order in BLOCKS:
        for target in ["native", "node", "chromium"]:
            for rows, scenario in CASES:
                for metric in (["core"] if target == "native" else KEYS):
                    for source in ["original", "automatic"]:
                        compare(fusion, order, target, rows, scenario, metric, "typed", source+"-int", source+"-off")
                    for typed in ["off", "int"]:
                        compare(fusion, order, target, rows, scenario, metric, "automatic", "automatic-"+typed, "original-"+typed)
                    compare(fusion, order, target, rows, scenario, metric, "combined", "automatic-int", "original-off")
                    if target != "native":
                        for mode in MODES:
                            compare(fusion, order, target, rows, scenario, metric, "wasm/js", mode,
                                    "js" if target == "node" else mode+"/js")
                        if target == "chromium":
                            for mode in MODES[1:]:
                                compare(fusion, order, target, rows, scenario, metric, "js-control", mode+"/js", "original-off/js")
    export(out / "ratios.csv", ["fusion", "order", "target", "rows", "scenario", "metric", "comparison",
                                 "candidate", "reference", "median_ratio", "p95_ratio"], ratios)
    fusion_rows = []
    for order in ("forward", "reverse"):
        for target in ["native", "node", "chromium"]:
            for rows, scenario in CASES:
                for metric in (["core"] if target == "native" else KEYS):
                    def val(f, m, statistic):
                        return stats[(f, order, target, rows, scenario, m, metric)][statistic]
                    for mode in MODES:
                        fusion_rows.append((order,target,rows,scenario,metric,"fusion-on/off",mode,
                                            *(val(1,mode,k)/val(0,mode,k) if val(0,mode,k) else None for k in ["median","p95"])))
                    for t in ["off","int"]:
                        c,o = "automatic-"+t,"original-"+t
                        fusion_rows.append((order,target,rows,scenario,metric,"automatic interaction",t,
                                            *((val(1,c,k)/val(1,o,k))/(val(0,c,k)/val(0,o,k))
                                              if val(1,o,k) and val(0,o,k) and val(0,c,k) else None for k in ["median","p95"])))
                    for s in ["original","automatic"]:
                        c,o = s+"-int",s+"-off"
                        fusion_rows.append((order,target,rows,scenario,metric,"typed interaction",s,
                                            *((val(1,c,k)/val(1,o,k))/(val(0,c,k)/val(0,o,k))
                                              if val(1,o,k) and val(0,o,k) and val(0,c,k) else None for k in ["median","p95"])))
    export(out / "fusion.csv", ["order","target","rows","scenario","metric","comparison","mode","median_ratio","p95_ratio"], fusion_rows)
    # Join independent observations by design cell, never pool timings.
    prior = {}
    with (CLONE_RESULTS / "stats/ratios.csv").open(newline="") as file:
        for row in csv.DictReader(file):
            key = (int(row["fusion"]), row["order"], row["target"], int(row["rows"]),
                   row["scenario"], row["metric"], row["comparison"],
                   row["candidate"], row["reference"])
            prior[key] = (row["median_ratio"], row["p95_ratio"])
    comparisons = []
    for entry in ratios:
        f, o, t, rows, scenario, metric, comp, candidate, reference, med, p95 = entry
        if comp not in ["automatic", "wasm/js"]:
            continue
        key = (f, o, t, rows, scenario, metric, comp.replace("automatic", "clone"),
               candidate.replace("automatic", "clone"), reference.replace("automatic", "clone"))
        comparisons.append((*entry, *prior[key]))
    export(out / "prior.csv", ["fusion","order","target","rows","scenario","metric","comparison",
                               "candidate","reference","automatic_median_ratio","automatic_p95_ratio",
                               "clone_median_ratio","clone_p95_ratio"], comparisons)
    print(f"Verified {len(raw_manifest)} raw members, {len(browser_manifest)} browser members, {len(runner_manifest)} runner hashes, {len(timestamps)} serial report starts.")
    print(f"Recomputed {len(stats)} median/p95 pairs, {len(ratios)} ratio pairs, {len(fusion_rows)} fusion ratio pairs.")
    print(f"Checked {len(pinned)} original compiler/input pins; unchanged workbook, frontend, scalar-off C and timed fixtures match prior evidence as applicable.")
    print(f"Compared {len(comparisons)} ratios with independently retained source-clone ratios, without pooling.")
    print("All traces, resets, samples, reported summaries and artifact bindings match.")


if __name__ == "__main__":
    main()

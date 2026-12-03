#!/usr/bin/env python3
"""Recompute timings and validate the archived serial tail-replacement experiment; no execution of artifacts."""
import argparse
import csv
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
import statistics
import struct
import tarfile

RUN = "tail-comparison-1796272400"
MODES = ["product-ready", "product-scan", "ready-f1-t0", "ready-f1-t1",
         "scan-f1-t0", "scan-f1-t1", "ready-f0-t0", "ready-f0-t1"]
SCENARIOS = ["dense", "sparse", "switch", "churn", "diamond"]
CASES = [(rows, scenario) for rows in (128, 1280) for scenario in SCENARIOS]
BLOCKS = ["forward", "reverse"]
KEYS = ["core", "bridge", "total", "outer"]
NODE_DIGEST = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM_DIGEST = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
HERE = Path(__file__).resolve().parent
PRIOR = HERE.parents[2] / "continuation-allocation/results"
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
    parser.add_argument("automatic", type=Path, help="extracted ../evidence.tar.gz")
    parser.add_argument("browser", type=Path, help="extracted ../browser/evidence.tar.gz")
    parser.add_argument("output", type=Path, help="fresh CSV output directory")
    args = parser.parse_args()
    raw, src, bsrc, out = args.raw, args.automatic, args.browser, args.output
    browser_root = bsrc / "browser"
    raw_manifest = check_manifest(raw, HERE / "raw.sha256")
    auto_manifest = check_manifest(src, HERE / "../evidence.sha256")
    browser_manifest = check_manifest(bsrc, HERE / "../browser/evidence.sha256")
    assert len(raw_manifest) == 27 and len(auto_manifest) == 737 and len(browser_manifest) == 948
    for path in auto_manifest.keys() & browser_manifest.keys():
        assert auto_manifest[path] == browser_manifest[path], path
    # Verify original runner sources. The archive script was amended after timing
    # to require fresh output; its exact historical bytes remain beside it.
    repo = HERE.parents[3]
    runners = manifest_entries(HERE / "../runners.sha256")
    for path, digest in runners.items():
        actual = repo / path
        if actual.name == "archive.sh":
            actual = actual.with_name("archive-original.sh")
        assert sha(actual) == digest, path
    brunners = check_manifest(repo, browser_root / "runners.sha256")
    assert sha(raw / "timing-input/node-replay.mjs") == brunners[
        "experiments/spreadsheet-dense-followup/baseline/replay.mjs"]
    for archived, current in [("timing-matrix.sh", "../timing-matrix.sh"),
                              ("browser-timing.sh", "../browser/timing.sh")]:
        assert sha(raw / "timing-input" / archived) == sha(HERE / current)
    # Establish true prior product identity with the separate continuation campaign.
    prior_hashes = manifest_entries(PRIOR / "SHA256SUMS")
    for path in ["evidence.sha256", "evidence.tar.gz"]:
        assert sha(PRIOR / path) == prior_hashes[path]
    prior = manifest_entries(PRIOR / "evidence.sha256")
    with tarfile.open(PRIOR / "evidence.tar.gz", "r:gz") as archive:
        checked = {}
        for member in archive:
            assert member.isfile() and member.name not in checked
            checked[member.name] = hashlib.sha256(archive.extractfile(member).read()).hexdigest()
        assert checked == prior
    assert sha(browser_root / "lean-ready.sha256") == prior["lean-ready.sha256"]
    reference = browser_root / "lean-ready/web"
    reference_manifest = check_manifest(reference, browser_root / "lean-ready.sha256")
    assert sha(reference / "spreadsheet.rizz") == WORKBOOK_DIGEST
    assert sha(reference / "src/spreadsheet/js-engine.js") == JS_DIGEST
    assert (src / "modes.txt").read_text().splitlines() == MODES
    assert (browser_root / "modes.txt").read_text().splitlines() == MODES
    compiler = sha(raw / "compiler.exe")
    assert compiler == "26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769"
    pin = read(src / "product-compiler-pin.json")
    assert pin["commit"] == "966f97f9eb490d6582877c2b299e084f88e9c874"
    assert pin["compiler_sha256"] == "b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798"
    inputs = manifest_entries(src / "inputs.sha256")
    assert inputs["compiler.exe"] == compiler
    assert sha(src / "new/web/.build/spreadsheet.c") == inputs["new/web/.build/spreadsheet.c"]
    compiler_inputs = manifest_entries(src / "compiler-input.sha256")
    assert {Path(p).name: h for p,h in compiler_inputs.items()} == {
        "main.exe": compiler, "heap.h": inputs["new/src/runtime/heap.h"]}
    fixture_hashes, traces = {}, {}
    for rows, scenario in CASES:
        name = f"{rows}-{scenario}.bin"
        digest = sha(src / "fixtures" / name)
        assert digest == inputs["fixtures/" + name] == prior["fixtures/" + name]
        fixture_hashes[name] = digest
        traces[name] = fixture(src / "fixtures" / name, rows)
    native_oracle = read(src / "native-verification.json")
    assert native_oracle == read(browser_root / "native-verification.json")
    assert native_oracle["fixtures"] == fixture_hashes and native_oracle["phase"] == "verify"
    verification = read(src / "node-verification.json")
    assert verification == read(browser_root / "node-verification.json")
    assert set(native_oracle["builds"]) == set(MODES)
    for phase in ("production", "counted"):
        assert set(verification[phase]) == {"js", *MODES}
    builds, manifests, verified, bundles = {}, {}, {}, {}
    product_matches = 0
    for mode in MODES:
        product = mode.startswith("product-")
        fusion = int("-f1-" in mode)
        tail = int(mode.endswith("-t1"))
        sched = (0, 1) if "scan" in mode else (4, 11)
        manifest = check_manifest(src / mode, src / f"{mode}.inputs.sha256")
        assert manifest == check_manifest(bsrc / mode, bsrc / f"{mode}.inputs.sha256")
        assert manifest == manifest_entries(browser_root / f"{mode}.inputs.sha256")
        manifests[mode] = manifest
        assert manifest["web/spreadsheet.rizz"] == WORKBOOK_DIGEST
        assert read(src / mode / "mode.json") == list(sched) == read(browser_root / mode / "mode.json")
        args_text = (src / f"{mode}.args").read_text()
        if product:
            legacy = "lean-" + mode.split("-")[1]
            assert sha(src / f"{mode}.prior.sha256") == prior[f"{legacy}.sha256"]
            assert (src / f"{mode}.pins").read_text().splitlines() == [
                "source=7f8980f9f6bacd38d9bd1356e018d1415f64deb8",
                "compiler=966f97f9eb490d6582877c2b299e084f88e9c874"]
            old_manifest = manifest_entries(src / f"{mode}.prior.sha256")
            required = [k for k in manifest if k.startswith("src/runtime/") and k.endswith(".h")]
            required += ["web/.build/spreadsheet.c", "web/.build/spreadsheet-counted.c",
                         "web/spreadsheet-host.c", "web/src/spreadsheet/js-engine.js"]
            required += [k for k in manifest if k.startswith("web/src/generated/")]
            for key in required:
                assert manifest[key] == prior[f"{legacy}/{key}"], (mode, key)
                if key.startswith(("web/.build/", "web/src/generated/")):
                    assert manifest[key] == old_manifest[key.removeprefix("web/")]
                product_matches += 1
            assert "RZ_HEAP_DELAY_FUSION=1" not in args_text and "RZ_HEAP_TAIL_REPLACEMENT" not in args_text
        else:
            assert manifest["web/.build/spreadsheet.c"] == inputs["new/web/.build/spreadsheet.c"]
            for key, digest in inputs.items():
                if key.startswith("new/src/runtime/"):
                    assert manifest[key.removeprefix("new/")] == digest
            assert f"-DRZ_HEAP_DELAY_FUSION={fusion}" in args_text
            assert f"-DRZ_HEAP_TAIL_REPLACEMENT={tail}" in args_text
        for key, digest in manifest.items():
            if key.startswith("web/src/spreadsheet/"):
                assert sha(reference / key.removeprefix("web/")) == digest
        build = read(src / "native" / mode / "build.json")
        builds[mode] = build
        assert build == native_oracle["builds"][mode]
        assert build["delayFusion"] == fusion and (build["scheduler"], build["flags"]) == sched
        assert build["driverSha256"] == runners["experiments/continuation-allocation/measurement/native.c"]
        assert build["hoSha256"] == runners["experiments/ho-auto-policy/ho-auto.h"]
        for key, digest in build["inputs"].items():
            assert manifest[key] == digest
        assert "-DSHEET_INSTRUMENT" not in build["commands"]["production"]
        assert "-DSHEET_INSTRUMENT" in build["commands"]["counted"]
        assert all(f"-DRZ_HEAP_DELAY_FUSION={fusion}" in c for c in build["commands"].values())
        for kind, digest in build["binaries"].items():
            assert sha(src / "native" / mode / kind) == digest
        vpath = src / "native" / mode / "verification.json"
        verified[mode] = sha(vpath)
        v = read(vpath)
        assert v["fixtures"] == fixture_hashes and v["builds"] == {mode: build}
        assert [c["fixture"] for c in v["cases"]] == list(fixture_hashes)
        for c, agg in zip(v["cases"], native_oracle["cases"], strict=True):
            assert c["fixture"] == agg["fixture"] and c["results"] == agg["results"][mode]
            trace, reset = traces[c["fixture"]]
            assert set(c["results"]) == {"production", "counted"}
            for entry in c["results"].values():
                assert (entry["verifiedBatches"], entry["verifiedResetBatches"], entry["disposed"]) == (len(trace), len(reset), True)
                assert (entry["scheduler"], entry["flags"]) == sched
        web = browser_root / mode / "web"
        bundle_manifest = check_manifest(web, browser_root / f"{mode}.sha256")
        check_manifest(web, browser_root / f"{mode}.frontend.sha256")
        check_manifest(web / "src/generated", browser_root / f"{mode}.imported.sha256")
        bundles[mode] = bundle_manifest
        for f in ("spreadsheet.rizz", "spreadsheet.html", "package.json", "package-lock.json", "vite.config.js"):
            assert sha(web / f) == sha(reference / f)
        for f in (reference / "src").rglob("*"):
            if f.is_file() and "generated" not in f.relative_to(reference).parts:
                assert sha(web / f.relative_to(reference)) == sha(f)
        for phase, filename in [("production", "spreadsheet"), ("counted", "spreadsheet-counted")]:
            for ext in ("mjs", "wasm"):
                name = f"src/generated/{filename}.{ext}"
                assert sha(web / name) == manifest["web/" + name]
            for engine, digest in [(mode, manifest[f"web/src/generated/{filename}.wasm"]), ("js", JS_DIGEST)]:
                v = verification[phase][engine]
                assert (v["events"], v["lifetimes"], v["sha256"], v["artifact"]) == (970, 20, NODE_DIGEST, digest)
        bv = read(browser_root / f"{mode}.browser-verification.json")
        for engine in ("js", "wasm"):
            assert (bv[engine]["batches"], bv[engine]["sha256"], bv[engine]["chromium"]) == (344, DOM_DIGEST, "159.0.8154.6")
        assert bv["wasm"]["wasmSha256"] == manifest["web/src/generated/spreadsheet.wasm"]
    assert all(manifests[m]["web/.build/spreadsheet-counted.c"] == manifests["ready-f1-t0"]["web/.build/spreadsheet-counted.c"] for m in MODES[2:])
    stats, artifacts, orders, timestamps = {}, [], [], []
    for order in BLOCKS:
        modes = MODES if order == "forward" else MODES[::-1]
        block = raw / RUN / order
        browser_block = next(block.glob("browser-*"))
        assert (browser_block / "modes.txt").read_text().splitlines() == modes
        native, node = read(block / "native.json"), read(block / "node.json")
        browsers = {m: read(browser_block / f"{m}.browser.json") for m in modes}
        nt = node["metadata"]
        timestamps.extend([timestamp(native["startedAt"]), timestamp(nt["startedAt"]),
                          *(timestamp(browsers[m]["metadata"]["startedAt"]) for m in modes)])
        assert timestamp(native_oracle["startedAt"]) < timestamp(native["startedAt"])
        assert native["phase"] == "time" and list(native["builds"]) == modes
        assert native["builds"] == builds and native["fixtures"] == fixture_hashes and native["verification"] == verified
        assert nt["names"] == ["js", *modes]
        assert (nt["warmSamples"], nt["coldSamples"], nt["preconditionReplays"], nt["seed"], nt["visibleRows"]) == (21, 0, 3, 2603905697, 12)
        assert nt["node"] == "v24.21.0" and nt["aggregation"] == "median and nearest-rank p95"
        assert [(c["rows"], c["scenario"]) for c in node["cases"]] == CASES
        for mode in modes:
            meta = browsers[mode]["metadata"]
            assert (meta["mode"], meta["command"], meta["warmSamples"], meta["preconditionReplays"], meta["seed"], meta["visibleRows"]) == (mode, "browser", 21, 3, nt["seed"], 12)
            assert meta["sampler"] == "serial JS/Wasm paired rotation"
            assert meta["viewport"] == {"width": 1440, "height": 900}
            assert meta["node"] == nt["node"] and meta["chromium"] == "159.0.8154.6" and meta["vite"] == "8.4.0"
            manifest, bundle = manifests[mode], bundles[mode]
            for ext, key in [("mjs", "loaderSha256"), ("wasm", "wasmSha256")]:
                name = f"src/generated/spreadsheet.{ext}"
                assert nt["artifacts"][mode][ext] == meta[key] == bundle[name] == manifest["web/" + name]
            assert meta["htmlSha256"] == bundle["dist/spreadsheet.html"]
            assert [v for k,v in bundle.items() if k.startswith("dist/assets/spreadsheet-") and k.endswith(".wasm")] == [meta["wasmSha256"]]
            assert [(c["rows"], c["scenario"]) for c in browsers[mode]["cases"]] == CASES
            artifacts.append([order, mode, builds[mode]["binaries"]["production"], verified[mode],
                              meta["wasmSha256"], meta["loaderSha256"], meta["htmlSha256"], JS_DIGEST])
        assert len(native["cases"]) == len(CASES)
        for i, (rows, scenario) in enumerate(CASES):
            name = f"{rows}-{scenario}.bin"
            trace, reset = traces[name]
            nc, jc = native["cases"][i], node["cases"][i]
            rotation = modes[i % len(modes):] + modes[:i % len(modes)]
            assert nc["fixture"] == name and nc["order"] == rotation == list(nc["results"])
            orders.append([order, rows, scenario, " ".join(rotation), " ".join(nt["names"]),
                           len(trace), sum(map(len, trace)), len(reset)])
            assert (jc["trace"], jc["reset"], jc["batches"], jc["actions"]) == (trace, reset, len(trace), sum(map(len, trace)))
            assert list(jc["engines"]) == nt["names"]
            for mode in modes:
                assert list(nc["results"][mode]) == ["production"]
                entry = nc["results"][mode]["production"]
                assert entry["disposed"] and (entry["scheduler"], entry["flags"]) == (builds[mode]["scheduler"], builds[mode]["flags"])
                for sample in entry["samples"]:
                    assert len(sample["batchNs"]) == len(trace)
                    assert all(isinstance(v, int) and v >= 0 for v in sample["batchNs"])
                    assert sum(sample["batchNs"]) == sample["coreNs"]
                record_stats(stats, (order, "native", rows, scenario, mode, "core"),
                             [s["coreNs"]/1e6 for s in entry["samples"]], entry["summaryMs"])
                bc = browsers[mode]["cases"][i]
                assert (bc["trace"], bc["reset"]) == (trace, reset)
                assert list(bc["engines"]) == ["js", "wasm"]
                for engine, label in [("wasm", mode), ("js", mode + "/js")]:
                    js_stats(stats, (order, "chromium", rows, scenario, label),
                             bc["engines"][engine], len(trace), browser=True)
            for mode in nt["names"]:
                entry = jc["engines"][mode]
                assert entry["cold"] == {"samples": [], "summary": {}}
                js_stats(stats, (order, "node", rows, scenario, mode), entry["warm"], len(trace))
    assert timestamps == sorted(timestamps) and len(set(timestamps)) == 20
    log = (raw / f"{RUN}.log").read_text().splitlines()
    assert log.count("Native and Node oracle reports match all eight immutable input manifests.") == 2
    assert log.count("Oracle reports match JS and all selected production/counting Wasm artifacts.") == 2
    assert [s for s in log if s.startswith("Measured ")] == [f"Measured {r}/{s}" for _ in BLOCKS for r,s in CASES]
    boundaries = [timestamp(s) for s in log if s.startswith("2026-")]
    assert len(boundaries) == 4 and boundaries[0] == boundaries[1]
    assert all(boundaries[1] <= t < boundaries[2] for t in timestamps[:10])
    assert all(boundaries[2] <= t < boundaries[3] for t in timestamps[10:])
    out.mkdir()
    export(out / "stats.csv", ["order","target","rows","scenario","engine","metric","median_ms","p95_ms"],
           [(*k, v["median"], v["p95"]) for k,v in stats.items()])
    export(out / "artifacts.csv", ["order","mode","native_production_sha256","native_verification_sha256",
                                  "wasm_sha256","loader_sha256","browser_html_sha256","js_source_sha256"], artifacts)
    export(out / "orders.csv", ["order","rows","scenario","native_case_order","node_base_order",
                               "trace_batches","trace_actions","reset_batches"], orders)
    ratios, interactions = [], []
    def divide(a, b):
        return a / b if b else None
    for order in BLOCKS:
        for target in ["native", "node", "chromium"]:
            for rows, scenario in CASES:
                for metric in (["core"] if target == "native" else KEYS):
                    prefix = (order, target, rows, scenario, metric)
                    def val(mode, statistic):
                        return stats[(order, target, rows, scenario, mode, metric)][statistic]
                    def compare(kind, candidate, ref):
                        ratios.append((*prefix, kind, candidate, ref,
                                       *(divide(val(candidate,k), val(ref,k)) for k in ("median","p95"))))
                    for design in ["ready-f1", "scan-f1", "ready-f0"]:
                        compare("tail on/off", design+"-t1", design+"-t0")
                    for mode in MODES[2:]:
                        compare("vs product", mode, "product-scan" if "scan" in mode else "product-ready")
                    for t in ("t0", "t1"):
                        compare("fusion on/off", "ready-f1-"+t, "ready-f0-"+t)
                        compare("ready/scan", "ready-f1-"+t, "scan-f1-"+t)
                    compare("ready/scan", "product-ready", "product-scan")
                    interactions.append((*prefix, "tail ratio f1/f0",
                                         *(divide(divide(val("ready-f1-t1",k),val("ready-f1-t0",k)),
                                                  divide(val("ready-f0-t1",k),val("ready-f0-t0",k)))
                                           if val("ready-f1-t0",k) and val("ready-f0-t0",k) else None
                                           for k in ("median","p95"))))
                    if target != "native":
                        for mode in MODES:
                            compare("wasm/js", mode, "js" if target == "node" else mode+"/js")
                        if target == "chromium":
                            for mode in MODES[1:]:
                                compare("js control", mode+"/js", "product-ready/js")
    header = ["order","target","rows","scenario","metric","comparison","candidate","reference","median_ratio","p95_ratio"]
    export(out / "ratios.csv", header, ratios)
    export(out / "adverse-controls.csv", header,
           [r for r in ratios if r[3] != "dense" and r[5] != "wasm/js" and any(v is not None and v > 1 for v in r[-2:])])
    export(out / "fusion.csv", ["order","target","rows","scenario","metric","comparison","median_ratio","p95_ratio"], interactions)
    print(f"Verified {len(raw_manifest)} raw, {len(auto_manifest)} automatic, {len(browser_manifest)} browser and {len(prior)} prior archive members.")
    print(f"Verified {len(runners)+len(brunners)} runner pins, {product_matches} product input matches to the exact prior archive, 10 identical oracle fixtures, 20 serial report starts.")
    print(f"Recomputed {len(stats)} median/p95 pairs, {len(ratios)} comparison pairs, {len(interactions)} interaction pairs.")
    print("All traces, resets, samples, reported summaries, artifacts and oracle report bindings match.")


if __name__ == "__main__":
    main()

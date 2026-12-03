#!/usr/bin/env python3
"""Check immutable reports and calculate ratios without running a benchmark."""
import argparse
import csv
import gzip
import hashlib
import itertools
import json
import math
from pathlib import Path
import statistics
import struct
import tarfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
MODES = [f"{s}-f1-{v}" for s in ("ready", "scan", "delta") for v in ("b", "direct")]
CASES = list(itertools.product((128, 1280), ("dense", "sparse", "switch", "churn", "diamond")))
ORDERS = ("forward", "reverse")
METRICS = ("core", "bridge", "total", "outer")
ORACLE = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"
N = 21


def sha(data):
    return hashlib.sha256(data).hexdigest()


def manifest(path):
    data = {}
    for line in path.read_text().splitlines():
        digest, name = line.split("  ", 1)
        assert name not in data
        data[name] = digest
    return data


def archive(path, pin):
    result = {}
    with tarfile.open(path, "r:gz") as tar:
        for member in tar:
            if member.isdir():
                continue
            assert member.isfile() and member.name not in result, member.name
            data = tar.extractfile(member).read()
            assert sha(data) == pin[member.name], member.name
            result[member.name] = data
    assert result.keys() == pin.keys(), (path, result.keys() ^ pin.keys())
    print(f"{path.name}: {len(result)} exact member hashes")
    return result


def fixture(data):
    words = struct.unpack(f"<{len(data)//4}i", data)
    rows, count = words[:2]
    i = 2 + rows * 8
    initial = words[2:i]

    def batches(n):
        nonlocal i
        result = []
        for _ in range(n):
            size, effective = words[i:i+2]
            assert 0 <= effective <= size
            i += 2
            result.append([list(words[j:j+3]) for j in range(i, i+size*3, 3)])
            i += size*3 + rows*8
        return result

    trace = batches(count)
    resets = words[i]
    i += 1
    reset = batches(resets)
    assert i == len(words) and words[-rows*8:] == initial
    return rows, trace, reset


def summary(values):
    assert len(values) == N and all(math.isfinite(x) and x >= 0 for x in values)
    return {"median": statistics.median(values), "p95": sorted(values)[math.ceil(.95*N)-1]}


def near(a, b):
    assert math.isclose(a, b, rel_tol=1e-10, abs_tol=1e-8), (a, b)


def check_summary(actual, expected):
    assert actual.keys() == expected.keys()
    for key in actual:
        near(actual[key], expected[key])


def timed(result, batch_count, browser):
    assert len(result["samples"]) == N and set(result["summary"]) == set(METRICS)
    sums = {m: [] for m in METRICS}
    for sample in result["samples"]:
        values = sample["sum"] if browser else sample
        batches = sample["batches"]
        assert len(batches) == batch_count
        for b in batches:
            assert set(b) == set(METRICS) - {"outer"}
            assert all(math.isfinite(v) and v >= 0 for v in b.values())
            near(b["total"], b["core"] + b["bridge"])
        for m in METRICS:
            v = values[m]
            assert math.isfinite(v) and v >= 0
            if m != "outer":
                near(v, sum(b[m] for b in batches))
            sums[m].append(v)
        near(values["total"], values["core"] + values["bridge"])
        assert values["outer"] + 1e-8 >= values["total"]
    out = {m: summary(v) for m,v in sums.items()}
    for m in METRICS:
        check_summary(out[m], result["summary"][m])
    return out


def run(out):
    assert sha((HERE/"raw.tar.gz").read_bytes()) == manifest(HERE/"archive.sha256")["raw.tar.gz"]
    raw = archive(HERE/"raw.tar.gz", manifest(HERE/"raw.sha256"))
    assert set(raw) == {"timing-window.log", *[f"core/{o}/{t}.json" for o in ORDERS for t in ("native","node")], *[f"dom-{o}/modes.txt" for o in ORDERS], *[f"dom-{o}/{m}.browser.json" for o in ORDERS for m in MODES]}
    fdir = ROOT/"feasibility"
    vdir = ROOT/"verification"/"archive"
    feas = archive(fdir/"evidence.tar.gz", manifest(fdir/"evidence.sha256"))
    browser = archive(vdir/"browser-evidence.tar.gz", manifest(vdir/"browser-evidence.sha256"))
    check = json.loads(feas["check.json"])
    assert (fdir/"check.json").read_bytes() == feas["check.json"]
    assert check["oracle"] == ORACLE
    for name in ("native-verification.json", "node-verification.json"):
        assert gzip.decompress((vdir/(name+".gz")).read_bytes()) == feas[name]
    nv = json.loads(feas["native-verification.json"])
    jv = json.loads(feas["node-verification.json"])
    bv = json.loads(browser["node-verification.json"])
    assert jv == bv
    assert list(nv["builds"]) == MODES
    assert browser["timing-modes.txt"].decode().splitlines() == MODES
    plans = {}
    for rows, scenario in CASES:
        name = f"{rows}-{scenario}.bin"
        data = feas[f"fixtures/{name}"]
        assert sha(data) == nv["fixtures"][name]
        r, trace, reset = fixture(data)
        assert r == rows
        plans[rows,scenario] = trace, reset
    for kind in ("production", "counted"):
        for mode in ["js", *MODES]:
            report = jv[kind][mode]
            assert (report["events"], report["lifetimes"], report["sha256"]) == (970,20,ORACLE)
            if mode == "js":
                path = "ready-f1-b/web/src/spreadsheet/js-engine.js"
                assert report["artifact"] == sha(feas[path]) == sha(browser[path])
                continue
            prefix = f"{mode}/web/src/generated/spreadsheet" + ("-counted" if kind == "counted" else "")
            for ext in ("mjs","wasm"):
                path = f"{prefix}.{ext}"
                digest = sha(feas[path])
                assert digest == sha(browser[path]) == check["builds"][mode]["wasm"][path.split("/")[-1]]["sha256"]
                if ext == "wasm":
                    assert digest == report["artifact"]
            path = f"native/{mode}/{kind}"
            assert sha(feas[path]) == nv["builds"][mode]["binaries"][kind] == check["builds"][mode]["native"][kind]["sha256"]
    for mode in MODES:
        build = nv["builds"][mode]
        assert build == json.loads(feas[f"native/{mode}/build.json"])
        assert (build["scheduler"],build["flags"]) == {"ready":(4,11),"scan":(0,1),"delta":(3,9)}[mode.split("-")[0]]
        assert build["delayFusion"] == 1
        assert build["driverSha256"] == sha((ROOT.parent/"continuation-allocation/measurement/native.c").read_bytes())
        assert build["hoSha256"] == sha((ROOT.parent/"ho-auto-policy/ho-auto.h").read_bytes())
        for path, digest in build["inputs"].items():
            assert sha(feas[f"{mode}/{path}"]) == digest
        rep = json.loads(feas[f"native/{mode}/verification.json"])
        assert rep["fixtures"] == nv["fixtures"] and rep["builds"] == {mode:build}
        assert rep["cases"] == [{"fixture":c["fixture"],"results":c["results"][mode]} for c in nv["cases"]]
        for (rows,scenario), case in zip(CASES,rep["cases"],strict=True):
            trace, reset = plans[rows,scenario]
            assert case["fixture"] == f"{rows}-{scenario}.bin"
            for kind in ("production","counted"):
                rec = case["results"][kind]
                assert rec["disposed"] and (rec["scheduler"],rec["flags"]) == (build["scheduler"],build["flags"])
                assert (rec["verifiedBatches"],rec["verifiedResetBatches"]) == (len(trace),len(reset))
        dom = json.loads(browser[f"{mode}.browser-verification.json"])
        assert browser[f"{mode}.browser-verification.stderr"] == b""
        for engine in ("js","wasm"):
            assert (dom[engine]["batches"],dom[engine]["sha256"]) == (344,DOM)
        assert "wasmSha256" not in dom["js"]
        assert dom["wasm"]["wasmSha256"] == jv["production"][mode]["artifact"]
    print("Native fixtures, inputs, binaries, per-mode verification reports, Node and browser production/counting artifacts and exact oracle records match.")
    measures = {}
    counts = dict(native=0,node=0,browser=0)
    browser_zeros = browser_batches = 0
    quantization = {engine:[0,0] for engine in ("js","wasm")}
    start_times = []
    browser_starts = []
    for order in ORDERS:
        modes = MODES if order == "forward" else MODES[::-1]
        nat = json.loads(raw[f"core/{order}/native.json"])
        start_times.append(nat["startedAt"])
        assert nat["phase"] == "time" and nat["fixtures"] == nv["fixtures"]
        assert nat["builds"] == nv["builds"] and list(nat["builds"]) == modes
        for m in modes:
            assert nat["verification"][m] == sha(feas[f"native/{m}/verification.json"])
        for index, ((rows,scenario), case) in enumerate(zip(CASES,nat["cases"],strict=True)):
            trace, reset = plans[rows,scenario]
            assert case["fixture"] == f"{rows}-{scenario}.bin"
            i = index % len(modes)
            assert case["order"] == list(case["results"]) == modes[i:]+modes[:i]
            for m in modes:
                assert set(case["results"][m]) == {"production"}
                rec = case["results"][m]["production"]
                assert rec["disposed"] and (rec["scheduler"],rec["flags"]) == (nv["builds"][m]["scheduler"],nv["builds"][m]["flags"])
                times = []
                for sample in rec["samples"]:
                    assert len(sample["batchNs"]) == len(trace)
                    assert all(type(x) is int and x >= 0 for x in sample["batchNs"])
                    assert sample["coreNs"] == sum(sample["batchNs"])
                    times.append(sample["coreNs"]/1e6)
                summ = summary(times)
                check_summary(summ, rec["summaryMs"])
                measures["native",order,rows,scenario,m] = {"core":summ}
                counts["native"] += len(times)
        node = json.loads(raw[f"core/{order}/node.json"])
        meta = node["metadata"]
        start_times.append(meta["startedAt"])
        assert (meta["warmSamples"],meta["coldSamples"],meta["preconditionReplays"],meta["seed"],meta["visibleRows"]) == (N,0,3,2603905697,12)
        assert meta["names"] == ["js",*modes] and list(meta["artifacts"]) == modes
        for m in modes:
            assert meta["artifacts"][m] == {ext:sha(feas[f"{m}/web/src/generated/spreadsheet.{ext}"]) for ext in ("mjs","wasm")}
        for (rows,scenario), case in zip(CASES,node["cases"],strict=True):
            trace,reset = plans[rows,scenario]
            assert (case["rows"],case["scenario"],case["trace"],case["reset"]) == (rows,scenario,trace,reset)
            assert (case["batches"],case["actions"]) == (len(trace),sum(map(len,trace)))
            assert list(case["engines"]) == ["js",*modes]
            for m,rec in case["engines"].items():
                assert rec["cold"] == {"samples":[],"summary":{}}
                measures["node",order,rows,scenario,m] = timed(rec["warm"],len(trace),False)
                counts["node"] += N
        assert raw[f"dom-{order}/modes.txt"].decode().splitlines() == modes
        started = []
        for m in modes:
            report = json.loads(raw[f"dom-{order}/{m}.browser.json"])
            meta = report["metadata"]
            started.append(meta["startedAt"])
            assert (meta["mode"],meta["command"],meta["warmSamples"],meta["preconditionReplays"],meta["seed"],meta["visibleRows"]) == (m,"browser",N,3,2603905697,12)
            assert meta["sampler"] == "serial JS/Wasm paired rotation"
            assert meta["chromium"] == json.loads(browser[f"{m}.browser-verification.json"])["wasm"]["chromium"]
            assert meta["wasmSha256"] == sha(browser[f"{m}/web/src/generated/spreadsheet.wasm"])
            assert meta["loaderSha256"] == sha(browser[f"{m}/web/src/generated/spreadsheet.mjs"])
            assert meta["htmlSha256"] == sha(browser[f"{m}/web/dist/spreadsheet.html"])
            for (rows,scenario), case in zip(CASES,report["cases"],strict=True):
                trace, reset = plans[rows,scenario]
                assert (case["rows"],case["scenario"],case["trace"],case["reset"]) == (rows,scenario,trace,reset)
                assert list(case["engines"]) == ["js","wasm"]
                for engine,rec in case["engines"].items():
                    name = m if engine == "wasm" else m+"/js"
                    measures["browser",order,rows,scenario,name] = timed(rec,len(trace),True)
                    counts["browser"] += N
                    for sample in rec["samples"]:
                        for batch in sample["batches"]:
                            browser_zeros += batch["core"] == 0
                            browser_batches += 1
                            quantization[engine][0] += batch["core"] == 0
                            quantization[engine][1] += 1
                            assert abs(batch["core"] - round(batch["core"]/.005)*.005) < 1e-6
        browser_starts.extend(started)
        assert started == sorted(started) and len(set(started)) == len(modes)
    from datetime import datetime
    combined = [datetime.fromisoformat(x) for x in start_times + browser_starts]
    assert combined == sorted(combined)
    print(f"Browser core readings on 0.005 ms grid (zero/total by engine): {quantization}.")
    assert counts == {"native":2520,"node":2940,"browser":5040}
    print(f"Warm samples: {counts}; browser zero core batch readings: {browser_zeros}/{browser_batches}.")
    print("All retained summaries, batch sums, trace/reset arrays and recorded orders agree. Node/browser precondition counts and order policies are recorded, not per-sample execution logs.")
    print(raw["timing-window.log"].decode(),end="")
    fields = ["target","order","rows","scenario","numerator","denominator","metric","statistic","numerator_ms","denominator_ms","ratio"]
    with (out/"ratios.csv").open("x") as f:
        writer = csv.writer(f)
        writer.writerow(fields)
        def emit(target,order,rows,scenario,a,b,va,vb):
            for metric in va:
                for stat in ("median","p95"):
                    x,y = va[metric][stat],vb[metric][stat]
                    writer.writerow([target,order,rows,scenario,a,b,metric,stat,x,y,x/y if y else ""])
        for target in ("native","node","browser"):
            for order, (rows,scenario) in itertools.product(ORDERS,CASES):
                get = lambda m:measures[target,order,rows,scenario,m]
                for sched in ("ready","scan","delta"):
                    a,b = (f"{sched}-f1-{v}" for v in ("direct","b"))
                    emit(target,order,rows,scenario,a,b,get(a),get(b))
                for v in ("b","direct"):
                    for a,b in itertools.combinations([f"{s}-f1-{v}" for s in ("ready","delta","scan")],2):
                        emit(target,order,rows,scenario,a,b,get(a),get(b))
                if target != "native":
                    for a in MODES:
                        b = "js" if target == "node" else a+"/js"
                        emit(target,order,rows,scenario,a,b,get(a),get(b))
            for rows,scenario in CASES:
                names = [m for t,o,r,s,m in measures if (t,o,r,s)==(target,"reverse",rows,scenario)]
                for name in names:
                    emit(target,"reverse/forward",rows,scenario,name,name,
                         measures[target,"reverse",rows,scenario,name],measures[target,"forward",rows,scenario,name])
    old = manifest(ROOT.parent/"tail-retention-overhead/feasibility/evidence.sha256")
    for mode in ("ready-f1-b", "scan-f1-b"):
        for kind in ("production", "counted"):
            name = f"native/{mode}/{kind}"
            assert old[name] != sha(feas[name])
            print(f"Rebuilt {name}: prior {old[name]}, current {sha(feas[name])}")
        for name in (f"{mode}/src/runtime/heap.h", f"{mode}/web/.build/spreadsheet.c"):
            assert old[name] == sha(feas[name])
        for suffix in ("spreadsheet.mjs","spreadsheet.wasm","spreadsheet-counted.mjs","spreadsheet-counted.wasm"):
            name = f"{mode}/web/src/generated/{suffix}"
            assert old[name] == sha(feas[name])
        print(f"{mode}: all four Wasm/loader hashes identical to prior feasibility archive.")
    print("Wrote ratios.csv (ratio of median or p95; no pooling or per-sample cross-engine subtraction).")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    args.output_dir.mkdir()
    run(args.output_dir)

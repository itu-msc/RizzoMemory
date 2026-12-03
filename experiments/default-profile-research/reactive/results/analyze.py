#!/usr/bin/env python3
"""Offline audit and statistics for the retained reactive timing window."""
import ast
import csv
import gzip
import hashlib
import json
import math
import statistics
import tarfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
PREP = HERE.parent
CASES = {
    "list-heavy": ("app", ["heavy", "256", "0", "128"]),
    "web-frp": ("app", ["web-frp", "1", "0", "512"]),
    "list-small": ("ho", ["list", "8", "0", "512"]),
    "list-quarter": ("ho", ["list", "256", "768", "128"]),
    "map-scan-small": ("ho", ["map-scan", "8", "0", "512"]),
    "map-scan-quarter": ("ho", ["map-scan", "256", "768", "128"]),
    "mixed-half": ("ho", ["mixed", "128", "128", "256"]),
    "churn": ("scheduler", ["17", "2048"]),
}
COMPARISONS = [
    ("scan-base", "ready-base"), ("scan-dense", "ready-dense"),
    ("scan-base-ho1", "ready-base"), ("scan-dense-ho1", "ready-dense"),
    ("scan-base", "ready-base-ho0"),
]
FORCED = {"list-small", "list-quarter", "mixed-half"}


def sha(data):
    return hashlib.sha256(data).hexdigest()


def load(path):
    return json.loads(path.read_bytes())


def oracle(row):
    return {k: row[k] for k in ("kind", "digest", "active", "idle", "event_count", "event_digests", "trace_sha256") if k in row} | {
        phase: row[phase]["signals"] for phase in ("setup", "events", "teardown") if phase in row
    }


def binary_name(platform, variant, group, mode):
    return f"{platform}/{variant}-{group}-{mode}" + (".js" if platform == "wasm" else "")


def stats(xs):
    # Nearest-rank empirical p95. With 6 or 12 observations this is the maximum.
    return statistics.median(xs), sorted(xs)[math.ceil(.95 * len(xs)) - 1]


def table(path, records):
    with path.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(records[0]), delimiter="\t", lineterminator="\n")
        writer.writeheader()
        writer.writerows(records)


def main():
    raw = gzip.decompress((HERE / "reactive.json.gz").read_bytes())
    assert sha(raw) == (HERE / "reactive.json.sha256").read_text().split()[0]
    report = json.loads(raw)
    manifest_bytes = (PREP / "manifest.json").read_bytes()
    verification_bytes = (PREP / "verification.json").read_bytes()
    assert sha(manifest_bytes) == report["manifest_sha256"]
    assert sha(verification_bytes) == report["verification_sha256"]
    manifest, verification = map(json.loads, (manifest_bytes, verification_bytes))
    original = (HERE / "preparation-run.py").read_bytes()
    corrected = (HERE / "timing-run.py").read_bytes()
    assert sha(original) == manifest["source_runner"]
    tree = ast.parse(corrected)
    loader = next(ast.literal_eval(n.value) for n in tree.body
                  if isinstance(n, ast.Assign) and isinstance(n.targets[0], ast.Name)
                  and n.targets[0].id == "WASM_TIMING_LOADER")
    assert report["cpu"] == 4 and report["pairs"] == 12
    work = Path((PREP / "work-path.txt").read_text().strip())
    cwd = manifest["commands"][0]["cwd"]
    node = manifest["tools"]["node"]["path"]

    # Bind the exact retained generated source, counted runtime and host archive.
    source_tar = gzip.decompress((PREP / "sources.tar.gz").read_bytes())
    assert sha(source_tar) == "25a0031709a34ee98da3e77ffb3c7f4ad5913f7a5d9cd3d9924aa35ea44a2126"
    with tarfile.open(PREP / "sources.tar.gz") as t:
        expected = {f"drivers/{k}": v for k, v in manifest["hosts"].items()}
        expected.update({f"runtime-counted/{k}": v for k, v in manifest["counted_runtime"].items()})
        expected.update({f"{k}.rizz": v for k, v in manifest["source"].items()})
        for key, meta in manifest["generated"].items():
            expected[f"{key}/model.c"] = meta["plain"]
            expected[f"{key}/counted/model.c"] = meta["counted"]
        for name, digest in expected.items():
            assert sha(t.extractfile(name).read()) == digest, name

    files = {k: v for k, v in manifest["binaries"].items()
             if k.endswith(("-plain", "-plain.js", "-plain.wasm"))}
    with tarfile.open(HERE / "measured.tar.gz") as t:
        assert set(t.getnames()) == set(files) | {"manifest.json"}
        assert t.extractfile("manifest.json").read() == manifest_bytes
        for name, meta in files.items():
            data = t.extractfile(name).read()
            assert len(data) == meta["bytes"] and sha(data) == meta["sha256"], name
            if name.endswith(".js"):
                assert data.count(b"var ENV={};") == 1

    # Recheck all retained timer-disabled stdout, configurations and oracle fields.
    references, expected_verify = {}, []
    for case, (group, args) in CASES.items():
        for variant, meta in manifest["variants"].items():
            # Manifest keys are sorted, so verify command order separately below.
            if meta["ho_policy"] != "auto" and case not in FORCED:
                continue
            for platform in ("native", "wasm"):
                modes = ("plain", "counted", "sanitize") if platform == "native" else ("plain", "counted")
                for mode in modes:
                    label = f"{case}/{variant}/{platform}/{mode}"
                    row = verification["rows"][label]
                    lines = gzip.decompress((PREP / "raw" / (label.replace("/", "--") + ".gz")).read_bytes()).decode().splitlines()
                    parsed = json.loads(lines[-1])
                    if group == "scheduler":
                        parsed["trace_sha256"] = sha(("\n".join(lines[:-1]) + "\n").encode())
                    assert row == parsed, label
                    assert row["configuration"] == meta["config"]
                    assert row["step_ns"] == 0 and row["teardown"]["signals"] == 0
                    ref = references.setdefault(case, oracle(row))
                    assert oracle(row) == ref
                    if mode == "counted":
                        p = row["teardown"]["profile"]["counts"]
                        assert p["live_requested_bytes"] == 0 and p["malloc_calls"] == p["free_calls"]
                        assert p["pap_alloc"] == p["pap_free"] and row["teardown"]["live_edges"] == 0
                        assert p["malloc_requested_bytes"] + p["realloc_new_bytes"] == p["free_requested_bytes"] + p["realloc_old_bytes"]
                    argv = ([node] if platform == "wasm" else []) + [str(work / binary_name(platform, variant, group, mode)), *args]
                    expected_verify.append({"argv": argv, "cwd": cwd, "timing": False})
    assert len(expected_verify) == len(verification["rows"]) == 205
    assert sorted(expected_verify, key=lambda c: c["argv"]) == sorted(verification["commands"], key=lambda c: c["argv"])

    comparisons, upgrades, commands, expected_rows, used = [], [], [], set(), set()
    for platform in ("native", "wasm"):
        for case, (group, args) in CASES.items():
            for l, r in COMPARISONS if case in FORCED else COMPARISONS[:2]:
                key = f"{platform}/{case}/{l}={r}"
                expected_rows.add(key)
                row = report["rows"][key]
                a, b = (row["samples_ns"][v] for v in (l, r))
                assert len(a) == len(b) == 12 and min(a + b) > 0
                ratios = [y / x for x, y in zip(a, b, strict=True)]
                assert ratios == row["ready_over_scan"]
                assert statistics.median(ratios) == row["median_ratio"]
                orders = [[l, r] if i % 2 == 0 else [r, l] for i in range(12)]
                assert orders == row["orders"]
                for order in orders:
                    for v in order:
                        name = binary_name(platform, v, group, "plain")
                        used.add(name)
                        if platform == "wasm":
                            used.add(name.replace(".js", ".wasm"))
                        argv = ["taskset", "-c", str(report["cpu"])]
                        if platform == "wasm":
                            argv += [node, "-e", loader]
                        argv += [str(work / name), *args]
                        commands.append({"argv": argv, "cwd": cwd, "timing": True})
                        assert oracle(verification["rows"][f"{case}/{v}/{platform}/plain"]) == references[case]
                for order, sl in (("AB", slice(0, None, 2)), ("BA", slice(1, None, 2)), ("pooled", slice(None))):
                    am, ap = stats(a[sl])
                    bm, bp = stats(b[sl])
                    rm, rp = stats(ratios[sl])
                    comparisons.append(dict(platform=platform, case=case, scan=l, ready=r, order=order,
                                            n=len(a[sl]), scan_median_ns=am, scan_p95_ns=ap,
                                            ready_median_ns=bm, ready_p95_ns=bp,
                                            paired_ready_over_scan_median=rm, paired_ready_over_scan_p95=rp,
                                            marginal_p95_ready_over_scan=bp/ap))
            # These are independent samples from different comparison blocks.
            for scheduler in ("scan", "ready"):
                for ho in ("auto", "forced1") if case in FORCED else ("auto",):
                    base_pair = "scan-base=ready-base" if ho == "auto" else "scan-base-ho1=ready-base"
                    dense_pair = "scan-dense=ready-dense" if ho == "auto" else "scan-dense-ho1=ready-dense"
                    bvar = scheduler + "-base" + ("-ho1" if ho == "forced1" and scheduler == "scan" else "")
                    dvar = scheduler + "-dense" + ("-ho1" if ho == "forced1" and scheduler == "scan" else "")
                    base = report["rows"][f"{platform}/{case}/{base_pair}"]["samples_ns"][bvar]
                    dense = report["rows"][f"{platform}/{case}/{dense_pair}"]["samples_ns"][dvar]
                    for order, sl in (("AB", slice(0, None, 2)), ("BA", slice(1, None, 2)), ("pooled", slice(None))):
                        bm, bp = stats(base[sl])
                        dm, dp = stats(dense[sl])
                        upgrades.append(dict(platform=platform, case=case, scheduler=scheduler,
                                             comparison_block=ho, order=order, n_per_block=len(base[sl]),
                                             base_median_ns=bm, base_p95_ns=bp, dense_median_ns=dm,
                                             dense_p95_ns=dp, dense_over_base_median=dm/bm,
                                             dense_over_base_p95=dp/bp))
    assert expected_rows == set(report["rows"]) and commands == report["commands"]
    assert used == set(files) and len(commands) == 1200
    counts = load(PREP / "summary.json")
    assert len(counts) == 82
    count_rows = []
    for label, row in sorted(counts.items()):
        platform, case, variant = label.split("/")
        verified = verification["rows"][f"{case}/{variant}/{platform}/counted"]
        expected_ho = {"list-small":4096, "list-quarter":32768, "mixed-half":16384}.get(case,0) * verified["configuration"]["ho"]
        assert row["ho_hits"] == expected_ho
        phase, setup = verified["events"], verified.get("setup", {})
        cur = phase["profile"]["counts"]
        old = setup.get("profile", {}).get("counts", {})
        for k in ("malloc_calls", "realloc_calls", "advances", "ho_hits"):
            assert row[k] == cur[k] - old.get(k, 0)
        assert row["requested_bytes"] == sum(cur[k]-old.get(k,0) for k in ("malloc_requested_bytes","realloc_new_bytes"))
        assert row["peak_requested_bytes"] == cur["peak_requested_bytes"]
        assert row["destination_hits"] == phase["destination_hits"] - setup.get("destination_hits",0)
        for k in ("index_peak_bytes", "index_peak_live_bytes", "index_peak_reserved_bytes"):
            assert row[k] == phase[k]
        assert row["index_bytes_at_snapshot"] == phase["index_bytes"]
        name = binary_name(platform, variant, CASES[case][0], "plain")
        assert row["production_binary_bytes"] == files[name if platform=="native" else name.replace(".js",".wasm")]["bytes"]
        if platform == "wasm":
            assert row["production_node_js_bytes"] == files[name]["bytes"]
        count_rows.append(dict(platform=platform, case=case, variant=variant, **(row | {"production_node_js_bytes": row.get("production_node_js_bytes","")})))
    table(HERE / "comparisons.tsv", comparisons)
    table(HERE / "dense-upgrades.tsv", upgrades)
    table(HERE / "resources.tsv", count_rows)
    print(f"PASS: {len(expected_rows)} comparisons, {len(commands)} timed commands, {len(files)} measured files, "
          f"{len(expected_verify)} verification outputs, {len(counts)} counted rows")


if __name__ == "__main__":
    main()

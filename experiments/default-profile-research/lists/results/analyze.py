#!/usr/bin/env python3
"""Check archived evidence and summarize timings offline. Runs no benchmark."""
import gzip
import hashlib
import itertools
import json
import math
from pathlib import Path
import statistics
import sys
import tarfile

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
LISTS = HERE.parent
sys.path.insert(0, str(LISTS))
from run import CASES, MODES, TARGETS, KINDS, REV, COMPILER_SHA, oracle, case_name

PAIRS = (("scan-base", "ready-base"), ("scan-dense", "ready-dense"),
         ("scan-base", "scan-dense"), ("ready-base", "ready-dense"))
ORDERS = ("forward", "reverse")


def sha(data):
    return hashlib.sha256(data).hexdigest()


def read(name):
    return (LISTS / name).read_bytes()


def main():
    manifest = json.loads(read("manifest.json"))
    verification = json.loads(read("verification.json"))
    manifest_sha = sha(read("manifest.json"))
    verification_sha = sha(read("verification.json"))
    assert verification["manifest_sha256"] == manifest_sha
    assert manifest["revision"] == REV
    assert manifest["compiler_sha256"] == COMPILER_SHA
    assert manifest["cases"] == [list(case) for case in CASES]
    assert manifest["digests"] == {case_name(c): oracle(c) for c in CASES}
    assert manifest["dimensions"] == {
        case_name(c): [2**21 // c[2], 16384 // c[2]] for c in CASES
    }

    with tarfile.open(LISTS / "prepared.tar.gz") as archive:
        members = {m.name.removeprefix("prepared/"): m
                   for m in archive.getmembers() if m.isfile()}
        assert set(members) == set(manifest["hashes"]) | {"manifest.json", "verification.json"}
        def artifact(name):
            return archive.extractfile(members[name]).read()
        for name, expected in manifest["hashes"].items():
            assert sha(artifact(name)) == expected, name
        for name in ("manifest.json", "verification.json", "driver.c", "counting.h"):
            assert artifact(name) == read(name), name
        assert len({manifest["hashes"][f"{mode}/model.c"] for mode in MODES}
                   | {manifest["hashes"][f"generated-{variant}/model.c"]
                      for variant in ("base", "dense")}) == 1
        for mode, target in itertools.product(MODES, TARGETS):
            scheduler, dense = MODES[mode]
            macros = manifest["macros"][f"{mode}/{target}"]
            for key, value in {
                "SCHEDULER": scheduler, "DESTINATION": 1,
                "DESTINATION_HO": int(scheduler == 4), "DEFER_BLOCKS": 1,
                "STABLE_TAIL": 2, "CHANNEL_HEADS": 0,
                "DELAY_FUSION": dense, "TAIL_REPLACEMENT": dense,
            }.items():
                assert macros["RZ_HEAP_" + key] == str(value)
            for name, size in manifest["sizes"][f"{mode}/{target}"].items():
                if name != "size_output":
                    assert len(artifact(f"{mode}/{target}/{name}")) == size
        for scheduler in ("scan", "ready"):
            for name in ("production.js", "production.wasm"):
                assert artifact(f"{scheduler}-base/wasm/{name}") == artifact(f"{scheduler}-dense/wasm/{name}")
    sections = dict((name, digest) for digest, name in
                    (line.split() for line in read("native-sections.txt").decode().splitlines()
                     if line and not line.startswith("#") and len(line.split()) == 2))
    for scheduler in ("scan", "ready"):
        assert sections[f"{scheduler}-base.text"] == sections[f"{scheduler}-dense.text"]

    rows = verification["rows"]
    assert set(rows) == {f"{t}/{m}/{k}" for t, m, k in itertools.product(TARGETS, MODES, KINDS)}
    case_names = [case_name(c) for c in CASES]
    memory = {}
    for target, mode, kind in itertools.product(TARGETS, MODES, KINDS):
        records = rows[f"{target}/{mode}/{kind}"]
        assert set(records) == set(case_names)
        for case in CASES:
            name = case_name(case)
            row = records[name]
            assert row["iterations"] == 16384 // case[2]
            assert row["digest"] == oracle(case)
            assert row["transform_ns"] == row["heap_epoch"] == row["heap_signals"] == 0
            if target == "native":
                assert row["wasm_capacity_initial"] == row["wasm_capacity_final"] == 0
            elif kind != "sanitized":
                assert row["wasm_capacity_initial"] == row["wasm_capacity_final"] == 17891328
            if kind == "counted":
                assert row["scheduler_stats_zero"] is True
                assert row["requests"] == row["releases"]
                assert row["requested_final"] == 0
                assert 0 <= row["transform_live"] <= row["transform_peak"]
                assert 0 <= row["setup_live"] <= row["setup_peak"]
                assert row["setup_live"] <= row["transform_peak"]
                assert 0 <= row["transform_requests"] <= row["requests"]
                assert 0 <= row["transform_frees"] <= row["releases"]
                assert 0 <= row["transform_bytes"] <= row["requested_total"]
                key = f"{target}/{name}"
                if key in memory:
                    assert row == memory[key], (mode, key)
                else:
                    memory[key] = row

    canonical = list(itertools.product(TARGETS, CASES))
    prepared = Path(read("scratch-path.txt").decode().strip()) / "prepared"
    reports = {}
    for order in ORDERS:
        data = gzip.decompress((HERE / f"lists-{order}.json.gz").read_bytes())
        report = json.loads(data)
        assert report["manifest_sha256"] == manifest_sha
        assert report["verification_sha256"] == verification_sha
        assert report["timing_script_sha256"] == sha(read("run.py"))
        assert report["order"] == order
        assert report["pairing"] == "ordinal samples, not adjacent measurements"
        assert (report["cpu"], report["warmup"], report["samples"], report["sample_nodes"]) == (4, 3, 21, 262144)
        ordered = canonical if order == "forward" else canonical[::-1]
        assert list(report["cases"]) == [f"{t}/{case_name(c)}" for t, c in ordered]
        cases = {}
        sample_count = 0
        for target, case in ordered:
            name = f"{target}/{case_name(case)}"
            record = report["cases"][name]
            index = canonical.index((target, case))
            modes = list(MODES)
            if (index // 2) % 2:
                modes = modes[2:] + modes[:2]
            if index % 2:
                modes.reverse()
            if order == "reverse":
                modes.reverse()
            assert modes == record["order"]
            assert list(record["commands"]) == list(record["samples"]) == list(record["summaries"]) == modes
            distributions = {}
            for mode in modes:
                iterations, batch = 262144 // case[2], 16384 // case[2]
                assert iterations // batch == 16 and iterations % batch == 0
                executable = prepared / mode / target / ("production.js" if target == "wasm" else "production")
                command = ["taskset", "-c", "4"] + (["node"] if target == "wasm" else [])
                command += [str(executable), *map(str, (*case, iterations, batch))]
                assert record["commands"][mode] == command
                samples = record["samples"][mode]
                assert len(samples) == 21
                sample_count += len(samples)
                for row in samples:
                    assert row["digest"] == oracle(case), (order, name, mode)
                    assert row["iterations"] == iterations
                    assert row["heap_epoch"] == row["heap_signals"] == 0
                    assert isinstance(row["transform_ns"], int) and row["transform_ns"] > 0
                    expected_capacity = 17891328 if target == "wasm" else 0
                    assert row["wasm_capacity_initial"] == row["wasm_capacity_final"] == expected_capacity
                ns = sorted(r["transform_ns"] for r in samples)
                dist = {"median_ns": statistics.median(ns),
                        "p95_ns": ns[math.ceil(.95 * len(ns)) - 1]}
                assert record["summaries"][mode] == dist
                distributions[mode] = {"min_ns": ns[0], **dist, "max_ns": ns[-1]}
            comparisons = {}
            keys = [f"{b}_over_{a}" for a, b in PAIRS]
            assert list(record["ordinal_ratios"]) == list(record["median_ordinal_ratios"]) == keys
            for a, b in PAIRS:
                key = f"{b}_over_{a}"
                ratios = [y["transform_ns"] / x["transform_ns"]
                          for x, y in zip(record["samples"][a], record["samples"][b])]
                assert ratios == record["ordinal_ratios"][key]
                median = statistics.median(ratios)
                assert median == record["median_ordinal_ratios"][key]
                comparisons[key] = {
                    "median_ratio": distributions[b]["median_ns"] / distributions[a]["median_ns"],
                    "p95_ratio": distributions[b]["p95_ns"] / distributions[a]["p95_ns"],
                    "median_ordinal_ratio": median,
                }
            cases[name] = {"distributions": distributions, "comparisons": comparisons}
        assert sample_count == 2016
        reports[order] = {"raw_sha256": sha(data), "raw_bytes": len(data),
                          "sample_count": sample_count, "cases": cases}
    print(json.dumps({
        "manifest_sha256": manifest_sha, "verification_sha256": verification_sha,
        "prep_script_sha256": manifest["hashes"]["run.py"],
        "timing_script_sha256": sha(read("run.py")),
        "artifact_hashes_checked": len(manifest["hashes"]),
        "untimed_records_checked": sum(len(records) for records in rows.values()),
        "counted_records_checked": len(memory) * len(MODES),
        "reports": reports
    }, indent=2))


if __name__ == "__main__":
    main()

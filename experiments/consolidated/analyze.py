#!/usr/bin/env python3
"""Validate reproducible profiles and compute native/Wasm per-workload Pareto fronts."""
import argparse
import csv
import gzip
import hashlib
import json
import math
from pathlib import Path
import statistics as st
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
REFERENCE = ROOT / "experiments/combined-frame/results/native-counts.json.gz"
CROSS_TARGET = ("malloc_calls", "free_calls", "realloc_calls", "pointer_inc", "pointer_dec",
                "parent_zero_writes", "box_inc_calls", "box_dec_calls", "advances",
                "stage_results", "transfer_drop_hits", "transfer_reset_hits",
                "ordinary_payload_stores", "omitted_payload_stores")


def read(path):
    path = Path(path)
    with (gzip.open(path, "rt") if path.suffix == ".gz" else path.open()) as f:
        return json.load(f)


def load(path):
    j = read(path)
    assert not j["status"], (path, j["status"])
    hashes = {**j["inputs"], **j["support_sha256"], **j["compiler_sources"],
              "experiments/combined-frame/app-driver.c": j["driver_sha256"],
              "experiments/consolidated/bench.py": j["profiler_sha256"]}
    hashes.update({f"src/runtime/{n}": h for n, h in j["runtime_sha256"].items()})
    for name, h in hashes.items():
        blob = subprocess.check_output(["git", "show", j["revision"] + ":" + name], cwd=ROOT)
        assert hashlib.sha256(blob).hexdigest() == h, (path, name)
    for case, variants in j["cases"].items():
        reference = next(iter(variants.values()))["profile"]
        for v, record in variants.items():
            a, b = record["profile"], record["plain"]
            assert a["digest"] == b["digest"] == reference["digest"], (case, v)
            assert a["configuration"] == b["configuration"] == j["variants"][v]["configuration"]
            assert a["event_delta"]["advances"] == reference["event_delta"]["advances"]
            assert a["teardown"]["profile"]["counts"]["live_requested_bytes"] == 0
            for phase in ("setup", "events", "teardown"):
                assert a[phase]["signals"] == b[phase]["signals"] == reference[phase]["signals"]
                p = a[phase]["profile"]["counts"]
                assert p["live_requested_bytes"] == p["malloc_requested_bytes"] + p["realloc_new_bytes"] - p["free_requested_bytes"] - p["realloc_old_bytes"]
                assert p["peak_requested_bytes"] >= p["live_requested_bytes"]
    return j


def compare(native, other, kind):
    assert native["combined_source_sha256"] == other["combined_source_sha256"]
    for policy, generated in other["generated"].items():
        assert generated == native["generated"][policy], (kind, policy)
    n = 0
    for case, variants in other["cases"].items():
        for v, rec in variants.items():
            a = native["cases"][case][v]["profile"]
            b = rec["profile"]
            assert a["configuration"] == b["configuration"] and a["digest"] == b["digest"], (case, v)
            if kind == "Wasm":
                for k in CROSS_TARGET:
                    assert a["event_delta"][k] == b["event_delta"][k], (case, v, k)
                assert a["scheduler_delta"]["block_moves"] == b["scheduler_delta"]["block_moves"]
            else:
                assert a["event_delta"] == b["event_delta"], (case, v, kind)
                assert a["scheduler_delta"] == b["scheduler_delta"]
                for phase in ("setup", "events", "teardown"):
                    assert a[phase] == b[phase]
            n += 1
    print(f"{n} comparable {native['target']}/{other['target']} {kind} profile pairs matched", file=sys.stderr)


def compare_prior(native):
    ref = read(REFERENCE)
    n = 0
    diffs = []
    keys = ("malloc_calls","free_calls","pointer_inc","pointer_dec","advances","stage_results",
            "compiler_object_reset_unique","compiler_object_reset_shared",
            "compiler_signal_reset_unique","compiler_signal_reset_shared","compiler_object_reused","compiler_signal_reused")
    for c, variants in native["cases"].items():
        if c not in ref["cases"]:
            continue
        for name, rec in variants.items():
            reuse, perceus, mode = name.split("/")
            old = ref["cases"][c].get(f"{reuse}/{mode}") if perceus == "off" else None
            if old is None:
                continue
            a,b = rec["profile"], old["profile"]
            assert a["digest"] == b["digest"] and a["configuration"] == b["configuration"], (c,name)
            assert a["event_delta"]["advances"] == b["event_delta"]["advances"]
            for k in keys:
                if a["event_delta"][k] != b["event_delta"][k]:
                    diffs.append((c,name,k,a["event_delta"][k],b["event_delta"][k]))
            n += 1
    print(f"{n} prior combined count profiles matched digest/configuration/advances; {len(diffs)} selected counter differences", file=sys.stderr)
    for item in diffs:
        print("count difference:", *item, file=sys.stderr)
    assert not diffs, "historical off-control counter mismatch"



def store_pairs(j):
    total = 0
    for case, variants in j["cases"].items():
        for name, r in variants.items():
            reuse, perceus, runtime = name.split("/")
            if not perceus.endswith("-stores"):
                continue
            base = "/".join((reuse, perceus.removesuffix("-stores"), runtime))
            if base not in variants:
                continue
            a = variants[base]["profile"]["event_delta"]
            b = r["profile"]["event_delta"]
            for k in CROSS_TARGET:
                if k not in ("ordinary_payload_stores", "omitted_payload_stores"):
                    assert a[k] == b[k], (case, name, k)
            assert a["ordinary_payload_stores"] - b["ordinary_payload_stores"] == b["omitted_payload_stores"]
            pa,pb = variants[base]["profile"],r["profile"]
            assert pa["events"]["profile"]["counts"]["peak_requested_bytes"] == pb["events"]["profile"]["counts"]["peak_requested_bytes"]
            total += 1
    print(f"{total} store-only pairs preserve allocation, RC and peak requested bytes; the payload-store difference equals the omission count", file=sys.stderr)

def metrics(p, runs):
    e = p["event_delta"]
    raw = sorted(x for run in runs for x in run)
    n = len(raw)
    mean_ns = st.median(st.mean(r) for r in runs)
    p95 = raw[math.ceil(n * .95)-1]
    suffix = [run[len(run)//4:] for run in runs]
    suffix_raw = sorted(v for run in suffix for v in run)
    tail_by_run = [sum(v >= p95 for v in run) for run in runs]
    return {
        "mean_us": mean_ns/1000, "p95_us": p95/1000,
        "suffix_mean_us": st.median(st.mean(run) for run in suffix)/1000,
        "suffix_p95_us": suffix_raw[math.ceil(len(suffix_raw)*.95)-1]/1000,
        "pooled_tail_count": sum(tail_by_run),
        "first_quarter_tail_count": sum(v >= p95 for run in runs for v in run[:len(run)//4]),
        "largest_run_tail_count": max(tail_by_run),
        "max_event_us": raw[-1]/1000,
        "malloc_requests": e["malloc_calls"],
        "rc_mutations": e["pointer_inc"] + e["pointer_dec"] + e["parent_zero_writes"],
        "peak_bytes": p["events"]["profile"]["counts"]["peak_requested_bytes"],
        "box_rc_calls": e["box_inc_calls"] + e["box_dec_calls"],
        "ordinary_payload_stores": e["ordinary_payload_stores"],
        "omitted_payload_stores": e["omitted_payload_stores"],
        "realloc_calls": e["realloc_calls"],
        "requested_alloc_bytes": e["malloc_requested_bytes"] + e["realloc_new_bytes"],
        "index_bytes": p["setup"]["scheduler"]["index_bytes"],
        "pointer_rc_operations": e["pointer_inc"]+e["pointer_dec"],
        "parent_zero_writes": e["parent_zero_writes"],
        "median_per_run_p95_us": st.median(sorted(r)[math.ceil(len(r)*.95)-1] for r in runs)/1000,
    }


OBJECTIVES = ("mean_us", "p95_us", "malloc_requests", "rc_mutations", "peak_bytes")


def dominates(a, b, tol):
    """The tolerance is applied to timing, not exact counts: 3% is descriptive."""
    eq = ("malloc_requests", "rc_mutations", "peak_bytes")
    ts = ("mean_us", "p95_us")
    return (all(a[k] <= b[k] for k in eq) and
            all(a[k] <= b[k]*(1+tol) for k in ts) and
            (any(a[k] < b[k] for k in eq) or any(a[k] < b[k]*(1-tol) for k in ts)))


def summarize(j):
    rows = []
    base = "eager/off/0"
    for case, data in j["timing"].items():
        samples = data["event_ns"]
        results = {v: metrics(j["cases"][case][v]["profile"], r) for v,r in samples.items()}
        for v, m in results.items():
            runs = samples[v]
            assert len(runs) == j["timing_repetitions"]
            assert all(len(r) == j["cases"][case][v]["profile"]["event_count"] and all(x >= 0 for x in r) for r in runs)
            paired = st.median(st.mean(r)/st.mean(b) for r,b in zip(runs,samples[base], strict=True)) if base in samples else None
            strict = not any(dominates(other,m,0) for name,other in results.items() if name!=v)
            robust = not any(dominates(other,m,.03) for name,other in results.items() if name!=v)
            rows.append({"target":j["target"],"case":case,"variant":v,**m,"paired_ratio_vs_default":paired,
                         "strict_front":int(strict),"tolerance_3pct_front":int(robust)})
    return rows


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("native")
    p.add_argument("--wasm")
    p.add_argument("--sanitized")
    p.add_argument("--native-timing")
    p.add_argument("--wasm-timing")
    args = p.parse_args()
    j = load(args.native)
    compare_prior(j)
    store_pairs(j)
    w = load(args.wasm) if args.wasm else None
    if w: compare(j,w,"Wasm")
    if args.sanitized: compare(j,load(args.sanitized),"sanitized")
    rows = []
    for kind,path,ref in (("timing",args.native_timing,j),("Wasm timing",args.wasm_timing,w)):
        if path:
            measured=load(path)
            compare(ref,measured,"timing" if ref else kind)
            rows.extend(summarize(measured))
    if rows:
        writer=csv.DictWriter(sys.stdout,fieldnames=list(rows[0]),lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Verify archived provenance/counts and report paired event-class timing."""
import argparse
import gzip
import hashlib
import json
import math
import re
from pathlib import Path
import statistics as st
import subprocess

ROOT = Path(__file__).resolve().parents[2]


def load(path):
    path = Path(path)
    with (gzip.open(path, "rt") if path.suffix == ".gz" else path.open()) as f:
        j = json.load(f)
    assert not j["status"], (path, j["status"])
    sources = {**j["inputs"], **j["support_sha256"],
               "experiments/combined-frame/app-driver.c": j["driver_sha256"],
               "experiments/combined-frame/bench.py": j["profiler_sha256"]}
    sources.update({f"src/runtime/{name}": h for name, h in j["runtime_sha256"].items()})
    for name, h in sources.items():
        blob = subprocess.check_output(["git", "show", j["revision"] + ":" + name], cwd=ROOT)
        assert hashlib.sha256(blob).hexdigest() == h, (path, name)
    for case, variants in j["cases"].items():
        reference = variants["eager/0"]["profile"]
        for mode, rec in variants.items():
            a, b = rec["profile"], rec["plain"]
            assert a["digest"] == b["digest"] == reference["digest"], (case, mode)
            flags = j["variants"][mode]
            assert a["scan_budget"] == b["scan_budget"] == flags["scan_budget"]
            assert a["configuration"] == b["configuration"] == flags["configuration"]
            assert [e["advances"] for e in a["event_counts"]] == [e["advances"] for e in reference["event_counts"]]
            assert sum(e["advances"] for e in a["event_counts"]) == a["event_delta"]["advances"]
            for e in a["event_counts"]:
                if mode.startswith("eager/4"):
                    assert e["fallbacks"] == e["budget_seed_scans"] + e["budget_notify_scans"]
                    assert e["fallbacks"] <= 1
                    assert e["budget_forced_scans"] == int(flags["scan_budget"] == -1)
            base_mode = re.sub(r"-budget(?:scan|\d+)", "", mode)
            if base_mode in variants and base_mode != mode:
                base = variants[base_mode]["profile"]
                for key in ("malloc_calls", "pointer_inc", "pointer_dec", "stage_results"):
                    assert a["event_delta"][key] == base["event_delta"][key]
    return j


def compare(native, other, kind):
    assert native["combined_source_sha256"] == other["combined_source_sha256"]
    for reuse, generated in other["generated"].items():
        assert generated["sha256"] == native["generated"][reuse]["sha256"]
    n = 0
    for case, modes in other["cases"].items():
        for mode, rec in modes.items():
            a = native["cases"][case][mode]["profile"]
            b = rec["profile"]
            assert a["digest"] == b["digest"] and a["configuration"] == b["configuration"] and a["scan_budget"] == b["scan_budget"]
            assert a["event_counts"] == b["event_counts"], (case, mode, "event_counts")
            if kind != "Wasm":
                assert a["event_delta"] == b["event_delta"] and a["scheduler_delta"] == b["scheduler_delta"], (case, mode)
            else:
                for key in ("malloc_calls", "pointer_inc", "pointer_dec", "stage_results", "advances"):
                    assert a["event_delta"][key] == b["event_delta"][key], (case, mode, key)
                assert a["scheduler_delta"]["block_moves"] == b["scheduler_delta"]["block_moves"]
            n += 1
    print(f"{n} native/{kind} case/variant pairs matched actual configuration, digest, per-event scheduler counts and comparable allocation/RC counts")


def median_mean(runs, indices):
    return st.median(st.mean(run[i] for i in indices) for run in runs)


def paired_ratio(runs, reference, indices):
    return st.median(st.mean(run[i] for i in indices) / st.mean(ref[i] for i in indices)
                     for run, ref in zip(runs, reference, strict=True))


def timing(j):
    for case, data in j["timing"].items():
        counts = j["cases"][case]["eager/4"]["profile"]["event_counts"]
        indices = list(range(len(counts)))
        samples = data["event_ns"]
        if case.startswith("dashboard"):
            classes = {"all": indices, "global": [i for i in indices if i % 8 == 4],
                       "miss": [i for i in indices if i % 8 == 7],
                       "selector": [i for i in indices if i % 8 in (2, 6)],
                       "local": [i for i in indices if i % 8 in (0, 1, 3, 5)]}
        else:
            classes = {"all": indices}
        print("\n" + case)
        print("mode,class,median_run_mean_us,paired_ratio_vs_4,pooled_event_p95_us,mean_advances,mean_wait_visits,mean_dependent_visits,mean_scan_visits,seed_scans,notify_scans,discarded")
        for name, runs in samples.items():
            events = j["cases"][case][name]["profile"]["event_counts"]
            for cls, ix in classes.items():
                raw = sorted(r[i] for r in runs for i in ix)
                print(",".join([name, cls, f"{median_mean(runs, ix)/1000:.5f}",
                                f"{paired_ratio(runs, samples['eager/4'], ix):.6f}", f"{raw[math.ceil(len(raw)*.95)-1]/1000:.5f}",
                                *(f"{st.mean(events[i][k] for i in ix):.3f}" for k in
                                  ("advances", "wait_edge_visits", "dependent_edge_visits", "scan_visits")),
                                *(str(sum(events[i][k] for i in ix)) for k in
                                  ("budget_seed_scans", "budget_notify_scans", "discarded_candidates"))]))




def switch_cost(j):
    """Compare the same event positions against both static paths."""
    print("\nSwitch cost: paired mean net delta vs indexed scan and static queue")
    print("case,mode,phase,events,delta_vs_indexed_scan_us,delta_vs_queue_us,mean_discarded,mean_scan_visits")
    for case, data in j["timing"].items():
        samples = data["event_ns"]
        for name, runs in samples.items():
            if not re.search(r"-budget\d+", name):
                continue
            queue = re.sub(r"-budget\d+", "", name)
            scan = re.sub(r"-budget\d+", "-budgetscan", name)
            if queue not in samples or scan not in samples:
                continue
            counts = j["cases"][case][name]["profile"]["event_counts"]
            for phase in ("seed", "notify", "none"):
                ix = [i for i, e in enumerate(counts)
                      if (phase == "seed" and e["budget_seed_scans"])
                      or (phase == "notify" and e["budget_notify_scans"])
                      or (phase == "none" and not (e["budget_seed_scans"] or e["budget_notify_scans"]))]
                if not ix:
                    continue
                def delta(ref):
                    return st.median(st.mean(run[i] - base[i] for i in ix)
                                     for run, base in zip(runs, samples[ref], strict=True)) / 1000
                print(",".join([case, name, phase, str(len(ix)), f"{delta(scan):.5f}", f"{delta(queue):.5f}",
                                f"{st.mean(counts[i]['discarded_candidates'] for i in ix):.2f}",
                                f"{st.mean(counts[i]['scan_visits'] for i in ix):.2f}"]))

def predictor(j):
    """Offline hypothetical choices: no overhead, frozen traces, no tuning claim."""
    print("\nOffline predictor: median event-position times; indexed scan vs indexed queue")
    print("case,features,pure_scan_us,queue_us,scan_us,oracle_us,last_channel_5pct_us,last_channel_10pct_us,last_channel_20pct_us,last_channel_40pct_us,last_channel_80pct_us")
    for case, data in j["timing"].items():
        if not case.startswith("dashboard"):
            continue
        for suffix in ("", "-defer-single-dest"):
            queue = f"eager/4{suffix}"
            scan = f"eager/4-budgetscan{suffix}"
            samples = data["event_ns"]
            if scan not in samples:
                continue
            profile = j["cases"][case][queue]["profile"]
            groups = profile["idle"]
            n = profile["setup"]["signals"]
            counts = profile["event_counts"]
            pure_scan = "eager/0-dest" if suffix else "eager/0"
            med = {m: [st.median(r[i] for r in samples[m]) for i in range(len(counts))]
                   for m in (pure_scan, queue, scan)}
            def channel(i):
                g = (i * 13 + i // 8) % groups
                kind = i % 8
                if kind == 4:
                    return "global"
                if kind == 7:
                    return "miss"
                return g, 0 if kind in (0, 3) else 1 if kind in (1, 5) else 2
            def predict(pct):
                last = {}
                cost = 0
                for i, e in enumerate(counts):
                    key = channel(i)
                    # Cold keys choose the queue. An actual implementation
                    # needs storage, lookup, and a count of completed advances.
                    use_scan = last.get(key, 0) * 100 >= n * pct
                    cost += med[scan if use_scan else queue][i]
                    last[key] = e["advances"]
                return cost / len(counts) / 1000
            mean = lambda xs: st.mean(xs) / 1000
            print(",".join([case, suffix or "plain", *(f"{v:.5f}" for v in
                (mean(med[pure_scan]), mean(med[queue]), mean(med[scan]), mean(map(min, zip(med[queue], med[scan], strict=True))),
                 *(predict(p) for p in (5, 10, 20, 40, 80))))]))


def compare_workbook(count_path, timing_path):
    def workbook(path):
        path = Path(path)
        with (gzip.open(path, "rt") if path.suffix == ".gz" else path.open()) as f:
            return json.load(f)
    a, b = workbook(count_path), workbook(timing_path)
    assert a["metadata"]["eventTraceSha256"] == b["metadata"]["eventTraceSha256"]
    for key in ("experimentFlags", "schedulerModes"):
        assert all(a["metadata"][key][k] == v for k, v in b["metadata"][key].items())
    n = 0
    for x, y in zip(a["cases"], b["cases"], strict=True):
        assert (x["rows"], x["scenario"]) == (y["rows"], y["scenario"])
        for mode, v in y["engines"].items():
            assert x["engines"][mode]["counters"] == v["counters"]
            n += 1
    mismatches = [k for k, v in b["metadata"]["artifactSha256"].items()
                  if a["metadata"]["artifactSha256"][k] != v]
    print(f"{n} workbook timing/count case/variant counter snapshots, digests and flags match; "
          f"{len(mismatches)} separately built artifact hashes differ")

def main():
    p = argparse.ArgumentParser()
    p.add_argument("native")
    p.add_argument("--wasm")
    p.add_argument("--sanitized")
    p.add_argument("--timing")
    p.add_argument("--workbook", nargs=2, metavar=("COUNTS", "TIMING"))
    args = p.parse_args()
    if args.workbook:
        compare_workbook(*args.workbook)
    native = load(args.native)
    for kind, path in (("Wasm", args.wasm), ("sanitized", args.sanitized), ("timing", args.timing)):
        if path:
            other = load(path)
            compare(native, other, kind)
            if kind == "timing":
                timing(other)
                predictor(other)
                switch_cost(other)


if __name__ == "__main__":
    main()

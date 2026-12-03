#!/usr/bin/env python3
"""Summarize sparse hit tails from bench.py --raw-samples JSON (plain or gzip)."""
import gzip
import json
import math
import statistics
import sys
from pathlib import Path


def p95(values):
    return sorted(values)[math.ceil(0.95 * len(values)) - 1]


for filename in sys.argv[1:]:
    path = Path(filename)
    with (gzip.open(path, "rt") if path.suffix == ".gz" else path.open()) as stream:
        result = json.load(stream)
    print(path.name, result["cpu_affinity"], result["clock"])
    for case, data in result["cases"].items():
        print(case)
        for mode, measurements in data["modes"].items():
            timing = measurements["timing"]
            runs = timing["raw_samples"]
            hits = [
                [ns for ns, kind in zip(run["event_ns"], run["event_kinds"], strict=True) if kind == "hit"]
                for run in runs
            ]
            tail = p95([ns for run in hits for ns in run])
            per_run_p95 = [p95(run) for run in hits]
            counts = [sum(ns >= tail for ns in run) for run in hits]
            position_counts = [
                sum(ns >= tail and kind == "hit"
                    for run in runs
                    for index, (ns, kind) in enumerate(zip(run["event_ns"], run["event_kinds"], strict=True))
                    if index % 8 == position)
                for position in range(7)
            ]
            kinds = timing["individual_event_ns_by_kind"]
            print(f"  {mode}: hit median/p95 {kinds['hit']['median']/1000:.3f}/{tail/1000:.3f} us,"
                  f" miss p95 {kinds['miss']['p95']} ns,"
                  f" per-run hit p95 median {statistics.median(per_run_p95)/1000:.3f} us"
                  f" [{min(per_run_p95)/1000:.3f}, {max(per_run_p95)/1000:.3f}],"
                  f" top 3 runs' share {sum(sorted(counts, reverse=True)[:3])/sum(counts):.1%},"
                  f" tail counts by hit position {position_counts}")

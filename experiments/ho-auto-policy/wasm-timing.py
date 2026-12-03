#!/usr/bin/env python3
"""Time prepared, uncounted Wasm pairs in an agreed quiet window."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess

HERE = Path(__file__).resolve().parent
p = argparse.ArgumentParser(description=__doc__)
p.add_argument("--cpu", type=int, required=True)
p.add_argument("--pairs", type=int, default=12)
p.add_argument("--events", type=int, default=64)
p.add_argument("--case", action="append", choices=("list-sparse", "list-dense", "map-scan-sparse", "map-scan-dense", "adjust-dense"))
p.add_argument("--output", type=Path, required=True)
a = p.parse_args()
assert a.cpu in os.sched_getaffinity(0) and a.pairs >= 2 and a.pairs % 2 == 0
assert not a.output.exists() and a.events >= 64
directory = Path((HERE / "wasm-timing-directory.txt").read_text().strip())
manifest = HERE / "wasm-timing-prepared.sha256"
sha = lambda path: hashlib.sha256(path.read_bytes()).hexdigest()
for line in manifest.read_text().splitlines():
    digest, path = line.split(None, 1)
    assert sha(Path(path.strip())) == digest
reference = json.loads(gzip.decompress((HERE / "wasm-node-results.json.gz").read_bytes()))
result = {"manifest_sha256": sha(manifest), "cpu": a.cpu, "pairs": a.pairs, "events": a.events, "cases": a.case,
          "node": subprocess.check_output(["node", "--version"], text=True).strip(), "rows": {}}
for config in ("default", "combined"):
    cases = reference["groups"]["higher-order/" + config]["variants"]
    for case in (a.case or ("list-sparse", "list-dense", "map-scan-sparse", "map-scan-dense", "adjust-dense")):
        samples = {"0": [], "auto": []}
        orders = []
        witness = None
        for i in range(a.pairs):
            order = ("0", "auto") if i % 2 == 0 else ("auto", "0")
            orders.append(order)
            for mode in order:
                ref = cases["s4-d1-" + mode]["cases"][case]
                argv = [ref["kind"], str(ref["active"]), str(ref["idle"]), str(a.events)]
                row = json.loads(subprocess.check_output(["taskset", "-c", str(a.cpu), "node",
                    str(directory / config / (mode + ".js")), *argv], text=True))
                assert row["event_digests"][:ref["event_count"]] == ref["event_digests"]
                if a.events == ref["event_count"]:
                    assert row["digest"] == ref["digest"]
                current = (row["digest"], row["event_digests"])
                if witness is None:
                    witness = current
                assert witness == current
                assert row["teardown"]["heap_signals"] == 0 and row["step_ns"] > 0
                samples[mode].append(row["step_ns"])
        ratios = [r/l for l, r in zip(samples["0"], samples["auto"])]
        result["rows"][config + "/" + case] = {"samples_ns": samples, "orders": orders,
                                                "ratios": ratios, "median_ratio": statistics.median(ratios)}
        print(config, case, statistics.median(ratios), flush=True)
a.output.write_text(json.dumps(result, indent=2) + "\n")

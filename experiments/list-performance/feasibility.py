#!/usr/bin/env python3
"""Serial manual fusion comparisons; generated C is archived, not product output."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CASES = [(case, share) for case in ("append", "reverse", "map-int", "map")
         for share in ("unique", "shared")]
MODES = ("off", "base", "fused", "shape")


def run(*cmd):
    return subprocess.check_output([str(x) for x in cmd], cwd=ROOT, text=True)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--cpu", type=int, required=True)
    p.add_argument("--pairs", type=int, default=12)
    p.add_argument("--iterations", type=int, default=2048)
    p.add_argument("--batch", type=int, default=256)
    a = p.parse_args()
    assert a.cpu in os.sched_getaffinity(0)
    assert a.pairs > 0 and a.pairs % 2 == 0 and a.iterations > 0
    archive = HERE / "baseline/fusion-feasibility.tar.gz"
    driver = ROOT / "experiments/perceus/timing_driver.c"
    result = {"archive_sha256": sha(archive), "driver_sha256": sha(driver),
              "cc": run("gcc", "--version").splitlines()[0], "cpu": a.cpu,
              "pairs": a.pairs, "iterations": a.iterations, "batch": a.batch,
              "source_hashes": {}, "cases": {}}
    with tempfile.TemporaryDirectory(prefix="rizzo-list-feasibility-") as td:
        d = Path(td)
        run("tar", "-xzf", archive, "-C", d)
        # The archived count driver has the same independent oracle helpers.
        (d / "pure_oracles.h").write_text((d / "driver.c").read_text().split("int main(", 1)[0])
        for policy in ("eager", "disabled"):
            bins = {}
            for mode in MODES:
                if mode == "off":
                    folder = d / (policy + "-off")
                    folder.mkdir()
                    (folder/"model.c").write_bytes((d/(policy+"-off.c")).read_bytes())
                else:
                    folder = d / (policy + "-both-stores-" + mode)
                result["source_hashes"][f"{policy}/{mode}"] = sha(folder/"model.c")
                exe = folder/"timing"
                run("gcc", "-O3", "-std=c11", "-DRZ_HEAP_SCHEDULER=4",
                    "-I"+str(folder), "-I"+str(d), "-I"+str(ROOT/"src/runtime"),
                    driver, "-o", exe, "-lm")
                bins[mode] = exe
            cases = {}
            for case, sharing in CASES:
                samples = {mode: [] for mode in MODES}
                orders = []
                oracle = None
                for rep in range(a.pairs):
                    offset = (rep//2) % len(MODES)
                    order = list(MODES[offset:] + MODES[:offset])
                    if rep % 2: order.reverse()
                    orders.append(order)
                    for mode in order:
                        row = json.loads(run("taskset", "-c", a.cpu, bins[mode],
                                             case, sharing, a.iterations, a.batch))
                        assert row["iterations"] == a.iterations
                        if oracle is None: oracle = row["digest"]
                        assert row["digest"] == oracle and row["transform_ns"] > 0
                        samples[mode].append(row["transform_ns"])
                ratios = {f"{mode}/{base}": [x/y for x,y in zip(samples[mode],samples[base])]
                          for mode in ("base","fused","shape") for base in ("off","base")
                          if mode != base}
                cases[f"{case}-{sharing}"] = {"digest": oracle, "orders": orders,
                    "samples_ns": samples, "ratios": ratios,
                    "median_ratios": {k: statistics.median(v) for k,v in ratios.items()}}
            result["cases"][policy] = cases
    a.output.write_text(json.dumps(result, indent=2)+"\n")


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Time the archived four-site retained-list traversal feasibility copy."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def run(*cmd):
    return subprocess.check_output([str(x) for x in cmd], cwd=ROOT, text=True)


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("--cpu", type=int, required=True)
    p.add_argument("--pairs", type=int, default=12)
    p.add_argument("--output", type=Path, required=True)
    a=p.parse_args()
    assert a.cpu in os.sched_getaffinity(0) and a.pairs>0 and a.pairs%2==0
    archive=HERE/"baseline/borrowed-feasibility.tar.gz"
    ref=json.load(gzip.open(HERE/"baseline/dashboard.json.gz"))
    results={"archive_sha256":hashlib.sha256(archive.read_bytes()).hexdigest(),
             "cpu":a.cpu,"pairs":a.pairs,"cc":run("cc","--version").splitlines()[0],
             "cases":{}}
    with tempfile.TemporaryDirectory(prefix="rizzo-list-borrowed-") as td:
        d=Path(td)
        run("tar","-xzf",archive,"-C",d)
        bins={}
        for mode,folder in (("base",d),("borrowed",d/"borrowed")):
            exe=folder/"app"
            run("cc","-O3","-std=c11","-DRZ_HEAP_SCHEDULER=4","-DRZ_HEAP_DESTINATION=0",
                "-DRZ_HEAP_DEFER_BLOCKS=0","-DRZ_HEAP_STABLE_TAIL=0","-DRZ_HEAP_CHANNEL_HEADS=0",
                "-DRZ_HEAP_DESTINATION_HO=0","-I"+str(folder),"-I"+str(ROOT/"src/runtime"),
                d/"archive/experiments/combined-frame/app-driver.c","-o",exe,"-lm")
            bins[mode]=exe
        for case,argv in ref["case_arguments"].items():
            samples={m:[] for m in bins}
            for rep in range(a.pairs):
                for mode in (("base","borrowed") if rep%2==0 else ("borrowed","base")):
                    row=json.loads(run("taskset","-c",a.cpu,bins[mode],*argv))
                    old=ref["cases"][case]["eager-both"]
                    for k in ("digest","kind","active","idle","event_count","configuration"):
                        assert row[k]==old[k],(case,mode,k)
                    assert row["teardown"]["signals"]==0 and row["step_ns"]>0
                    samples[mode].append(row["step_ns"])
            ratios=[b/o for b,o in zip(samples["borrowed"],samples["base"])]
            results["cases"][case]={"samples_ns":samples,"ratios":ratios,
                                     "median_ratio":statistics.median(ratios)}
    a.output.write_text(json.dumps(results,indent=2)+"\n")


if __name__ == "__main__":
    main()

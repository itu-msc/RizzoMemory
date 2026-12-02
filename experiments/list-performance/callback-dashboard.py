#!/usr/bin/env python3
"""Replay callback variants in the archived dashboard; timing explicitly opt-in."""
import argparse
import gzip
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import statistics
import subprocess
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
spec = importlib.util.spec_from_file_location("callback", HERE / "callback-feasibility.py")
callback = importlib.util.module_from_spec(spec)
spec.loader.exec_module(callback)
FLAGS = ("-O3", "-std=c11", "-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=0",
         "-DRZ_HEAP_DEFER_BLOCKS=0", "-DRZ_HEAP_STABLE_TAIL=0",
         "-DRZ_HEAP_CHANNEL_HEADS=0", "-DRZ_HEAP_DESTINATION_HO=0")
MODES = ("baseline", "retained")

def run(*args):
    return subprocess.check_output([str(x) for x in args], cwd=ROOT, text=True)

def count_host(host):
    # No clock reads on the count runs; snapshots report the runtime counters.
    s = host.read_text()
    s, n = re.subn(r"(?ms)^static uint64_t now_ns\(void\)\n\{.*?^\}",
                   "static uint64_t now_ns(void) { return 0; }", s)
    assert n == 1
    old = '    printf(",\\"%s\\":{\\"signals\\":%zu", name, rz_heap_size);'
    assert s.count(old) == 1
    new = old + '''
    printf(",\\"callback_counts\\":{\\"allocs\\":%" PRIu64 ",\\"bytes\\":%" PRIu64
           ",\\"frees\\":%" PRIu64 ",\\"paps\\":%" PRIu64 ",\\"pap_bytes\\":%" PRIu64
           ",\\"pap_inc\\":%" PRIu64 ",\\"pap_dec\\":%" PRIu64 "}",
           cb_allocs,cb_bytes,cb_frees,cb_paps,cb_pap_bytes,cb_pap_inc,cb_pap_dec);'''
    host.write_text(s.replace(old, new))

def check(row, ref):
    for key in ("digest", "kind", "active", "idle", "event_count"):
        assert row[key] == ref[key], (key, row[key], ref[key])
    assert row["teardown"]["signals"] == 0
    assert row["configuration"]["scheduler"] == 4 and row["configuration"]["destination"] == 0

def delta(row):
    a, b = (row[x]["callback_counts"] for x in ("setup","events"))
    return {k:b[k]-a[k] for k in a}

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archive", type=Path, default=HERE/"baseline/borrowed-feasibility.tar.gz")
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--cpu", type=int, help="Enable native paired timings; omit for count-only verification")
    p.add_argument("--pairs", type=int, default=12)
    a = p.parse_args()
    if a.cpu is not None:
        assert a.cpu in os.sched_getaffinity(0) and a.pairs > 0 and a.pairs % 2 == 0
    reference = json.load(gzip.open(HERE/"baseline/dashboard.json.gz"))
    result = {"archive_sha256":callback.sha(a.archive), "cc":run("gcc","--version").splitlines()[0],
              "flags":FLAGS,"cases":{},"timed":a.cpu is not None}
    with tempfile.TemporaryDirectory(prefix="rizzo-callback-dashboard-") as temp:
        d = Path(temp)
        with tarfile.open(a.archive) as f:
            f.extractall(d, filter="data")
        model, rc = d/"model.c", d/"rc.plain.txt"
        source = model.read_text()
        fast, evidence = callback.patch(source, rc.read_text())
        result["evidence"] = evidence
        result["baseline_source_sha256"] = callback.sha(model)
        result["rc_sha256"] = callback.sha(rc)
        result["patched_sha256"] = hashlib.sha256(fast.encode()).hexdigest()
        result["helper_sha256"] = callback.sha(callback.HELPER)
        result["runtime_hashes"] = {str(p.relative_to(ROOT)):callback.sha(p) for p in sorted((ROOT/"src/runtime").glob("*.h"))}
        runtime = ROOT/"src/runtime"
        driver = d/"archive/experiments/combined-frame/app-driver.c"
        result["driver_sha256"] = callback.sha(driver)
        if a.cpu is None:
            runtime = d/"count-runtime"
            callback.count_runtime(runtime)
            count_host(d/"archive/experiments/destination-passing/driver.c")
        bins = {}
        for mode, code in zip(MODES, (source,fast)):
            folder = d/mode
            folder.mkdir()
            (folder/"model.c").write_text(code)
            exe = folder/"app"
            run("gcc",*FLAGS,"-I"+str(folder),"-I"+str(HERE),"-I"+str(runtime),driver,"-o",exe,"-lm")
            bins[mode] = exe
        for case, argv in reference["case_arguments"].items():
            ref = reference["cases"][case]["eager-both"]
            if a.cpu is None:
                rows = {mode:json.loads(run(exe,*argv)) for mode,exe in bins.items()}
                for row in rows.values():
                    check(row,ref)
                    assert row["step_ns"] == 0
                b,f = map(delta,(rows["baseline"],rows["retained"]))
                removed = {k:b[k]-f[k] for k in b}
                assert removed["paps"] == removed["allocs"] == removed["frees"]
                assert removed["pap_bytes"] == removed["bytes"]
                assert removed["pap_dec"] == removed["pap_inc"] + removed["paps"]
                result["cases"][case] = {"digest":ref["digest"],"baseline":b,"retained":f,"removed":removed}
            else:
                samples = {mode:[] for mode in MODES}
                orders = []
                for i in range(a.pairs):
                    order = MODES if i%2==0 else MODES[::-1]
                    orders.append(order)
                    for mode in order:
                        row = json.loads(run("taskset","-c",a.cpu,bins[mode],*argv))
                        check(row,ref)
                        assert row["step_ns"] > 0
                        samples[mode].append(row["step_ns"])
                ratios = [f/b for b,f in zip(samples["baseline"],samples["retained"])]
                result["cases"][case] = {"digest":ref["digest"],"samples_ns":samples,
                                         "orders":orders,"ratios":ratios,"median_ratio":statistics.median(ratios)}
            print(case, "passed", flush=True)
    a.output.write_text(json.dumps(result,indent=2)+"\n")

if __name__ == "__main__":
    main()

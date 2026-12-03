#!/usr/bin/env python3
"""Prepare verified O3 baseline-only builds, then time serial AB/BA pairs explicitly."""
import argparse
import importlib.util
import json
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
spec = importlib.util.spec_from_file_location("probe", HERE/"non-perceus-probe.py")
probe = importlib.util.module_from_spec(spec)
spec.loader.exec_module(probe)
m = probe.m
REF = HERE/"non-perceus-counts.json.gz"
MODES = probe.MODES
FLAGS = ["-std=c11", "-O3", "-DRZ_HEAP_SCHEDULER=4",
         "-DRZ_HEAP_DESTINATION=0", "-DRZ_HEAP_DESTINATION_HO=0",
         "-DRZ_HEAP_DEFER_BLOCKS=0", "-DRZ_HEAP_STABLE_TAIL=0",
         "-DRZ_HEAP_CHANNEL_HEADS=0"]
# Only used to verify the uninstrumented native executable. The original
# drivers call clock_gettime for elapsed durations. Return a constant
# instead of reading the clock; the fixtures do not register timers.
# The timed invocation never loads this shim.
CLOCK = """#define _POSIX_C_SOURCE 200809L
#include <time.h>
#include <stdlib.h>
int clock_gettime(clockid_t id, struct timespec *ts) {
    if (id != CLOCK_MONOTONIC) abort();
    ts->tv_sec = 1;
    ts->tv_nsec = 0;
    return 0;
}
"""
ENV = {k:v for k,v in os.environ.items()
       if not k.startswith(("RIZZO_", "LD_"))}

def run(cmd, env=ENV):
    return subprocess.check_output([str(x) for x in cmd], cwd=ROOT,
                                   env=env, text=True)

def metadata():
    return {"revision":run(["git","rev-parse","HEAD"]).strip(),
            "compiler_sha256":m.sha(probe.COMPILER),
            "cc":run(["gcc","--version"]).splitlines()[0],
            "runtime_hashes":{p.name:m.sha(p) for p in sorted((ROOT/"src/runtime").glob("*.h"))}}

def save(path, obj):
    assert not path.exists(), path
    path.write_text(json.dumps(obj, indent=2)+"\n")

def file_hashes(paths):
    return {str(p.resolve()):m.sha(p) for p in sorted(set(paths))}

def prepare(a):
    d = a.directory.resolve()
    assert not d.exists() and not a.output.exists()
    ref = m.read_json(REF)
    meta = metadata()
    assert all(meta[k]==ref[k] for k in meta if k != "revision"), "Count reference provenance mismatch"
    d.mkdir(parents=True)
    result = {**meta, "phase":"prepared", "count_reference_revision":ref["revision"],
              "count_reference_sha256":m.sha(REF),
              "commands":[], "fixtures":{}}
    tracked = [REF,Path(__file__),HERE/"non-perceus-probe.py",
               m.HERE/"compiler-matrix.py",probe.COMPILER,
               *sorted((ROOT/"src/runtime").glob("*.h")),
               m.HERE/"baseline/linked-code.tar.gz",
               m.HERE/"baseline/borrowed-feasibility.tar.gz"]
    def recorded(*cmd, env=ENV):
        result["commands"].append(list(map(str,cmd)))
        return run(cmd,env)
    clock=d/"verify-clock.c"
    clock.write_text(CLOCK)
    shim=d/"verify-clock.so"
    recorded("gcc","-std=c11","-O2","-shared","-fPIC",clock,"-o",shim)
    tracked.extend((clock,shim))
    for mode in MODES:
        count=d/("count-"+mode)
        native=d/("native-"+mode)
        m.runtime(count)
        probe.patch(count,mode,True)
        shutil.copytree(ROOT/"src/runtime",native)
        probe.patch(native,mode,False)
        tracked.extend(p for p in count.rglob("*") if p.is_file())
        tracked.extend(p for p in native.rglob("*") if p.is_file())
    for group in ("pure","reactive"):
        g=d/group
        g.mkdir()
        for name,source,count_driver,time_driver,includes,_,cases in m.prepare(group,g):
            folder=g/(name+"-generated")
            folder.mkdir()
            model=folder/"model.c"
            recorded(probe.COMPILER,"--reuse-mode","eager","--perceus","off",
                     "--typed-backend","off","--list-performance","off",
                     "--overwrite-stdpath",ROOT/"src/stdlib",source,"-o",folder/"model")
            hashes={k:m.sha(p) for k,p in (
                ("source_sha256",source),("c_sha256",model),
                ("count_driver_sha256",count_driver),("native_driver_sha256",time_driver))}
            assert hashes==ref["generated"][name], (name,hashes)
            tracked.extend((source,model,count_driver,time_driver))
            counted=folder/"counted"
            counted.mkdir()
            m.instrument(model,counted/"model.c")
            tracked.append(counted/"model.c")
            tracked.extend(includes.glob("*oracles.h"))
            if group=="reactive":
                tracked.append(count_driver.parent.parent/"destination-passing/driver.c")
            entry={"group":group,"generated":hashes,"cases":cases,"modes":{}}
            result["fixtures"][name]=entry
            for mode in MODES:
                count_exe=folder/(mode+"-count")
                native_exe=folder/(mode+"-native")
                # Count with O3 instead of O2. Exact count and oracle output
                # must match the previous count run, including branch hits.
                recorded("gcc",*FLAGS,"-DDP_PROFILE","-DRZ_HEAP_STATS",
                         "-I"+str(counted),"-I"+str(d/("count-"+mode)),
                         "-I"+str(includes),count_driver,"-o",count_exe,"-lm")
                recorded("gcc",*FLAGS,"-I"+str(folder),
                         "-I"+str(d/("native-"+mode)),"-I"+str(includes),
                         time_driver,"-o",native_exe,"-lm")
                tracked.extend((count_exe,native_exe))
                check={}
                for case,argv in cases.items():
                    expected=ref["cases"][name]["s4-off/"+case][mode]
                    row=json.loads(recorded(count_exe,*argv))
                    m.validate(row,group,argv,"off")
                    assert row==expected, (name,case,mode,"O3 profile differs")
                    # Same native executable that will be timed, but with
                    # no clock readings. Both fixtures check full results
                    # and, where applicable, retained shared input.
                    args=[*argv,1,1] if group=="pure" else argv
                    native_row=json.loads(recorded(native_exe,*args,
                        env={**ENV,"LD_PRELOAD":str(shim)}))
                    m.compare(native_row,expected)
                    assert native_row["transform_ns" if group=="pure" else "step_ns"]==0
                    if group=="reactive":
                        assert all(t==0 for t in native_row["event_ns"])
                    check[case]={"count_matches":True,"native_oracle":native_row}
                entry["modes"][mode]={"binary":str(native_exe),
                    "binary_sha256":m.sha(native_exe),
                    "count_binary_sha256":m.sha(count_exe),
                    "runtime_h_sha256":m.sha(d/("native-"+mode)/"core.h"),
                    "verification":check}
                print(name,mode,len(check),"O3 counts and native zero-clock oracles passed",flush=True)
    assert metadata()==meta
    result["file_hashes"]=file_hashes(tracked)
    save(d/"manifest.json",result)
    save(a.output,result)

def verified_manifest(d):
    manifest=json.loads((d/"manifest.json").read_text())
    assert manifest["phase"]=="prepared"
    meta=metadata()
    assert all(meta[k]==manifest[k] for k in meta if k != "revision"), "Prepared provenance mismatch"
    assert m.sha(REF)==manifest["count_reference_sha256"], "Count reference changed"
    assert all(m.sha(Path(p))==h for p,h in manifest["file_hashes"].items()), "Prepared files changed"
    return manifest

def measure(a):
    d=a.directory.resolve()
    assert not a.output.exists()
    manifest=verified_manifest(d)
    assert a.cpu in os.sched_getaffinity(0)
    assert a.pairs>=2 and a.pairs%2==0 and a.iterations>0 and a.batch>0
    ref=m.read_json(REF)
    cases=[]
    for name,fixture in manifest["fixtures"].items():
        if name not in a.fixture: continue
        for case,argv in fixture["cases"].items():
            if a.case and case not in a.case: continue
            cases.append((name,fixture,case,argv))
    assert cases, "No cases selected"
    if a.case: assert set(a.case)=={case for _,_,case,_ in cases}, "Unknown case"
    result={"phase":"timing","prepared_manifest_sha256":m.sha(d/"manifest.json"),
            "count_reference_sha256":m.sha(REF),"metadata":metadata(),
            "prepared_revision":manifest["revision"],
            "options":{"cpu":a.cpu,"pairs":a.pairs,"fixtures":a.fixture,
                       "cases":a.case,"variants":a.variant,
                       "iterations":a.iterations,"batch":a.batch},
            "rows":{}}
    for name,fixture,case,argv in cases:
        for variant in a.variant:
            key=f"{name}/{case}/base={variant}"
            samples={"base":[],variant:[]}
            rows={"base":[],variant:[]}
            orders=[]
            for pair in range(a.pairs):
                order=("base",variant) if pair%2==0 else (variant,"base")
                orders.append(order)
                for mode in order:
                    built=fixture["modes"][mode]
                    args=[*argv,a.iterations,a.batch] if fixture["group"]=="pure" else argv
                    cmd=["taskset","-c",a.cpu,built["binary"],*args]
                    row=json.loads(run(cmd))
                    m.compare(row,ref["cases"][name]["s4-off/"+case][mode])
                    ns=row["transform_ns" if fixture["group"]=="pure" else "step_ns"]
                    assert ns>0
                    if fixture["group"]=="pure":
                        assert row["iterations"]==a.iterations
                    else:
                        assert len(row["event_ns"])==row["event_count"]
                        assert sum(row["event_ns"])==ns
                    samples[mode].append(ns)
                    rows[mode].append(row)
            ratios=[r/l for l,r in zip(samples["base"],samples[variant])]
            result["rows"][key]={"samples_ns":samples,"raw_rows":rows,"orders":orders,
                "ratios":ratios,"median_ratio":statistics.median(ratios),
                "min_ratio":min(ratios),"max_ratio":max(ratios),
                "median_ns":{k:statistics.median(v) for k,v in samples.items()}}
            print(key,f"median ratio {statistics.median(ratios):.3f}",flush=True)
    assert all(m.sha(Path(p))==h for p,h in manifest["file_hashes"].items())
    save(a.output,result)

def main():
    p=argparse.ArgumentParser(description=__doc__)
    sub=p.add_subparsers(dest="action",required=True)
    prep=sub.add_parser("prepare",help="Compile and verify only; do not read clocks")
    timed=sub.add_parser("run",help="Explicit timed phase, in a coordinated quiet window")
    verify=sub.add_parser("verify",help="Verify prepared file hashes without timing")
    verify.add_argument("--directory",required=True,type=Path)
    for q in (prep,timed):
        q.add_argument("--directory",required=True,type=Path)
        q.add_argument("--output",required=True,type=Path)
    timed.add_argument("--cpu",required=True,type=int)
    timed.add_argument("--pairs",type=int,default=12)
    timed.add_argument("--iterations",type=int,default=2048)
    timed.add_argument("--batch",type=int,default=256)
    timed.add_argument("--fixture",action="append",choices=("perceus","perceus-stores","dashboard"))
    timed.add_argument("--case",action="append")
    timed.add_argument("--variant",action="append",choices=MODES[1:])
    a=p.parse_args()
    if a.action=="prepare":
        prepare(a)
    elif a.action=="verify":
        manifest=verified_manifest(a.directory.resolve())
        print(f"Verified {len(manifest['file_hashes'])} files from {manifest['revision']}")
    else:
        a.fixture=a.fixture or ["perceus","dashboard"]
        a.variant=a.variant or list(MODES[1:])
        measure(a)

if __name__=="__main__":
    main()

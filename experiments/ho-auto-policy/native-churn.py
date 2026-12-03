#!/usr/bin/env python3
"""Sanitizer scheduler churn with destination on, including all ready4 variants."""
import argparse
import concurrent.futures
import importlib.util
import json
from pathlib import Path
import shlex
import subprocess
import sys
import tarfile
import tempfile

sys.dont_write_bytecode=True
HERE=Path(__file__).resolve().parent
spec=importlib.util.spec_from_file_location("verify",HERE/"native-verify.py")
v=importlib.util.module_from_spec(spec)
spec.loader.exec_module(v)

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output",required=True,type=Path)
    p.add_argument("--jobs",type=int,default=2)
    a=p.parse_args()
    assert not a.output.exists()
    report=v.metadata()
    report.update(script_sha256=v.file_sha(Path(__file__)),commands=[],rows={})
    with tarfile.open(v.ARCHIVE) as f:
        prior=dict((s.split()[1],s.split()[0]) for s in f.extractfile("generated-traces.sha256").read().decode().splitlines())
    def run(*args,expected=0):
        cmd=list(map(str,args))
        report["commands"].append(shlex.join(cmd))
        r=subprocess.run(cmd,cwd=v.ROOT,env=v.ENV,capture_output=True)
        if r.returncode!=expected:
            raise RuntimeError(f"{cmd}: {r.returncode}\n{r.stdout[-1000:]}\n{r.stderr}")
        return r
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-auto-churn-") as td:
        d=Path(td)
        run(v.COMPILER,"--list-performance","both","--reuse-mode","hybrid","--perceus","both-stores",
            "--typed-backend","int",v.ROOT/"src/test/scheduler_model.rizz","-o",d/"scheduler_model")
        report["generated_sha256"]=v.file_sha(d/"scheduler_model.c")
        def check(cfg):
            s,dest,h,t,label,ho=cfg
            name=f"s{s}-d{dest}-h{h}-t{t}/{label}"
            exe=d/f"s{s}d{dest}h{h}t{t}-{label}"
            run("gcc",*v.SAN,"-include",v.HEADER,"-I"+str(v.RUNTIME),"-I"+str(d),
                "-DRZ_HEAP_STATS",*v.defines(s,dest,h,t,ho),v.ROOT/"src/test/scheduler_native.c","-o",exe,"-lm")
            baseline=prior["scheduler/off/normal/trace-0"]
            r=run(exe)
            assert not r.stderr and v.sha(r.stdout)==baseline,name
            r=run(exe,"--nested",expected=1)
            assert r.stdout==b"" and r.stderr==b"Runtime error: nested heap update\n",name
            churn={}
            for seed in (1,2654435769,3735928559):
                r=run(exe,seed,20000)
                expected=prior[f"scheduler/both/sanitize/churn-{seed}-0"]
                assert not r.stderr and v.sha(r.stdout)==expected,(name,seed)
                churn[str(seed)]=expected
            return name,{"trace_sha256":baseline,"nested_status":1,"churn_sha256":churn}
        jobs=[(s,d,h,t,label,ho) for s,d,h,t in v.VARIANTS if d for label,ho in v.configs(s,d,h,t)]
        with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
            for name,row in pool.map(check,jobs):
                report["rows"][name]=row
                print(name,"PASS",flush=True)
    a.output.write_text(json.dumps(report,indent=2)+"\n")

if __name__=="__main__":main()

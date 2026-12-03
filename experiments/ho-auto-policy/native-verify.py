#!/usr/bin/env python3
"""Run native compiler tests and scheduler differential checks without rebuilding."""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
HEADER = HERE / "ho-auto.h"
RUNTIME = ROOT / "src/runtime"
COMPILER = ROOT / "_build/default/src/bin/main.exe"
TEST = ROOT / "_build/default/src/test/test_runner.exe"
ARCHIVE = ROOT / "experiments/list-performance/native-verification.tar.gz"
SAN = ["-O1", "-g", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie",
       "-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
ENV = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_")}
ENV.update(ASAN_OPTIONS="halt_on_error=1:detect_leaks=1", UBSAN_OPTIONS="halt_on_error=1")
VARIANTS = [(s, d, 0, 0) for s, d in itertools.product(range(5), (0, 1))]
VARIANTS += [(4, d, h, t) for d, (h,t) in itertools.product((0,1), ((1,0),(0,1),(1,1)))]

def sha(data):
    return hashlib.sha256(data).hexdigest()

def file_sha(path):
    return sha(path.read_bytes())

def configs(s, d, h, t):
    equivalent = int(s == 4 and d == 1)
    for label, value in (("auto", None), ("off", 0), ("equivalent", equivalent)):
        yield label, value

def defines(s,d,h,t,ho):
    return [f"-DRZ_HEAP_SCHEDULER={s}", f"-DRZ_HEAP_DESTINATION={d}",
            f"-DRZ_HEAP_CHANNEL_HEADS={h}", f"-DRZ_HEAP_STABLE_TAIL={t}",
            "-DRZ_HEAP_DEFER_BLOCKS=0"] + ([] if ho is None else [f"-DRZ_HEAP_DESTINATION_HO={ho}"])

def metadata():
    return {"revision": subprocess.check_output(["git","rev-parse","HEAD"],cwd=ROOT,text=True).strip(),
            "compiler_sha256": file_sha(COMPILER), "test_sha256": file_sha(TEST),
            "gcc": subprocess.check_output(["gcc","--version"],text=True).splitlines()[0],
            "hashes": {str(p.relative_to(ROOT)): file_sha(p) for p in [
                HEADER, Path(__file__), ARCHIVE, *sorted(RUNTIME.glob("*.h")),
                ROOT/"src/test/scheduler_model.rizz", ROOT/"src/test/scheduler_native.c",
                ROOT/"experiments/destination-passing/destination-test.rizz",
                ROOT/"experiments/destination-passing/destination-test.c",
                ROOT/"experiments/channel-heads/channel-head-probe.c",
                ROOT/"experiments/stable-tail/stable-tail-probe.c"]}}

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("group",choices=["suite","scheduler","sanitizer"])
    p.add_argument("--output",type=Path,required=True)
    a=p.parse_args()
    assert not a.output.exists()
    result=metadata()
    result.update(group=a.group,commands=[],rows={})
    def run(cmd, *, env=ENV, cwd=ROOT, expect=0, strict=True):
        cmd=list(map(str,cmd))
        result["commands"].append(shlex.join(cmd))
        r=subprocess.run(cmd,cwd=cwd,env=env,capture_output=True)
        if r.returncode!=expect or strict and r.stderr:
            raise RuntimeError(f"{cmd}: {r.returncode}\n{r.stdout.decode(errors='replace')[-6000:]}\n{r.stderr.decode(errors='replace')}")
        return r
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-auto-native-") as td:
        d=Path(td)
        if a.group=="suite":
            wrapper=d/"gcc"
            real=shutil.which("gcc")
            for cfg,extra in (("off",{}),("both",{"RIZZO_LIST_PERFORMANCE":"both"}),
                              ("combined",{"RIZZO_LIST_PERFORMANCE":"both","RIZZO_REUSE_MODE":"hybrid","RIZZO_PERCEUS":"both-stores","RIZZO_TYPED_BACKEND":"int"})):
                wrapper.write_text(f'#!/bin/sh\nexec {shlex.quote(real)} -include {shlex.quote(str(HEADER))} -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=1 "$@"\n')
                wrapper.chmod(0o700)
                env=ENV | extra | {"PATH":str(d)+os.pathsep+ENV["PATH"]}
                (d/cfg).mkdir()
                r=run([TEST,"test","--color=never","-o",d/cfg],env=env,cwd=TEST.parent,strict=False)
                stdout=r.stdout.decode()
                assert "Test Successful" in stdout, stdout
                result["rows"][cfg]={"stdout":stdout,"stderr":r.stderr.decode(),"env":extra,"gcc_wrapper":wrapper.read_text()}
                print(cfg,"PASS",flush=True)
        else:
            with tarfile.open(ARCHIVE) as f:
                prior={line.split()[1]:line.split()[0] for line in f.extractfile("generated-traces.sha256").read().decode().splitlines()}
            trace_sha=prior["scheduler/off/normal/trace-0"]
            seeds=(1,2654435769,3735928559) if a.group=="sanitizer" else ()
            opts=SAN if seeds else ["-O2","-g"]
            variants=VARIANTS
            for cfg,listmode,extra in (("off","off",[]),("both","both",[]),("combined","both",["--reuse-mode","hybrid","--perceus","both-stores","--typed-backend","int"])):
                if seeds and cfg=="off":
                    continue
                base=d/cfg
                base.mkdir()
                for fixture,stem in (("src/test/scheduler_model.rizz","scheduler_model"),("experiments/destination-passing/destination-test.rizz","destination-test-generated")):
                    run([COMPILER,"--list-performance",listmode,*extra,fixture,"-o",base/stem],strict=False)
                    result["rows"][cfg+"/"+stem]={"sha256":file_sha(base/(stem+".c"))}
                for s,dest,h,t in variants:
                    for label,ho in configs(s,dest,h,t):
                        key=f"{cfg}/s{s}-d{dest}-h{h}-t{t}/{label}"
                        flags=[*opts,"-include",HEADER,"-I"+str(RUNTIME),"-I"+str(base),"-DRZ_HEAP_STATS",*defines(s,dest,h,t,ho)]
                        exe=base/"scheduler"
                        run(["gcc",*flags,ROOT/"src/test/scheduler_native.c","-o",exe,"-lm"],strict=False)
                        r=run([exe])
                        assert sha(r.stdout)==trace_sha,key
                        n=run([exe,"--nested"],expect=1,strict=False)
                        assert n.stdout==b"" and n.stderr==b"Runtime error: nested heap update\n",key
                        churn={}
                        for seed in seeds:
                            r=run([exe,seed,20000])
                            expected=prior[f"scheduler/both/sanitize/churn-{seed}-0"]
                            assert sha(r.stdout)==expected,(key,seed)
                            churn[str(seed)]=expected
                        run(["gcc",*flags,ROOT/"experiments/destination-passing/destination-test.c","-o",exe,"-lm"],strict=False)
                        effect=run([exe]).stdout
                        assert effect==b"\x1b[2;589008H\x1b[7;977905H\x1b[7;316867H\x1b[8;306759H\x1b[8;125761H",key
                        result["rows"][key]={"trace_sha256":trace_sha,"nested_status":1,"churn_sha256":churn,"effect_sha256":sha(effect)}
                        print(key,"PASS",flush=True)
                for probe,flag in (("channel-heads/channel-head-probe.c","RZ_HEAP_CHANNEL_HEADS"),("stable-tail/stable-tail-probe.c","RZ_HEAP_STABLE_TAIL")):
                    exe=base/"probe"
                    run(["gcc",*opts,"-include",HEADER,"-I"+str(RUNTIME),"-DRZ_HEAP_SCHEDULER=4",f"-D{flag}=1",ROOT/"experiments"/probe,"-o",exe,"-lm"],strict=False)
                    result["rows"][cfg+"/"+probe]=run([exe]).stdout.decode()
    assert metadata()=={k:result[k] for k in metadata()}
    a.output.write_text(json.dumps(result,indent=2)+"\n")

if __name__=="__main__":
    main()

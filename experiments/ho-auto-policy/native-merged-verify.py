#!/usr/bin/env python3
"""Count and correctness checks for merge 966f97f, without timing or source edits."""
import argparse
import concurrent.futures
import hashlib
import importlib.util
import itertools
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import traceback

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
ENV = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_")}
ENV.update(ASAN_OPTIONS="halt_on_error=1:detect_leaks=1", UBSAN_OPTIONS="halt_on_error=1")
SAN = ["-O1", "-g", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie",
       "-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
NORMAL = ["-O2", "-g"]
MODES = ("0 1 2 3 4 4-heads 3-stable 4-stable 4-defer 4-defer-stable 3-single 4-single "
         "4-defer-single 4-heads-stable 4-heads-defer-single 0-dest 1-dest 2-dest 3-dest "
         "4-dest 3-single-dest 4-stable-dest 4-single-dest 4-defer-dest 4-defer-stable-dest "
         "4-defer-single-dest 4-heads-defer-single-dest").split()
VARIANTS = {
    "default": [],
    "hybrid-off": ["--reuse-mode","hybrid","--perceus","off","--list-performance","both"],
    "hybrid-all": ["--reuse-mode","hybrid","--perceus","both-stores","--list-performance","both","--typed-backend","int"],
}
HEADER = HERE / "ho-auto.h"
def sha(data):
    return hashlib.sha256(data).hexdigest()
def fsha(path):
    return sha(path.read_bytes())
def module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    m = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(m)
    return m
def mode_flags(mode):
    s, *features = mode.split("-")
    d, de, st, h = (int("dest" in features), int("defer" in features),
                    2 if "single" in features else int("stable" in features), int("heads" in features))
    cfg = (int(s), d, de, st, h)
    return cfg, [f"-D{k}={v}" for k,v in zip(("RZ_HEAP_SCHEDULER","RZ_HEAP_DESTINATION",
        "RZ_HEAP_DEFER_BLOCKS","RZ_HEAP_STABLE_TAIL","RZ_HEAP_CHANNEL_HEADS"),cfg)]
def main():
    p=argparse.ArgumentParser()
    p.add_argument("group", choices=("scheduler","regression","counts"))
    p.add_argument("--archives",type=Path,required=True)
    p.add_argument("--temp",type=Path,required=True)
    p.add_argument("--output",type=Path,required=True)
    p.add_argument("--jobs",type=int,default=2)
    a=p.parse_args()
    a.temp.mkdir(parents=True,exist_ok=True)
    report={"revision":"966f97f","group":a.group,"generated":{},"rows":{},"commands":[],"errors":[],
            "source_hashes":{}}
    def run(args, cwd=ROOT, expect=0, strict=True):
        cmd=list(map(str,args))
        report["commands"].append({"command":shlex.join(cmd),"cwd":str(cwd)})
        r=subprocess.run(cmd,cwd=cwd,env=ENV,capture_output=True)
        if r.returncode!=expect or strict and r.stderr:
            raise RuntimeError(f"{shlex.join(cmd)}: {r.returncode}\n{r.stdout[-4000:]!r}\n{r.stderr[-4000:]!r}")
        return r
    def save():
        a.output.write_text(json.dumps(report,indent=2)+"\n")
    def source_hashes(path):
        path=Path(path)
        if path.is_relative_to(ROOT):
            report["source_hashes"][str(path.relative_to(ROOT))]=fsha(path)
    for path in [HEADER,Path(__file__),*sorted((ROOT/"src/runtime").glob("*.h"))]:
        source_hashes(path)
    def generate(source, stem, flags, ref="966f97f"):
        archive=a.archives/ref
        compiler=archive/"_build/default/src/bin/main.exe"
        stem.parent.mkdir(parents=True,exist_ok=True)
        run([compiler,*flags,"--overwrite-stdpath",archive/"src/stdlib",source,"-o",stem],cwd=archive,strict=False)
        return stem.with_suffix(".c")
    runtime=ROOT/"src/runtime"
    def prepare_pair(source, stem, flags, key):
        source_hashes(source)
        cur=generate(source,a.temp/key/stem,flags)
        prev=generate(source,a.temp/key/"prior"/stem,flags,"5f34c8e")
        report["generated"][key+"/"+stem]={"candidate":fsha(cur),"5f34c8e":fsha(prev),
            "same":cur.read_bytes()==prev.read_bytes(),"source_sha256":fsha(source)}
        assert cur.read_bytes()==prev.read_bytes(), key
        return cur
    def flags_for(mode,policy):
        cfg,flags=mode_flags(mode)
        effective=int(cfg[0]==4 and cfg[1]==1)
        if policy=="auto": flags+=["-include",HEADER]
        elif policy=="optout": flags+=["-include",HEADER,"-DRZ_HEAP_DESTINATION_HO=0"]
        elif policy=="equiv": flags += [f"-DRZ_HEAP_DESTINATION_HO={effective}"]
        return cfg,effective,flags
    def preproc(d,driver,mode,opts):
        hashes={}
        for policy in ("stock","auto","optout","equiv"):
            cfg,eff,flags=flags_for(mode,policy)
            hashes[policy]=sha(run(["gcc",*opts,"-E","-P","-DRZ_HEAP_STATS",*flags,
                     "-I"+str(runtime),"-I"+str(d),driver],strict=False).stdout)
        assert hashes["stock"]==hashes["optout"],(mode,hashes)
        assert hashes["auto"]==hashes["equiv"],(mode,hashes)
        if not eff:
            assert hashes["stock"]==hashes["auto"],(mode,hashes)
        return hashes
    def exe(d,driver,mode,policy,opts,name,runtime_dir=runtime):
        cfg,eff,flags=flags_for(mode,policy)
        target=d/name
        run(["gcc",*opts,"-DRZ_HEAP_STATS",*flags,"-I"+str(runtime_dir),"-I"+str(d),driver,
             "-o",target,"-lm"],strict=False)
        return target
    def parallel(jobs, fn):
        with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
            futures={pool.submit(fn,j):j for j in jobs}
            for future in concurrent.futures.as_completed(futures):
                try:
                    key,row=future.result()
                    report["rows"][key]=row
                    print(key,"PASS",flush=True)
                except Exception as e:
                    report["errors"].append({"job":repr(futures[future]),"error":traceback.format_exc()})
                    print(futures[future],"FAIL",str(e)[:300],flush=True)
                save()
    if a.group=="scheduler":
        driver=ROOT/"src/test/scheduler_native.c"
        effect=ROOT/"experiments/destination-passing/destination-test.c"
        source_hashes(driver);source_hashes(effect)
        for key,flags in VARIANTS.items():
            prepare_pair(ROOT/"src/test/scheduler_model.rizz","scheduler_model",flags,key)
            prepare_pair(ROOT/"experiments/destination-passing/destination-test.rizz","destination-test-generated",flags,key)
        seeds=(1,2654435769,3735928559)
        expected_effect=b"\x1b[2;589008H\x1b[7;977905H\x1b[7;316867H\x1b[8;306759H\x1b[8;125761H"
        def check(job):
            key,mode,san=job
            d=a.temp/key
            opts=SAN if san else NORMAL
            cfg,eff,_=flags_for(mode,"auto")
            row={"preprocessor":preproc(d,driver,mode,opts),"effect_preprocessor":preproc(d,effect,mode,opts),"runs":{}}
            for policy in ("stock","auto") if eff else ("auto",):
                name=f"{mode}-{policy}-{'san' if san else 'normal'}"
                test=exe(d,driver,mode,policy,opts,name)
                efftest=exe(d,effect,mode,policy,opts,name+"-effect")
                expected=(" ".join(map(str,cfg))+"\n").encode()
                assert run([test,"--configuration"]).stdout==expected
                assert run([efftest,"--configuration"]).stdout==expected
                t=run([test]).stdout
                nested=run([test,"--nested"],expect=1,strict=False)
                assert nested.stdout==b"" and nested.stderr==b"Runtime error: nested heap update\n"
                e=run([efftest]).stdout
                assert e==expected_effect
                traces={"deterministic":sha(t)}
                (d/(name+".trace")).write_bytes(t)
                if san:
                    for seed in seeds:
                        out=run([test,seed,20000]).stdout
                        traces[str(seed)]=sha(out)
                row["runs"][policy]={"traces":traces,"effect_sha256":sha(e),"configuration":expected.decode().strip(),
                                     "nested":1}
                test.unlink();efftest.unlink()
            if eff:
                assert row["runs"]["stock"]==row["runs"]["auto"],row
            return f"{key}/{'san' if san else 'normal'}/{mode}",row
        jobs=[(key,mode,san) for key in VARIANTS for mode in MODES for san in ((False,True) if key=="hybrid-all" else (False,))]
        parallel(jobs,check)
        for key in VARIANTS:
            for san in ("normal","san") if key=="hybrid-all" else ("normal",):
                group=[row["runs"]["auto"]["traces"] for label,row in report["rows"].items() if label.startswith(f"{key}/{san}/")]
                assert all(x==group[0] for x in group), (key,san)
        # Compare the common stock defaults and the scheduler-parent trace.
        group=[row["runs"]["auto"]["traces"]["deterministic"] for row in report["rows"].values()]
        assert all(x==group[0] for x in group)
        d=a.temp/"scheduler-parent"
        generate(ROOT/"src/test/scheduler_model.rizz",d/"scheduler_model",[],"9faacb6")
        parent=a.archives/"9faacb6"
        test=exe(d,parent/"src/test/scheduler_native.c","0","stock",NORMAL,"parent",parent/"src/runtime")
        t=run([test]).stdout
        report["scheduler_parent_trace_sha256"]=sha(t)
        assert sha(t)==group[0]
        save()
    elif a.group=="regression":
        lp=module("lp",ROOT/"experiments/list-performance/compiler-regression.py")
        dh=ROOT/"experiments/destination-higher-order"
        driver=dh/"regression.c";source_hashes(driver)
        d=a.temp/"ho"
        c=prepare_pair(dh/"regression.rizz","regression-generated",[],"ho")
        prior=json.loads((dh/"council-regression.json").read_text())
        prior_rows={(int(next(f[-1] for f in r["flags"] if f.startswith("-DRZ_HEAP_DESTINATION="))),
                     int(next(f[-1] for f in r["flags"] if f.startswith("-DRZ_HEAP_DESTINATION_HO=")))):r["stdout"]
                    for r in prior["sanitized"]}
        assert fsha(c)==prior["generated_c"]["sha256"]
        lr=ROOT/"experiments/list-performance"
        prior_list=json.loads((lr/"compiler-regression-verification.json").read_text())
        source_hashes(lr/"compiler-regression.c")
        configs=list(itertools.product(lp.PERCEUS,lp.REUSE,lp.MODES))
        for perc,reuse,listmode in configs:
            key=f"list/{perc}/{reuse}/{listmode}"
            c=prepare_pair(lr/"compiler-regression.rizz","model",
                           ["--perceus",perc,"--reuse-mode",reuse,"--list-performance",listmode,"--typed-backend","off"],key)
            lp.verify(c.read_text(),listmode,perc,reuse)
            assert fsha(c)==prior_list["builds"][f"{perc}/{reuse}/{listmode}"]["generated_sha256"]
        def check(job):
            key,mode,policy,kind=job
            d=a.temp/key
            opts=SAN if kind=="san" else NORMAL
            if kind=="debug": opts=SAN+["-D__RZ_DEBUG_INFO"]
            h=key=="ho"
            host=driver if h else lr/"compiler-regression.c"
            test=exe(d,host,mode,policy,opts,f"{mode}-{policy}-{kind}")
            out=run([test]).stdout.decode()
            cfg,eff,_=flags_for(mode,policy)
            if h:
                # Debug logs include extra diagnostic text; test-owned assertions still check every oracle.
                if kind!="debug": assert out==prior_rows[cfg[1],eff if policy=="auto" else 0],(job,out)
                if kind=="normal":
                    assert run([test,"--deep"]).stdout==b"ordinary depth=4096 direct=17 dynamic=19\n"
            else:
                assert "PASS:" in out,out
            test.unlink()
            return f"{key}/{mode}/{policy}/{kind}",{"stdout":out if kind!="debug" else out[-2000:],"stdout_sha256":sha(out.encode())}
        modes=("4-defer-single","4-heads-defer-single","4-defer-single-dest","4-heads-defer-single-dest")
        jobs=[("ho",mode,policy,kind) for mode in modes for policy in ("auto","optout") for kind in ("normal","san","debug")]
        jobs += [(f"list/{p}/{r}/{l}",mode,policy,"san") for p,r,l in configs
                  for mode in ("4-heads-defer-single","4-heads-defer-single-dest") for policy in ("auto","optout")]
        parallel(jobs,check)
    else:
        m=module("matrix",ROOT/"experiments/list-performance/compiler-matrix.py")
        name,source,driver,time_driver,includes,pinned,cases=m.prepare("ho",a.temp)[0]
        m.runtime(a.temp/"runtime")
        old=m.read_json(ROOT/"experiments/list-performance/compiler-ho-counts.json.gz")
        for p,l in (("off","off"),("off","both"),("both-stores","off"),("both-stores","both")):
            key=f"{p}/{l}"
            c=prepare_pair(source,"model",["--reuse-mode","eager","--perceus",p,"--list-performance",l],key)
            info=old["generated"][name][key]
            assert fsha(c)==info["c_sha256"]
            assert fsha(source)==info["source_sha256"]
            assert fsha(driver)==info["count_driver_sha256"]
            assert fsha(time_driver)==info["time_driver_sha256"]
            d=a.temp/key/"counted";d.mkdir()
            m.instrument(c,d/"model.c")
        def check(job):
            key,mode,policy=job
            d=a.temp/key/"counted"
            cfg,eff,flags=flags_for(mode,policy)
            test=d/f"{mode}-{policy}"
            run(["gcc","-O2","-std=c11","-DDP_PROFILE","-DRZ_HEAP_STATS","-DDH_COUNT",*flags,
                 "-I"+str(d),"-I"+str(a.temp/"runtime"),"-I"+str(includes),driver,"-o",test,"-lm"],strict=False)
            rows={}
            for case,argv in cases.items():
                row=json.loads(run([test,*argv]).stdout)
                effective=eff if policy=="auto" else int(policy=="forced-on")
                m.validate(row,"ho",argv,"ho" if effective else "direct")
                baseline=old["cases"][name][f"s{4 if cfg[0]==4 else 0}-{'ho' if effective else 'direct'}/{case}"][key]
                m.compare(row,baseline)
                for k in ("attempts","hits","signal_allocations"):
                    assert row["event_delta"][k]==baseline["event_delta"][k]
                if cfg[0]==0:
                    for phase in ("setup","events","teardown"):
                        assert row[phase]==baseline[phase],(job,case,phase)
                rows[case]=row
            test.unlink()
            return f"{key}/{mode}/{policy}",rows
        # Adverse scan and both ready4 combinations. Stock/off equivalence is proven by scheduler preprocessor checks.
        jobs=[(f"{p}/{l}",mode,policy) for p,l in (("off","off"),("off","both"),("both-stores","off"),("both-stores","both"))
              for mode in ("0-dest","4-defer-single-dest","4-heads-defer-single-dest")
              for policy in ("auto","optout")]
        parallel(jobs,check)
        for key in ("off/off","off/both","both-stores/off","both-stores/both"):
            assert report["rows"][f"{key}/0-dest/auto"]==report["rows"][f"{key}/0-dest/optout"]
    save()
    assert not report["errors"],len(report["errors"])
if __name__=="__main__":
    main()

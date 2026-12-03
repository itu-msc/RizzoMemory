#!/usr/bin/env python3
"""Compile real managed list/dashboard fixtures; verify counts or run paired native timings."""
import argparse
import concurrent.futures
import gzip
import importlib.util
import itertools
import json
import os
from pathlib import Path
import shlex
import statistics
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
HERE=Path(__file__).resolve().parent
ROOT=HERE.parents[1]
LP=ROOT/"experiments/list-performance"
DH=ROOT/"experiments/destination-higher-order"
def load(name,path):
    spec=importlib.util.spec_from_file_location(name,path)
    mod=importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod
m=load("matrix",LP/"compiler-matrix.py")
v=load("verify",HERE/"native-verify.py")

# Cross list specialization and Perceus endpoints for all schedulers.
# The old matrix separately covers transfer-only and callback-only.
MODES=(("off","off"),("off","both"),("both-stores","off"),("both-stores","both"))
ENV=v.ENV

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("group",choices=("ho","reactive","regression"))
    p.add_argument("--output",required=True,type=Path)
    p.add_argument("--jobs",type=int,default=4)
    p.add_argument("--sanitize",action="store_true")
    p.add_argument("--timing",action="store_true")
    p.add_argument("--counts",type=Path)
    p.add_argument("--cpu",type=int)
    p.add_argument("--pairs",type=int,default=12)
    p.add_argument("--case",action="append")
    p.add_argument("--variant",action="append")
    p.add_argument("--scheduler",type=int,choices=(0,4),action="append")
    p.add_argument("--comparison",choices=("off=auto","off=on"),action="append")
    p.add_argument("--build-only",action="store_true",help="Compile timing binaries without running a sample")
    a=p.parse_args()
    assert not a.output.exists()
    assert a.timing or not (a.case or a.variant or a.scheduler or a.comparison or a.build_only)
    if a.timing:
        assert a.jobs>=1
    def selected(value,choices):
        return not choices or value in choices
    comparisons=tuple((l,r) for l,r in (("off","auto"),("off","on")) if selected(l+"="+r,a.comparison))
    assert not a.timing or (not a.sanitize and a.counts and a.cpu in os.sched_getaffinity(0)
                            and a.pairs>=2 and a.pairs%2==0)
    sha=v.file_sha
    priorpath=LP/f"compiler-{a.group}-counts.json.gz" if a.group!="regression" else DH/"council-regression.json"
    prior=m.read_json(priorpath)
    result={"revision":v.metadata()["revision"],"compiler_sha256":sha(v.COMPILER),
            "gcc":v.metadata()["gcc"],"group":a.group,"sanitize":a.sanitize,"timing":a.timing,
            "timing_options":{"cpu":a.cpu,"pairs":a.pairs,"case":a.case,"variant":a.variant,"scheduler":a.scheduler,"comparison":a.comparison,"build_only":a.build_only},
            "hashes":{str(p.relative_to(ROOT)):sha(p) for p in (
                v.HEADER,Path(__file__),HERE/"native-verify.py",priorpath,LP/"compiler-matrix.py",
                *sorted(v.RUNTIME.glob("*.h")))},"generated":{},"rows":{},"commands":[]}
    commands=result["commands"]
    def run(*args,strict=True):
        cmd=list(map(str,args))
        commands.append(shlex.join(cmd))
        r=subprocess.run(cmd,cwd=ROOT,env=ENV,capture_output=True,text=True)
        if r.returncode or strict and r.stderr:
            raise RuntimeError(f"{cmd}: {r.returncode}\n{r.stdout[-3000:]}\n{r.stderr}")
        return r.stdout
    def compile_bin(d,target,driver,includes,s,dest,h,t,ho,flags,runtime):
        run("gcc",*flags,"-include",v.HEADER,*v.defines(s,dest,h,t,ho),
            "-I"+str(d),"-I"+str(runtime),"-I"+str(includes),driver,"-o",target,"-lm",strict=False)
    opts=v.SAN if a.sanitize else ["-std=c11","-O3" if a.timing else "-O2"]
    ref=m.read_json(a.counts) if a.timing else None
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-auto-matrix-") as td:
        tmp=Path(td)
        if a.group=="regression":
            opts=[o for o in opts if o != "-std=c11"]
            source=DH/"regression.rizz"
            driver=DH/"regression.c"
            run(v.COMPILER,"--print-ast:rc",source,"-o",tmp/"regression-generated",strict=False)
            result["generated"]={"source_sha256":sha(source),"driver_sha256":sha(driver),
                                 "c_sha256":sha(tmp/"regression-generated.c")}
            assert result["generated"]["c_sha256"]==prior["generated_c"]["sha256"]
            prior_rows={(int(next(f[-1] for f in r["flags"] if f.startswith("-DRZ_HEAP_DESTINATION="))),
                         int(next(f[-1] for f in r["flags"] if f.startswith("-DRZ_HEAP_DESTINATION_HO=")))):r["stdout"]
                        for r in prior["sanitized"]}
            if a.timing:
                # Dedicated repeated fallback controls use the same regression source and fresh owners.
                # The one-shot regression remains the semantic reference; timing each event excludes setup/teardown.
                assert ref["generated"]==result["generated"]
                assert ref["hashes"]==result["hashes"] and ref["compiler_sha256"]==result["compiler_sha256"] and not ref["timing"]
                control=tmp/"control.c"
                control.write_text("""#define _POSIX_C_SOURCE 200809L
#include <time.h>
#include "regression.c"
static uint64_t now(void) { struct timespec t; assert(!clock_gettime(CLOCK_MONOTONIC,&t)); return (uint64_t)t.tv_sec*1000000000+t.tv_nsec; }
int main(int argc, char **argv) {
    assert(argc==2);
    const size_t n=1024, rounds=64;
    bool shared=!strcmp(argv[1],"shared");
    assert(shared || !strcmp(argv[1],"double"));
    rz_init_rizzo();
    uint64_t elapsed=0;
    for (size_t r=0;r<rounds;r++) {
        rz_channel_t c=rz_channel_alloc();
        rz_box_t owners[n], sources[n];
        for (size_t i=0;i<n;i++) {
            if (shared) {
                sources[i]=rz_call(rizz_ho_fresh,1,(rz_box_t[]){rz_make_int(42)});
                rz_refcount_inc_box(sources[i]);
                owners[i]=rz_call(rizz_ho_shared_root,2,(rz_box_t[]){rz_make_channel(c),sources[i]});
            } else owners[i]=root(rizz_ho_double_root,c);
            check_int(owners[i],0,false);
        }
        uint64_t start=now(); rz_step(c,rz_make_int(43)); elapsed+=now()-start;
        for (size_t i=0;i<n;i++) {
            check_int(owners[i],shared?42:43,true);
            if(shared) { check_int(sources[i],42,false); assert(signal(sources[i])->_base.refcount==1); rz_refcount_dec_box(sources[i]); }
            rz_refcount_dec_box(owners[i]);
        }
        heap(0);
    }
    free(rz_global_output_signals); free(rz_global_port_output_signals); rz_heap_init();
    printf("{\\\"step_ns\\\":%" PRIu64 "}\\n",elapsed);
    return 0;
}
""")
                # Stats here only check cleanup, not on the timed forwarding path.
                # Use a copy without stats references for the uninstrumented timing build.
                s=driver.read_text().replace("assert(!rz_heap_stats.live_edges);","").replace("int main(int argc, char **argv)","static int regression_main(int argc, char **argv)")
                start=s.index("static void event("); end=s.index("static rz_box_t root(",start)
                s=s[:start]+"""static void event(const char *name, rz_channel_t c, int64_t value, uint64_t attempts, uint64_t hits) {
                    (void)name; (void)attempts; (void)hits; rz_step(c,rz_make_int(value)); }
"""+s[end:]
                (tmp/"regression.c").write_text(s)
                result["timing_driver_sha256"]=sha(control)
                result["timing_regression_driver_sha256"]=sha(tmp/"regression.c")
                for sched in (0,4):
                    if not selected(sched,a.scheduler): continue
                    bins={}
                    for label,ho in (("auto",None),("off",0),("on",1)):
                        exe=tmp/f"s{sched}-{label}"
                        compile_bin(tmp,exe,control,DH,sched,1,0,0,ho,opts,v.RUNTIME)
                        bins[label]=exe
                    if a.build_only: continue
                    for case in ("double","shared"):
                        if not selected(case,a.case): continue
                        for left,right in comparisons:
                            result["rows"][f"s{sched}/{case}/{left}={right}"]=measure(run,a,bins,[case],left,right)
            else:
                def test_reg(cfg):
                    s,d,h,t,label,ho=cfg
                    exe=tmp/f"s{s}d{d}h{h}t{t}-{label}"
                    compile_bin(tmp,exe,driver,DH,s,d,h,t,ho,[*opts,"-DRZ_HEAP_STATS"],v.RUNTIME)
                    stdout=run(exe)
                    effective=ho if ho is not None else int(s==4 and d)
                    assert stdout==prior_rows[d, effective], cfg
                    deep=None if a.sanitize else run(exe,"--deep")
                    assert deep is None or deep=="ordinary depth=4096 direct=17 dynamic=19\n"
                    return f"s{s}-d{d}-h{h}-t{t}/{label}", {"stdout":stdout,"deep":deep}
                jobs=[(s,d,h,t,label,ho) for s,d,h,t in v.VARIANTS for label,ho in v.configs(s,d,h,t)]
                with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
                    for key,row in pool.map(test_reg,jobs):
                        result["rows"][key]=row
                        print(key,"PASS",flush=True)
        else:
            name,source,driver,time_driver,includes,pinned,cases=m.prepare(a.group,tmp)[0]
            if not a.timing and not a.sanitize:
                m.runtime(tmp/"runtime")
                if a.group=="reactive":
                    ctl=driver.parent.parent/"destination-passing/driver.c"
                    ctl.write_text(ctl.read_text().replace('    printf(",\\"scheduler\\":','    printf(",\\"live_edges\\":%" PRIu64, rz_heap_stats.live_edges);\n    printf(",\\"scheduler\\":'))
            generated={}
            for perceus,mode in MODES:
                key=f"{perceus}/{mode}"
                d=tmp/(perceus+"-"+mode)
                d.mkdir()
                run(v.COMPILER,"--reuse-mode","eager","--perceus",perceus,"--overwrite-stdpath",
                    ROOT/"src/stdlib",source,"--list-performance",mode,"-o",d/"model",strict=False)
                model=d/"model.c"
                prior_gen=prior["generated"][name][key]
                info={k:sha(p) for k,p in (("source_sha256",source),("c_sha256",model),
                           ("count_driver_sha256",driver),("time_driver_sha256",time_driver))}
                assert all(info[k]==prior_gen[k] for k in info),(key,info)
                result["generated"][key]=info
                if not a.timing and not a.sanitize:
                    (d/"counted").mkdir()
                    m.instrument(model,d/"counted/model.c")
                generated[key]=d
            if a.timing:
                assert ref["generated"]==result["generated"]
                assert ref["compiler_sha256"]==result["compiler_sha256"] and not ref["timing"]
                assert ref["hashes"]==result["hashes"]
                for key,d in generated.items():
                    if not selected(key,a.variant): continue
                    if a.group=="ho" and key not in ("both-stores/off","both-stores/both","off/both"):continue
                    if a.group=="reactive" and key not in ("both-stores/off","both-stores/both","off/both"):continue
                    for s in (0,4) if a.group=="ho" else (4,):
                        if not selected(s,a.scheduler): continue
                        bins={}
                        for label,ho in (("auto",None),("off",0),("on",1)):
                            exe=d/f"s{s}-{label}"
                            compile_bin(d,exe,time_driver,includes,s,1,0,0,ho,opts,v.RUNTIME)
                            bins[label]=exe
                        if a.build_only: continue
                        for case,argv in cases.items():
                            if not selected(case,a.case): continue
                            if a.group=="ho" and case.startswith("map-scan") and key!="both-stores/off":continue
                            def validate_timed(row,label):
                                refkey=f"{key}/s{s}/{label if label!='on' else 'equivalent'}/{case}"
                                # Explicit on at scheduler 0 uses old HO count reference.
                                if s==0 and label=="on":
                                    old=prior["cases"][name][f"s0-ho/{case}"][key]
                                else: old=ref["rows"][refkey]
                                m.compare(row,old)
                            for left,right in comparisons:
                                result["rows"][f"{key}/s{s}/{case}/{left}={right}"]=measure(run,a,bins,argv,left,right,validate_timed)
            else:
                def test(cfg):
                    key,s,label,ho=cfg
                    d=generated[key]
                    exe=d/f"s{s}-{label}"
                    flags=opts if a.sanitize else [*opts,"-DDP_PROFILE","-DRZ_HEAP_STATS"]+(["-DDH_COUNT"] if a.group=="ho" else [])
                    compile_bin(d if a.sanitize else d/"counted",exe,time_driver if a.sanitize else driver,includes,
                                s,1,0,0,ho,flags,v.RUNTIME if a.sanitize else tmp/"runtime")
                    out={}
                    for case,argv in cases.items():
                        row=json.loads(run(exe,*argv))
                        effective=ho if ho is not None else int(s==4)
                        if not a.sanitize:
                            m.validate(row,a.group,argv,"ho" if effective else "direct")
                            if a.group=="reactive":
                                assert row["teardown"]["live_edges"]==0
                                assert 0 <= row["events"]["destination_hits"] <= row["events"]["destination_attempts"]
                        if a.group=="ho":
                            baseline=prior["cases"][name][f"s{int(s==4)*4}-{'ho' if effective else 'direct'}/{case}"][key]
                        else: baseline=prior["cases"][name][f"s4-off/{case}"][key]
                        m.compare(row,baseline)
                        if a.group=="ho" and not a.sanitize:
                            for k in ("attempts","hits","signal_allocations"):
                                assert row["event_delta"][k]==baseline["event_delta"][k],(cfg,case,k)
                            if s in (0,4):
                                assert row["event_delta"]==baseline["event_delta"],(cfg,case,"event_delta")
                                # All counters, every phase, and complete event trace.
                                for phase in ("setup","events","teardown"):
                                    assert row[phase]==baseline[phase],(cfg,case,phase)
                        if a.sanitize: row.pop("step_ns",None); row.pop("event_ns",None)
                        out[f"{key}/s{s}/{label}/{case}"]=row
                    return out
                jobs=[(key,s,label,ho) for key in generated for s in range(5)
                      for label,ho in (("auto",None),("off",0),("equivalent",int(s==4)))]
                if a.sanitize: jobs=[j for j in jobs if j[0] in ("both-stores/off","both-stores/both") and j[2] in ("auto","off")]
                with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
                    for out in pool.map(test,jobs):
                        result["rows"].update(out)
                        print(next(iter(out)),"PASS",flush=True)
                if not a.sanitize:
                    for key in generated:
                        for s in range(5):
                            for case in cases:
                                row=lambda label:result["rows"][f"{key}/s{s}/{label}/{case}"]
                                assert row("auto")==row("equivalent"),(key,s,case)
                                if s!=4: assert row("auto")==row("off"),(key,s,case)
    assert all(sha(ROOT/k)==h for k,h in result["hashes"].items())
    assert sha(v.COMPILER)==result["compiler_sha256"]
    if a.timing and not a.build_only:
        assert result["rows"], "No selected timing comparisons"
    m.write_json(a.output,result)

def measure(run,a,bins,argv,left,right,validate=None):
    samples={left:[],right:[]}
    orders=[]
    for i in range(a.pairs):
        order=[left,right] if i%2==0 else [right,left]
        orders.append(order)
        for label in order:
            row=json.loads(run("taskset","-c",a.cpu,bins[label],*argv))
            if validate: validate(row,label)
            assert row["step_ns"]>0
            samples[label].append(row["step_ns"])
    ratios=[r/l for l,r in zip(samples[left],samples[right])]
    return {"orders":orders,"samples_ns":samples,"ratios_right_over_left":ratios,"median_ratio":statistics.median(ratios)}

if __name__=="__main__":
    main()

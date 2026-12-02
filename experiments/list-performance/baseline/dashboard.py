import gzip, hashlib, importlib.util, itertools, json, os, pathlib, re, subprocess, sys
P=pathlib.Path
root=P.cwd()
out=P(sys.argv[1]).resolve() if len(sys.argv)>1 else P(__file__).resolve().parent
out.mkdir(parents=True,exist_ok=True)
def load(name,path):
    spec=importlib.util.spec_from_file_location(name,path)
    m=importlib.util.module_from_spec(spec); spec.loader.exec_module(m); return m
sys.dont_write_bytecode=True
pc=load("perceus",root/"experiments/perceus/bench.py")
hy=load("hybrid",root/"experiments/hybrid-reuse/bench.py")
ar=hy.archive(out)
combined=hy.load_combined(ar)
source, hashes=combined.source()
reference=json.loads(gzip.decompress((ar/hy.COUNT_PATH).read_bytes()))
assert hashes==reference["inputs"]
assert hashlib.sha256(source.encode()).hexdigest()==reference["combined_source_sha256"]
for name, sha in ((p.name,hy.sha(p)) for p in (ar/"src/stdlib").glob("*") if p.is_file()):
    assert hy.sha(root/"src/stdlib"/name)==sha
(out/"model.rizz").write_text(source)
pc.instrument_runtime(out/"runtime")
# Dynamically attribute helper calls by originating generated source site.
# Keep actual guard/transfer logic and existing generic counters intact.
commands=[]
def run(cmd,**kw):
    cmd=list(map(str,cmd)); commands.append(cmd)
    return subprocess.run(cmd,cwd=root,check=True,**kw)
variants=list(itertools.product(("eager","drop-guided"),pc.PERCEUS))
cases=["list-heavy","dashboard-sparse","dashboard-dense"]
result={"revision":run(["git","rev-parse","HEAD"],capture_output=True,text=True).stdout.strip(),
        "reference":hy.REFERENCE,"source_sha256":reference["combined_source_sha256"],
        "compiler_sha256":hy.sha(root/"_build/default/src/bin/main.exe"),"commands":commands,"case_arguments":{c:combined.CASES[c] for c in cases},"generated":{},"cases":{}}
# Compile all first, then use one shared runtime layout with counters through maximum site count.
compiled={}
for reuse,mode in variants:
    v=f"{reuse}-{mode}"; d=out/v; (d/"counted").mkdir(parents=True)
    run([root/"_build/default/src/bin/main.exe","--reuse-mode",reuse,"--perceus",mode,"--overwrite-stdpath",ar/"src/stdlib",out/"model.rizz","-o",d/"model"])
    cand,helpers=pc.instrument_generated(d/"model.c",d/"counted/model.c")
    result["generated"][v]={"c_sha256":hy.sha(d/"model.c"),"specialized_sites":helpers,"candidates":cand}
    compiled[v]=d
n=max(len(x["specialized_sites"]) for x in result["generated"].values())
core=out/"runtime/core.h"
s=core.read_text()
sitefields=[f"site_{i}_{kind}" for i in range(n) for kind in ("attempts","hits")]
s=pc.base.replace_one(s,"X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse)","X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse) "+" ".join(f"X({x})" for x in sitefields))
# wrapper increments attempt and hit without replacing original helper or fallback.
for i in range(n):
    s+=f"\nstatic inline bool pc_site_{i}(rz_box_t x, uint64_t mask, bool reset) {{ ++pc.site_{i}_attempts; bool ok = rz_perceus_try_drop(x, mask, reset); if (ok) ++pc.site_{i}_hits; return ok; }}\n"
core.write_text(s)
for reuse,mode in variants:
    v=f"{reuse}-{mode}"; d=compiled[v]
    path=d/"counted/model.c"; s=path.read_text()
    counter=itertools.count()
    s=re.sub(r"rz_perceus_try_drop\(",lambda m:f"pc_site_{next(counter)}(",s)
    assert next(counter)==len(result["generated"][v]["specialized_sites"])
    path.write_text(s)
    result["generated"][v]["instrumented_c_sha256"]=hy.sha(path)
    exe=d/"counted-app"
    run(["cc","-O2","-std=c11","-DDP_PROFILE","-DRZ_HEAP_SCHEDULER=4","-DRZ_HEAP_DESTINATION=0","-DRZ_HEAP_DEFER_BLOCKS=0","-DRZ_HEAP_STABLE_TAIL=0","-DRZ_HEAP_CHANNEL_HEADS=0","-DRZ_HEAP_DESTINATION_HO=0",f"-I{d/'counted'}",f"-I{out/'runtime'}",ar/hy.COMBINED/"app-driver.c","-o",exe,"-lm"])
    for case in cases:
        data=json.loads(run([exe,*combined.CASES[case]],capture_output=True,text=True).stdout)
        old=reference["cases"][case][f"{reuse}/4"]["profile"]
        for key in ("digest","kind","active","idle","event_count"):
            assert data[key]==old[key], (case,v,key,data[key],old[key])
        assert data["step_ns"]==0 and data["teardown"]["signals"]==0
        for phase in ("setup","events","teardown"):
            assert data[phase]["signals"]==old[phase]["signals"]
            pc.checked_counts(data[phase]["profile"]["counts"],mode)
        data["events_delta"]=pc.base.normalized(pc.base.delta(data["events"]["profile"],data["setup"]["profile"]))
        metrics=data["events_delta"]["counts"]
        pc.checked_counts(metrics,mode)
        teardown=data["teardown"]["profile"]["counts"]
        assert teardown["ordinary_alloc"]==teardown["ordinary_free"], (case,v,"ordinary object cleanup")
        assert sum(metrics[f"site_{i}_attempts"] for i in range(n))==sum(metrics[f"{k}_attempts"] for k in pc.SPECIAL)
        assert sum(metrics[f"site_{i}_hits"] for i in range(n))==sum(metrics[f"{k}_hits"] for k in pc.SPECIAL)
        result["cases"].setdefault(case,{})[v]=data
        print(case,v,data["digest"],flush=True)
for c,values in result["cases"].items():
    for r in ("eager","drop-guided"):
        def count(m):return values[f"{r}-{m}"]["events_delta"]["counts"]
        pc.verify_transfer_delta(count("off"),count("drop"))
        pc.verify_transfer_delta(count("immediate"),count("both"))
        pc.verify_immediate_delta(count("off"),count("immediate"))
result["instrumented_core_sha256"]=hy.sha(core)
result["script_sha256"]=hy.sha(P(__file__))
(out/"dashboard.json").write_text(json.dumps(result,indent=2)+"\n")

#!/usr/bin/env python3
"""Supplemental scan controls, actual HO preprocessing, debug layout, and source provenance."""
import hashlib, importlib.util, json, os, pathlib, shlex, subprocess, sys, itertools
sys.dont_write_bytecode=True
P=pathlib.Path(__file__).resolve().parent
R=P.parents[1]
T=pathlib.Path(sys.argv[1])
A=pathlib.Path(sys.argv[2])
spec=importlib.util.spec_from_file_location("v",P/"native-merged-verify.py")
v=importlib.util.module_from_spec(spec);spec.loader.exec_module(v)
M=v.module("m",R/"experiments/list-performance/compiler-matrix.py")
H=R/"experiments/destination-higher-order/regression.c"
L=R/"experiments/list-performance/compiler-regression.c"
runtime=R/"src/runtime"
report={"commands":[],"source":{},"generated":{},"scan_forced_on":{},"ho_preprocessed":{},"debug":{}}
def run(args,cwd=R):
    args=list(map(str,args));report["commands"].append({"command":shlex.join(args),"cwd":str(cwd)})
    p=subprocess.run(args,cwd=cwd,env=v.ENV,capture_output=True)
    if p.returncode: raise RuntimeError((args,p.returncode,p.stderr[-3000:],p.stdout[-3000:]))
    return p.stdout
def save():
    (P/"native-merged-extra.json").write_text(json.dumps(report,indent=2)+"\n")
def hashfile(p):return hashlib.sha256(p.read_bytes()).hexdigest()
source_files=set(p.relative_to(R) for p in (R/"src").rglob("*") if p.is_file())
source_files.update(p.relative_to(R) for d in (P,R/"experiments/list-performance",R/"experiments/destination-higher-order") for p in d.glob("*") if p.suffix in (".c",".rizz",".h",".py") and not p.name.startswith("native-merged"))
for f in sorted(source_files):
    report["source"][str(f)]={pin:hashfile(d/f) if (d/f).is_file() else None for pin,d in (("worktree",R),("966f97f",A/"966f97f"),("5f34c8e",A/"5f34c8e"),("9faacb6",A/"9faacb6"))}
    assert report["source"][str(f)]["worktree"]==report["source"][str(f)]["966f97f"],f
# Compiler sources match first parent, scheduler sources match second.
for f,h in report["source"].items():
    if f.startswith(("src/lib/","src/bin/","src/stdlib/")): assert h["966f97f"]==h["5f34c8e"]
    if f.startswith(("src/test/scheduler","src/test/run_scheduler_tests.sh","src/runtime/heap_index.h")): assert h["966f97f"]==h["9faacb6"]
save()
# Preprocess a model with real HO adapter metadata, not merely scheduler model without any adapters.
d=T/"regression/ho"
for mode in v.MODES:
    cfg,defs=v.mode_flags(mode);eff=int(cfg[0]==4 and cfg[1])
    hashes={}
    for policy,flags in (("stock",[]),("auto",["-include",v.HEADER]),("optout",["-include",v.HEADER,"-DRZ_HEAP_DESTINATION_HO=0"]),("equiv",[f"-DRZ_HEAP_DESTINATION_HO={eff}"])):
        data=run(["gcc","-E","-P","-DRZ_HEAP_STATS",*defs,*flags,"-I"+str(d),"-I"+str(runtime),H])
        assert (b"rz_advance_root_destination(" in data)==(policy in ("auto","equiv") and bool(eff))
        hashes[policy]=v.sha(data)
    assert hashes["auto"]==hashes["equiv"] and hashes["stock"]==hashes["optout"]
    assert (hashes["auto"]!=hashes["stock"])==bool(eff)
    report["ho_preprocessed"][mode]=hashes
save()
# Actual prior adverse scan forced HO; compare full event counts to previous compiler matrix.
name="higher-order"
old=M.read_json(R/"experiments/list-performance/compiler-ho-counts.json.gz")
for key in ("off/off","off/both","both-stores/off","both-stores/both"):
    d=T/"counts"/key/"counted";host=T/"counts/ho/count.c";includes=host.parent
    exe=d/"forced-on-scan"
    run(["gcc","-O2","-std=c11","-DDP_PROFILE","-DRZ_HEAP_STATS","-DDH_COUNT","-DRZ_HEAP_SCHEDULER=0","-DRZ_HEAP_DESTINATION=1","-DRZ_HEAP_DESTINATION_HO=1","-I"+str(d),"-I"+str(T/"counts/runtime"),"-I"+str(includes),host,"-o",exe,"-lm"])
    rows={}
    for case in ("list-sparse","list-dense","list-active32","list-dormant4064","map-scan-sparse"):
        argv=M.HO[case];row=json.loads(run([exe,*argv]));M.validate(row,"ho",argv,"ho")
        baseline=old["cases"][name]["s0-ho/"+case][key]
        M.compare(row,baseline)
        for phase in ("setup","events","teardown"):
            assert row[phase]==baseline[phase],(key,case,phase)
        rows[case]=row
    report["scan_forced_on"][key]=rows;exe.unlink()
    print(key,"forced-on scan PASS",flush=True);save()
# Check debug layout with list regression and actual hybrid compiler endpoints.
for perc,typed in (("off","off"),("both-stores","int")):
    d=T/"debug"/perc;d.mkdir(parents=True,exist_ok=True)
    src=R/"experiments/list-performance/compiler-regression.rizz"
    args=["--overwrite-stdpath",None,"--reuse-mode","hybrid","--perceus",perc,
          "--list-performance","both","--typed-backend",typed,src,"-o",None]
    for pin in ("966f97f","5f34c8e"):
        arch=A/pin
        args[1]=arch/"src/stdlib";args[-1]=d/("model" if pin=="966f97f" else "prior")
        run([arch/"_build/default/src/bin/main.exe",*args],arch)
    h1,h2=hashfile(d/"model.c"),hashfile(d/"prior.c")
    assert h1==h2
    report["generated"][perc]={"966f97f":h1,"5f34c8e":h2}
    for mode in ("4-heads-defer-single","4-heads-defer-single-dest"):
        _,defs=v.mode_flags(mode)
        for policy in ("auto","optout"):
            flags=["-include",v.HEADER]+(["-DRZ_HEAP_DESTINATION_HO=0"] if policy=="optout" else [])
            exe=d/f"{mode}-{policy}"
            run(["gcc",*v.SAN,"-D__RZ_DEBUG_INFO","-DRZ_HEAP_STATS",*defs,*flags,"-I"+str(d),"-I"+str(runtime),L,"-o",exe,"-lm"])
            out=run([exe]);assert b"PASS:" in out
            report["debug"][f"{perc}/{mode}/{policy}"]={"sha256":v.sha(out),"tail":out[-500:].decode()}
            exe.unlink()
            print(perc,mode,policy,"debug PASS",flush=True);save()
# Compare the scheduler-parent generated C for the shared updated fixture.
for fixture,stem in (("src/test/scheduler_model.rizz","scheduler_model"),
                     ("experiments/destination-passing/destination-test.rizz","destination-test-generated")):
    d=T/"extra-parent";d.mkdir(exist_ok=True);arch=A/"9faacb6"
    run([arch/"_build/default/src/bin/main.exe","--overwrite-stdpath",arch/"src/stdlib",R/fixture,"-o",d/stem],arch)
    cand=T/"scheduler/default"/(stem+".c");prev=d/(stem+".c")
    report["generated"][stem]={"966f97f":hashfile(cand),"9faacb6":hashfile(prev),"same":cand.read_bytes()==prev.read_bytes()}
save()

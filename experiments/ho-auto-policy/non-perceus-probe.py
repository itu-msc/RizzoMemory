#!/usr/bin/env python3
"""Count and disassemble baseline-only runtime alternatives. Never time."""
import gzip
import importlib.util
import itertools
import json
import os
from pathlib import Path
import shutil
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
spec = importlib.util.spec_from_file_location("matrix", ROOT/"experiments/list-performance/compiler-matrix.py")
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
COMPILER = ROOT/"_build/default/src/bin/main.exe"
MODES = ("base", "reset", "small-app")
COUNTERS = ("baseline_shared_reset", "baseline_app0", "baseline_app1")
RESET = """    if(obj->header.refcount != 1) {
        rz_refcount_dec(obj);
        return NULL;
    }"""
APP = """        size_t n = fun->_base.header.num_fields;
        /* Alternatively 'rz_box_t args[n + 1]' but that doesn work for all C-compilers */"""
def patch(path, mode, counted):
    p = path/"core.h"
    s = p.read_text()
    if counted:
        s = m.once(s, "X(callback2_fallbacks)", "X(callback2_fallbacks) " + " ".join("X("+x+")" for x in COUNTERS))
    if mode == "reset":
        count = """
        ++pc.baseline_shared_reset;
        ++pc.raw_dec_pointer;
        if (obj->header.obj_type == RZ_OBJECT) ++pc.ordinary_drop_shared;
        if (obj->header.obj_type == RZ_PARTIAL_APP) ++pc.pap_dec;""" if counted else ""
        s = m.once(s, RESET, """    if(obj->header.refcount > 1) {""" + count + """
        --obj->header.refcount;
        return NULL;
    }
""" + RESET)
    elif mode == "small-app":
        # Only saturated applications. Preserve the generic call and capture RC
        # order, the destination slot, and the ordinary consuming PAP decrement.
        fast = []
        for n in (0,1):
            fast.append(f"""        if (n == {n}) {{
""" + (f"            ++pc.baseline_app{n};\n" if counted else "") + (
    "            rz_box_t args[1] = {arg};\n" if n == 0 else
    "            rz_box_t args[2] = {ARGS_OF(fun)->args[0], arg};\n"
    "            rz_refcount_inc_box(args[0]);\n") + f"""            rz_refcount_dec(fun_obj);
#if RZ_HEAP_DESTINATION
            return rz_call_destination(function_ptr, {n+1}, args, dest);
#else
            return function_ptr({n+1}, args);
#endif
        }}
""")
        s = m.once(s, APP, APP.splitlines()[0]+"\n"+"".join(fast)+APP.splitlines()[1])
    p.write_text(s)

def clean(row):
    if isinstance(row, dict):
        return {k:clean(v) for k,v in row.items() if k not in COUNTERS}
    if isinstance(row,list):
        return [clean(v) for v in row]
    return row

def main():
    result = {"revision":m.run("git","rev-parse","HEAD").strip(),
              "compiler_sha256":m.sha(COMPILER),"cc":m.run("gcc","--version").splitlines()[0],
              "runtime_hashes":{p.name:m.sha(p) for p in sorted((ROOT/"src/runtime").glob("*.h"))},
              "cases":{},"generated":{}}
    asm = []
    with tempfile.TemporaryDirectory(prefix="rizzo-non-perceus-") as td:
        tmp = Path(td)
        for mode in MODES:
            path=tmp/("count-"+mode)
            m.runtime(path)
            patch(path,mode,True)
            path=tmp/("native-"+mode)
            shutil.copytree(ROOT/"src/runtime",path)
            patch(path,mode,False)
        for group in ("pure","reactive","ho"):
            g=tmp/group
            g.mkdir()
            reference=m.read_json(m.HERE/f"compiler-{group}-counts.json.gz")
            for name, source, count_driver, time_driver, includes, pinned, cases in m.prepare(group,g):
                d=g/(name+"-generated")
                d.mkdir()
                command=[COMPILER,"--reuse-mode","eager","--perceus","off","--typed-backend","off","--list-performance","off","--overwrite-stdpath",ROOT/"src/stdlib","--print-ast:rc",source,"-o",d/"model"]
                rc=m.run(*command,env={k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")})
                model=d/"model.c"
                assert m.sha(model)==reference["generated"][name]["off/off"]["c_sha256"]
                result["generated"][name]={"source_sha256":m.sha(source),"c_sha256":m.sha(model),"count_driver_sha256":m.sha(count_driver),"native_driver_sha256":m.sha(time_driver)}
                asm.append(f"=== {name} RC ===\n"+rc)
                asm.append(f"=== {name} generated C ===\n"+model.read_text())
                counted=d/"counted"
                counted.mkdir()
                m.instrument(model,counted/"model.c")
                configs=((0,"direct"),(0,"ho"),(4,"direct"),(4,"ho")) if group=="ho" else ((4,"off"),)
                result["cases"][name]={}
                for scheduler,dest in configs:
                    cfg=f"s{scheduler}-{dest}"
                    flags=["-std=c11",f"-DRZ_HEAP_SCHEDULER={scheduler}",f"-DRZ_HEAP_DESTINATION={int(dest!='off')}",f"-DRZ_HEAP_DESTINATION_HO={int(dest=='ho')}","-DRZ_HEAP_DEFER_BLOCKS=0","-DRZ_HEAP_STABLE_TAIL=0","-DRZ_HEAP_CHANNEL_HEADS=0"]
                    for mode in MODES:
                        exe=d/(cfg+"-"+mode)
                        cc=["gcc",*flags]
                        m.run(*cc,"-O2","-DDP_PROFILE","-DRZ_HEAP_STATS",*(["-DDH_COUNT"] if group=="ho" else []),"-I"+str(counted),"-I"+str(tmp/("count-"+mode)),"-I"+str(includes),count_driver,"-o",exe,"-lm")
                        # Native binary is compiled but NEVER executed.
                        native=d/(cfg+"-"+mode+"-native")
                        m.run(*cc,"-O3","-I"+str(d),"-I"+str(tmp/("native-"+mode)),"-I"+str(includes),time_driver,"-o",native,"-lm")
                        asm.append(f"=== {name} {cfg} {mode} native symbols ===\n"+m.run("nm","-S","--size-sort",native))
                        asm.append(f"=== {name} {cfg} {mode} native assembly ===\n"+m.run("objdump","-dwC","-Mintel",native))
                        for case,argv in cases.items():
                            casekey=cfg+"/"+case
                            row=json.loads(m.run(exe,*argv))
                            m.validate(row,group,argv,dest)
                            m.compare(row,reference["cases"][name][casekey]["off/off"])
                            rows=result["cases"][name].setdefault(casekey,{})
                            if mode!="base":
                                assert clean(row)==clean(rows["base"]), (name,casekey,mode)
                            else:
                                # Archived exact profile including all site counters.
                                old=reference["cases"][name][casekey]["off/off"]
                                for phase in (("setup","profile","teardown") if group=="pure" else ("setup","events","teardown")):
                                    a= row[phase] if group=="pure" else row[phase]["profile"]
                                    b= old[phase] if group=="pure" else old[phase]["profile"]
                                    assert clean(a)==b,(name,casekey,phase)
                            rows[mode]=row
                        print(name,cfg,mode,"passed",flush=True)
    with gzip.open(HERE/"non-perceus-counts.json.gz","wt") as f: json.dump(result,f,indent=2)
    with gzip.open(HERE/"non-perceus-code.txt.gz","wt") as f: f.write("\n".join(asm))
if __name__ == "__main__":
    main()

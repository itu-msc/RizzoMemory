#!/usr/bin/env python3
"""Check dashboard heap links, index edges and pending destinations before heap reset."""
import argparse
import concurrent.futures
import importlib.util
import itertools
import json
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile

sys.dont_write_bytecode=True
HERE=Path(__file__).resolve().parent
spec=importlib.util.spec_from_file_location("matrix",HERE/"native-matrix.py")
mat=importlib.util.module_from_spec(spec)
spec.loader.exec_module(mat)
v=mat.v
m=mat.m

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output",required=True,type=Path)
    p.add_argument("--jobs",type=int,default=2)
    a=p.parse_args()
    assert not a.output.exists()
    counts=m.read_json(HERE/"native-dashboard-counts.json.gz")
    result={"source_hashes":counts["hashes"],"script_sha256":v.file_sha(Path(__file__)),
            "compiler_sha256":v.file_sha(v.COMPILER),"commands":[],"rows":{}}
    assert result["compiler_sha256"]==counts["compiler_sha256"]
    def run(*args):
        cmd=list(map(str,args))
        result["commands"].append(shlex.join(cmd))
        r=subprocess.run(cmd,cwd=v.ROOT,env=v.ENV,capture_output=True,text=True)
        if r.returncode or r.stderr:
            raise RuntimeError(f"{cmd}: {r.returncode}\n{r.stdout}\n{r.stderr}")
        return r.stdout
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-auto-dashboard-cleanup-") as td:
        tmp=Path(td)
        name,source,driver,_,includes,_,cases=m.prepare("reactive",tmp)[0]
        result["original_driver_sha256"]=v.file_sha(driver)
        original=driver.read_text()
        marker='    require(rz_heap_size == 0, "application empty heap");'
        assert original.count(marker)==1
        driver.write_text(original.replace(marker, marker + '''
    require(rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head,
            "empty linked heap before reset");
    require(rz_heap_stats.live_edges == 0, "zero live index edges before reset");
#if RZ_HEAP_DESTINATION
    require(!rz_pending_destination && !rz_pending_destination_fn,
            "pending destination cleared before reset");
#endif'''))
        result["modified_driver_sha256"]=v.file_sha(driver)
        for perceus,mode in (("both-stores","off"),("both-stores","both")):
            key=perceus+"/"+mode
            d=tmp/mode
            d.mkdir()
            result.setdefault("generated",{})[key]={}
            run(v.COMPILER,"--reuse-mode","eager","--perceus",perceus,"--overwrite-stdpath",
                v.ROOT/"src/stdlib",source,"--list-performance",mode,"-o",d/"model")
            assert v.file_sha(d/"model.c")==counts["generated"][key]["c_sha256"]
            result["generated"][key]["c_sha256"]=v.file_sha(d/"model.c")
            def check(cfg):
                s,label,ho=cfg
                exe=d/f"s{s}-{label}"
                run("gcc","-O2","-std=c11","-DRZ_HEAP_STATS","-include",v.HEADER,
                    *v.defines(s,1,0,0,ho),"-I"+str(d),"-I"+str(v.RUNTIME),
                    "-I"+str(includes),driver,"-o",exe,"-lm")
                rows={}
                for case,argv in cases.items():
                    row=json.loads(run(exe,*argv))
                    m.compare(row,counts["rows"][f"{key}/s{s}/{label}/{case}"])
                    rows[f"{key}/s{s}/{label}/{case}"]={"digest":row["digest"],
                        "pre_reset_heap_links_edges_and_pending_destination":"passed"}
                return rows
            jobs=[(s,label,ho) for s in range(5) for label,ho in (("auto",None),("off",0),("equivalent",int(s==4)))]
            with concurrent.futures.ThreadPoolExecutor(a.jobs) as pool:
                for out in pool.map(check,jobs):
                    result["rows"].update(out)
                    print(next(iter(out)),"PASS",flush=True)
    a.output.write_text(json.dumps(result,indent=2)+"\n")
if __name__=="__main__":main()

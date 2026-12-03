#!/usr/bin/env python3
"""Targeted paired follow-up using the already verified compiled binaries."""
import argparse
import json
from pathlib import Path
import statistics
import subprocess
import os
import runner as r

p = argparse.ArgumentParser(description=__doc__)
p.add_argument("--work", type=Path, required=True)
p.add_argument("--output", type=Path, required=True)
p.add_argument("--wasm", action="store_true")
p.add_argument("--cpu", type=int, default=4)
p.add_argument("--pairs", type=int, default=12)
a=p.parse_args()
assert not a.output.exists() and a.cpu in os.sched_getaffinity(0) and a.pairs >= 2 and a.pairs % 2 == 0
work=a.work.resolve()
manifest=r.read(work/"manifest.json")
assert manifest["target"] == ("wasm" if a.wasm else "native")
result={"target":manifest["target"],"manifest_sha256":r.sha(work/"manifest.json"),"cpu":a.cpu,"pairs":a.pairs,"rows":{},"counts":{}}
def run(v,case,args,count):
    binary=work/(v+"-app-"+("counted" if count else "plain")+(".cjs" if a.wasm else ""))
    assert r.sha(binary)==manifest["binaries"][str(binary)]
    if a.wasm: assert r.sha(binary.with_suffix(".wasm"))==manifest["binaries"][str(binary.with_suffix(".wasm"))]
    return json.loads(subprocess.check_output(["taskset","-c",str(a.cpu),*(["node"] if a.wasm else []),str(binary),*map(str,args)],text=True))
for case in ("list-unique","list-shared","list-heavy","dashboard-sparse","dashboard-dense","sheet-sparse","sheet-dense"):
    args=list(r.CASES[case])
    long=case in ("list-unique","list-shared")
    if long: args[-1]=4096
    pairs=[("published-scan","candidate-off"),("published-ready","candidate-off")]
    if long:
        pairs += [("combined-off","candidate-off"),("combined-stores","candidate-stores"),("candidate-off","candidate-stores")]
    elif a.wasm and case in ("sheet-sparse","dashboard-sparse"):
        pairs += [("combined-off","candidate-off"),("combined-stores","candidate-stores")]
    refs={}
    for v in dict.fromkeys(x for pair in pairs for x in pair):
        x=run(v,case,args,True); y=run(v,case,args,False)
        delta=r.validate(x,y,manifest["variants"][v]["configuration"])
        if refs: r.same(x,next(iter(refs.values()))["counted"])
        refs[v]={"counted":x,"event_delta":delta}
    result["counts"][case]={"args":args,"rows":refs}
    result["rows"][case]={}
    for left,right in pairs:
        samples={left:[],right:[]};orders=[]
        for i in range(a.pairs):
            order=[left,right] if i%2==0 else [right,left];orders.append(order)
            for v in order:
                row=run(v,case,args,False);r.same(row,refs[v]["counted"])
                assert row["configuration"]==manifest["variants"][v]["configuration"] and row["step_ns"]>0
                samples[v].append({"step_ns":row["step_ns"],"event_ns":row.get("event_ns")})
        ratios=[r0["step_ns"]/l0["step_ns"] for l0,r0 in zip(samples[left],samples[right])]
        result["rows"][case][left+"="+right]={"orders":orders,"samples":samples,"ratios":ratios,"median_ratio":statistics.median(ratios)}
        print(case,left,right,statistics.median(ratios),flush=True)
r.save(a.output,result)

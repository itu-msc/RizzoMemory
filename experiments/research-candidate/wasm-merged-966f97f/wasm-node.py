#!/usr/bin/env python3
"""Count actual compiled Wasm; run list and scheduler oracles, with no timings."""
import hashlib, importlib.util, itertools, json, os, pathlib, shlex, subprocess, tempfile, gzip, sys
P=pathlib.Path
HERE=P(__file__).resolve().parent
ROOT=HERE.parents[2]
PINS=P(os.environ.get("PINS", P("/tmp/rizzo-research-candidate-build.latest").read_text().strip()))
ARCH=PINS/"966f97f"
COMPILER=ARCH/"_build/default/src/bin/main.exe"
RUNTIME=ARCH/"src/runtime"
HEADER=HERE.parents[1]/"ho-auto-policy/ho-auto.h"
def load(path):
    spec=importlib.util.spec_from_file_location(path.stem,path)
    module=importlib.util.module_from_spec(spec); spec.loader.exec_module(module); return module
sys.dont_write_bytecode=True
ho=load(ARCH/"experiments/destination-higher-order/run.py")
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
env={k:v for k,v in os.environ.items() if not k.startswith("RIZZO_") and k!="EMCC_CFLAGS"}
configs={"default":("eager","off","off","off"),"hybrid":("hybrid","off","off","both"),"all":("hybrid","both-stores","int","both")}
manifest=json.loads((PINS/"build-reference.json").read_text())
assert sha(COMPILER)==manifest["references"]["966f97f"]["compiler_sha256"]
out={"revision":manifest["references"]["966f97f"]["commit"],"compiler_sha256":sha(COMPILER),"header_sha256":sha(HEADER),"headers":{p.name:sha(p) for p in sorted(RUNTIME.glob("*.h"))},"commands":[],"ho":{},"list":{},"scheduler":{}}
log=HERE/"wasm-node.log"
log.write_text("")
def run(*cmd):
    cmd=list(map(str,cmd)); out["commands"].append(shlex.join(cmd))
    with log.open("a") as f:
        f.write("$ "+shlex.join(cmd)+"\n"); f.flush()
        p=subprocess.run(cmd,cwd=ARCH,env=env,text=True,stdout=subprocess.PIPE,stderr=f)
        if p.returncode:
            f.write(p.stdout); raise RuntimeError(f"exit {p.returncode}: {shlex.join(cmd)}")
    return p.stdout
def gen(d, source, config, stem="model"):
    d.mkdir(parents=True,exist_ok=True)
    flags=list(itertools.chain.from_iterable(zip(("--reuse-mode","--perceus","--typed-backend","--list-performance"),configs[config])))
    run(COMPILER,"--overwrite-stdpath",ARCH/"src/stdlib",*flags,"-o",d/stem,source)
    return d/(stem+".c")
def flags(mode, scheduler=4):
    options=[f"-DRZ_HEAP_SCHEDULER={scheduler}",f"-DRZ_HEAP_DESTINATION={int(scheduler==4)}",f"-DRZ_HEAP_DEFER_BLOCKS={int(scheduler==4)}",f"-DRZ_HEAP_STABLE_TAIL={2 if scheduler==4 else 0}","-DRZ_HEAP_CHANNEL_HEADS=0","-include",HEADER]
    if mode!="auto": options += [f"-DRZ_HEAP_DESTINATION_HO={mode}"]
    return options
def build(d, name, host, mode, *extra, scheduler=4):
    binary=d/(name+".cjs")
    run("emcc","-O2","-std=gnu11",*flags(mode,scheduler),"-DRZ_HEAP_STATS",*extra,"-I"+str(d),"-I"+str(RUNTIME),host,"-sENVIRONMENT=node","-sEXIT_RUNTIME=1","-sSTACK_SIZE=1048576","-sALLOW_MEMORY_GROWTH=1","-o",binary)
    return binary
def save():
    with gzip.open(HERE/"wasm-node-results.json.gz","wt") as f: json.dump(out,f,indent=2)
out["emcc"]=run("emcc","--version")
out["node"]=run("node","--version").strip()
try:
    with tempfile.TemporaryDirectory(prefix="rizzo-merged-node-",dir="/tmp") as tmp:
        tmp=P(tmp)
        fixture=ARCH/"experiments/destination-higher-order"
        cases={**ho.CASES,"controls":["controls"]}
        refs=json.loads((fixture/"counts.json").read_text())["results"]
        for config in configs:
            d=tmp/config/"ho"
            source=gen(d,fixture/"model.rizz",config)
            row={"generated_sha256":sha(source),"adapters":source.read_text().count("RZ_DESTINATION_HO_ADAPTERS"),"variants":{}}
            assert row["adapters"]>0
            out["ho"][config]=row
            for mode in ("auto","0","1"):
                binary=build(d,mode,fixture/"host.c",mode,"-DDH_COUNT")
                variant={"wasm_sha256":sha(binary.with_suffix(".wasm")),"cases":{}}
                row["variants"][mode]=variant
                for case, args in cases.items():
                    result=json.loads(run("node",binary,*args))
                    ho.verify(result,args,"direct" if mode=="0" else "ho")
                    ho.compare(result,refs[f"s4-{case}"]["direct"])
                    if mode!="auto": ho.compare(result,row["variants"]["auto"]["cases"][case])
                    variant["cases"][case]=result
                print("PASS HO",config,mode,flush=True)
            assert row["variants"]["auto"]==row["variants"]["1"]
            save()
            fixture_list=ARCH/"experiments/list-performance"
            d=tmp/config/"list"
            source=gen(d,fixture_list/"compiler-regression.rizz",config)
            row={"generated_sha256":sha(source),"variants":{}}
            out["list"][config]=row
            for mode in ("auto","0"):
                binary=build(d,mode,fixture_list/"compiler-regression.c",mode)
                result=run("node",binary).strip()
                assert result.startswith("PASS:"),result
                row["variants"][mode]={"wasm_sha256":sha(binary.with_suffix(".wasm")),"stdout":result}
                print("PASS list",config,mode,flush=True)
            save()
            d=tmp/config/"scheduler"
            gen(d,ARCH/"src/test/scheduler_model.rizz",config,"scheduler_model")
            gen(d,ARCH/"experiments/destination-passing/destination-test.rizz",config,"destination-test-generated")
            row={"generated_sha256":{p.name:sha(p) for p in d.glob("*.c")},"variants":{}}
            out["scheduler"][config]=row
            traces={}
            expected_effect="\x1b[2;589008H\x1b[7;977905H\x1b[7;316867H\x1b[8;306759H\x1b[8;125761H\n"
            for mode,scheduler in (("auto",0),("auto",4),("0",4)):
                label=f"s{scheduler}-{mode}"
                binary=build(d,label,ARCH/"src/test/scheduler_native.c",mode,scheduler=scheduler)
                actual=run("node",binary,"--configuration").strip()
                assert actual==("0 0 0 0 0" if scheduler==0 else "4 1 1 2 0"),actual
                v={"wasm_sha256":sha(binary.with_suffix(".wasm")),"configuration":actual,"traces":{}}
                row["variants"][label]=v
                for seed in ("deterministic","1","2654435769","3735928559"):
                    args=[] if seed=="deterministic" else [seed,20000]
                    result=run("node",binary,*args)
                    if scheduler==0: traces[seed]=result
                    else: assert traces[seed]==result,(config,label,seed)
                    v["traces"][seed]=hashlib.sha256(result.encode()).hexdigest()
                destination=build(d,"destination-"+label,ARCH/"experiments/destination-passing/destination-test.c",mode,scheduler=scheduler)
                assert run("node",destination,"--configuration").strip()==actual
                effect=run("node",destination)
                assert effect==expected_effect,repr(effect)
                v["effect_sha256"]=hashlib.sha256(effect.encode()).hexdigest()
                print("PASS differential",config,label,flush=True)
            save()
finally:
    assert sha(COMPILER)==out["compiler_sha256"]
    save()

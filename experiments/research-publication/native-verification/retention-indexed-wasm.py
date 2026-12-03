#!/usr/bin/env python3
"""Check the indexed typed-Int retention fixture in representative Node Wasm rows."""
import gzip, hashlib, json, os, subprocess
from pathlib import Path
HERE = Path(__file__).resolve().parent
root = Path((HERE/"scratch-path.txt").read_text().strip())/"07cd286"
scratch=root/"indexed-retention"
model=scratch/"model.c"
driver=HERE/"indexed-driver.c"
expected=(HERE/"tail-replacement/oracle.txt").read_bytes()+b"replacement hits=38\n"
def sha(b): return hashlib.sha256(b).hexdigest()
def digest(p): return sha(p.read_bytes())
report={"model_sha256":digest(model),"driver_sha256":digest(driver),"commands":[],"rows":[]}
env={k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
assert gzip.decompress((HERE/"indexed-model.c.gz").read_bytes())==model.read_bytes()
def run(argv):
    argv=list(map(str,argv))
    p=subprocess.run(argv,cwd=root,env=env,capture_output=True)
    report["commands"].append(dict(argv=argv,exit=p.returncode,stdout=p.stdout.decode(),stderr=p.stderr.decode()))
    assert p.returncode==0 and not p.stderr,(argv,p.returncode,p.stderr.decode())
    return p.stdout
try:
    report["toolchain"]={e:run([e,"--version"]).decode().splitlines()[0] for e in ("emcc","node")}
    for sched,ho in ((0,"auto"),(1,"0"),(2,"1"),(3,"auto"),(3,"0"),(3,"1"),(4,"auto")):
        label=f"wasm-s{sched}-ho{ho}"
        flags=["-DRZ_HEAP_STATS","-DTEST_SCALAR=1",f"-DRZ_HEAP_SCHEDULER={sched}","-DRZ_HEAP_DESTINATION=1",f"-DRZ_HEAP_DEFER_BLOCKS={int(sched==4)}",f"-DRZ_HEAP_STABLE_TAIL={2 if sched==4 else 0}","-DRZ_HEAP_DELAY_FUSION=1","-DRZ_HEAP_TAIL_REPLACEMENT=1"]
        flags += ["-include",root/"experiments/ho-auto-policy/ho-auto.h"] if ho=="auto" else [f"-DRZ_HEAP_DESTINATION_HO={ho}"]
        binary=scratch/(label+".js")
        run(["emcc","-O1","-g","-sASSERTIONS=1","-sEXIT_RUNTIME=1","-sENVIRONMENT=node",*flags,f"-I{root/'src/runtime'}",f"-I{scratch}",driver,"-o",binary])
        actual=run(["node",binary])
        assert actual==expected,label
        report["rows"].append(dict(label=label,scheduler=sched,ho=ho,fusion=1,tail=1,typed="int",replacement_hits=38,output_sha256=sha(actual),artifacts={p.name:digest(p) for p in (binary,binary.with_suffix(".wasm"))}))
        print("PASS",label,flush=True)
    report["status"]="PASS"
finally:
    (HERE/"indexed-retention-wasm.json.gz").write_bytes(gzip.compress(json.dumps(report,indent=2).encode(),mtime=0))

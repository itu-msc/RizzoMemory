#!/usr/bin/env python3
"""Compare actual baseline and candidate compilers with inactive tail metadata."""
import hashlib, itertools, json, pathlib, re, subprocess, sys, os, difflib

root = pathlib.Path(sys.argv[1]).resolve()
emcc = '/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc'
env = {k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
report = {"commands": [], "compiler_off": [], "preprocess": []}
def sha(b): return hashlib.sha256(b).hexdigest()
def run(side, argv):
    p = subprocess.run(argv, cwd=root/side, env=env, capture_output=True)
    report["commands"].append({"side":side,"argv":argv,"exit":p.returncode,"stderr":p.stderr.decode(errors="replace"),"stdout_sha":sha(p.stdout)})
    if p.returncode != 0: raise RuntimeError((side,argv,p.stderr.decode()))
    return p.stdout
def generate(side, fixture, scalar, extra):
    (root/side/"out").mkdir(exist_ok=True)
    run(side, ["_build/default/src/bin/main.exe","--scalar-continuations",scalar,*extra,fixture,"-o","out/model"])
    return (root/side/"out/model.c").read_bytes()
def normalize(b):
    # Only ignore line numbers in assertion and generated error-report calls.
    b = re.sub(rb'(__assert_fail\s*\("[^"\n]*",\s*"[^"\n]*",\s*)\d+', rb'\g<1>LINE', b)
    b = re.sub(rb'(fprintf\((?:stderr|\(stderr\)), "Rizzo Runtime error at \(%s, %d\): unexpected tag %d", "[^"\n]*",\s*)\d+',rb'\g<1>LINE',b)
    return b
try:
    fixtures = ["web/spreadsheet.rizz","web/todo.rizz","examples/simple.rizz","examples/reuse.rizz","src/test/scheduler_model.rizz","experiments/destination-passing/destination-test.rizz","tail-model.rizz"]
    for fixture in fixtures:
        for listperf,typed in itertools.product(("off","both"),("off","int")):
            flags=["--list-performance",listperf,"--typed-backend",typed]
            a=generate("old",fixture,"off",flags); b=generate("new",fixture,"off",flags)
            report["compiler_off"].append(dict(fixture=fixture,listperf=listperf,typed=typed,old=sha(a),new=sha(b),identical=a==b))
            assert a==b, (fixture,flags)
    print("Scalar off identical C:",len(report["compiler_off"]),flush=True)
    for fixture in ["web/spreadsheet.rizz","tail-model.rizz"]:
        for side in ["old","new"]:
            b=generate(side,fixture,"int",["--reuse-mode","hybrid","--perceus","off","--list-performance","both"])
            assert (b"RZ_TAIL_REPLACEMENT_METADATA" in b)==(side=="new"),(side,fixture)
            (root/f"{side}-{pathlib.Path(fixture).stem}-int.c").write_bytes(b)
        for cc in ["gcc",emcc]:
            for scheduler,ho,fusion in itertools.product(range(5),("0","1","auto"),range(2)):
                for dest,tail in [(1,None),(1,0),(0,1)]:
                    # Every destination-disabled case also enables the tail flag to
                    # establish that destination remains a hard requirement.
                    flags=["-E","-P","-Werror=undef","-DRZ_HEAP_STATS",
                           f"-DRZ_HEAP_DESTINATION={dest}",f"-DRZ_HEAP_SCHEDULER={scheduler}",
                           f"-DRZ_HEAP_DELAY_FUSION={fusion}","-I","src/runtime"]
                    if ho=="auto": flags+=["-include","experiments/ho-auto-policy/ho-auto.h"]
                    else: flags += [f"-DRZ_HEAP_DESTINATION_HO={ho}"]
                    # Baseline never receives a new runtime switch.
                    a=run("old",[cc,*flags,"out/model.c"])
                    b=run("new",[cc,*flags,*([f"-DRZ_HEAP_TAIL_REPLACEMENT={tail}"] if tail is not None else []),"out/model.c"])
                    na,nb=normalize(a),normalize(b)
                    item=dict(fixture=fixture,cc=cc,scheduler=scheduler,ho=ho,fusion=fusion,destination=dest,tail=tail,old=sha(a),new=sha(b),old_normalized=sha(na),new_normalized=sha(nb),identical=na==nb)
                    report["preprocess"].append(item)
                    if na!=nb:
                        (root/"preprocess.diff").write_text("".join(difflib.unified_diff(na.decode().splitlines(True),nb.decode().splitlines(True))))
                        raise AssertionError(item)
            print("Preprocess passed:",fixture,cc,flush=True)
finally:
    (root/"compare.json").write_text(json.dumps(report,indent=2))

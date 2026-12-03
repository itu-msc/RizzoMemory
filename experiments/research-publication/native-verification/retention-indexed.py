#!/usr/bin/env python3
"""Exercise certified same-tail retention under every scheduler with typed Int."""
import gzip, hashlib, importlib.util, itertools, json, os, re, subprocess
from pathlib import Path
HERE = Path(__file__).resolve().parent
root = Path((HERE/"scratch-path.txt").read_text().strip())/"07cd286"
original = root/"experiments/tail-replacement/regression"
pin = root/"_build/default/src/bin/main.exe"
scratch = root/"indexed-retention"
scratch.mkdir()
spec = importlib.util.spec_from_file_location("tail_oracle", original/"run.py")
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)
def sha(b): return hashlib.sha256(b).hexdigest()
def digest(p): return sha(p.read_bytes())
expected = module.oracle()
report = {"compiler_sha256": digest(pin), "heap_sha256": digest(root/"src/runtime/heap.h"), "model_sha256": digest(original/"model.rizz"), "original_driver_sha256": digest(original/"driver.c"), "oracle_sha256": sha(expected.encode()), "commands": [], "rows": []}
env = {k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
env.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
def run(argv):
    argv = list(map(str,argv))
    p = subprocess.run(argv,cwd=root,env=env,capture_output=True,text=True)
    report["commands"].append(dict(argv=argv,exit=p.returncode,stdout=p.stdout,stderr=p.stderr))
    assert p.returncode == 0 and not p.stderr,(argv,p.returncode,p.stdout,p.stderr)
    return p.stdout
try:
    # Extend the original driver's indexed bookkeeping assertions to modes 1-3.
    # Keep all original scenarios and all scheduler 4 block checks.
    driver = original.joinpath("driver.c").read_text()
    driver = driver.replace("assert(p->block->signals[p->block_slot-1] == p);\n#endif", "assert(p->block->signals[p->block_slot-1] == p);\n#elif RZ_HEAP_SCHEDULER != 0\n        assert(!p->queue_pos);\n        if (prev != &rz_heap_head) assert(prev->order < p->order);\n#endif")
    driver = driver.replace("#if RZ_HEAP_SCHEDULER == 4\n    assert(rz_heap_index_available && !rz_heap_transitioning);", "#if RZ_HEAP_SCHEDULER != 0\n    assert(rz_heap_index_available && !rz_heap_using_candidates);\n#if RZ_HEAP_SCHEDULER >= 3\n    assert(!rz_heap_transitioning);\n#endif\n#if RZ_HEAP_SCHEDULER != 4\n    assert(rz_heap_queue_size == 0);\n#endif")
    driver = driver.replace("#if RZ_HEAP_SCHEDULER == 4\n    unsigned sources", "#if RZ_HEAP_SCHEDULER != 0\n    unsigned sources")
    (HERE/"indexed-driver.c").write_text(driver)
    report["indexed_driver_sha256"]=digest(HERE/"indexed-driver.c")
    run([pin,"--overwrite-stdpath",root/"src/stdlib","--reuse-mode","hybrid","--perceus","off","--list-performance","both","--typed-backend","int","--scalar-continuations","int",original/"model.rizz","-o",scratch/"model"])
    model = scratch/"model.c"
    source = model.read_text()
    assert "rz_raw_rizz_tr_add" in source
    mappings = re.findall(r"if \(fn == (\w+)\) return (\w+);", source.split("static rz_fun *rz_tail_replacement_formula")[1].split("}")[0])
    assert mappings == [("rizz_map_SCALAR_CONTINUATION_THUNK0", "rizz_tr_add")]
    assert "return fn == rizz_tr_apply;" in source
    report["generated_c_sha256"] = digest(model)
    report["replacement_mappings"] = mappings
    (HERE/"indexed-model.c.gz").write_bytes(gzip.compress(model.read_bytes(),mtime=0))
    # HO off/on/auto with fusion on for every scheduler, and one fusion-off
    # control per scheduler. All rows have scalar/typed Int and retention active.
    for sched, ho, fusion in [(s,h,1) for s,h in itertools.product(range(5),("0","1","auto"))] + [(s,"auto",0) for s in range(5)]:
        label=f"s{sched}-ho{ho}-f{fusion}"
        flags=["-DRZ_HEAP_STATS","-DTEST_SCALAR=1",f"-DRZ_HEAP_SCHEDULER={sched}","-DRZ_HEAP_DESTINATION=1",f"-DRZ_HEAP_DEFER_BLOCKS={int(sched==4)}",f"-DRZ_HEAP_STABLE_TAIL={2 if sched==4 else 0}",f"-DRZ_HEAP_DELAY_FUSION={fusion}","-DRZ_HEAP_TAIL_REPLACEMENT=1"]
        flags += ["-include",root/"experiments/ho-auto-policy/ho-auto.h"] if ho=="auto" else [f"-DRZ_HEAP_DESTINATION_HO={ho}"]
        binary=scratch/label
        run(["gcc","-std=gnu11","-O0","-g","-fsanitize=address,undefined","-fno-sanitize-recover=all","-fno-omit-frame-pointer","-fno-pie","-no-pie",*flags,f"-I{root/'src/runtime'}",f"-I{scratch}",HERE/"indexed-driver.c","-o",binary,"-lm"])
        out=run([binary])
        assert out == expected+"replacement hits=38\n",label
        report["rows"].append(dict(label=label,scheduler=sched,ho=ho,fusion=fusion,tail=1,typed="int",replacement_hits=38,output_sha256=sha(expected.encode()),artifact_sha256=digest(binary)))
        print("PASS",label,flush=True)
    report["status"]="PASS"
finally:
    (HERE/"indexed-retention.json.gz").write_bytes(gzip.compress(json.dumps(report,indent=2).encode(),mtime=0))

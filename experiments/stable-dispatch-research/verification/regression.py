#!/usr/bin/env python3
"""Focused independent native and Node regression using pinned historical fixtures."""
import argparse
import gzip
import hashlib
import importlib.util
import itertools
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
sys.dont_write_bytecode = True
from merger import combined

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
PRIOR = ROOT / "experiments/tail-replacement/regression"
B = ROOT / "experiments/tail-retention-overhead"
FEAS = HERE.parent / "feasibility"
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
spec = importlib.util.spec_from_file_location("historical", PRIOR / "run.py")
historical = importlib.util.module_from_spec(spec)
spec.loader.exec_module(historical)

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, required=True)
    p.add_argument("--scratch", type=Path, required=True)
    p.add_argument("--evidence", type=Path, required=True)
    args = p.parse_args()
    compiler = args.compiler.resolve()
    scratch = args.scratch.resolve()
    evidence = args.evidence.resolve()
    evidence.mkdir()
    report = {"commands": [], "rows": [], "hashes": {}}
    env = {k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
    env.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
    report["environment"] = {k:env[k] for k in ("ASAN_OPTIONS", "UBSAN_OPTIONS")}
    def run(argv):
        argv = list(map(str, argv))
        proc = subprocess.run(argv, cwd=ROOT, env=env, text=True, capture_output=True)
        report["commands"].append(dict(argv=argv, exit=proc.returncode, stdout=proc.stdout, stderr=proc.stderr))
        if proc.returncode or proc.stderr:
            raise RuntimeError(f"{argv}: {proc.returncode}\n{proc.stdout}{proc.stderr}")
        return proc.stdout
    try:
        assert sha(compiler) == historical.PIN
        assert sha(ROOT / "src/runtime/heap.h") == historical.HEAP_PIN
        expected = historical.oracle()
        assert expected.encode() == (PRIOR / "evidence/oracle.txt").read_bytes()
        (evidence / "oracle.txt").write_text(expected)
        old = json.loads(gzip.decompress((B / "verification/regression-evidence/report.json.gz").read_bytes()))
        oldrows = {r["label"]:r for r in old["rows"]}
        for f in (PRIOR/"driver.c", PRIOR/"model.rizz", PRIOR/"run.py", B/"verification/regression.py", FEAS/"direct-runtime.patch", B/"feasibility/b-runtime.patch", compiler):
            report["hashes"][str(f)] = sha(f)
        report["toolchain"] = {name:run([name,"--version"]).splitlines()[0] for name in ("gcc","emcc","node")}
        with tempfile.TemporaryDirectory(prefix="rizzo-direct-regression-") as td:
            tmp = Path(td)
            stdlib = tmp / "stdlib"
            shutil.copytree(ROOT / "src/stdlib", stdlib)
            for variant in ("b", "direct"):
                runtime = tmp / variant
                shutil.copytree(ROOT / "src/runtime", runtime)
                heap = runtime / "heap.h"
                run(["patch", heap, B/"feasibility/b-runtime.patch"])
                if variant == "direct":
                    run(["patch", heap, FEAS/"direct-runtime.patch"])
                assert heap.read_bytes() == (scratch/f"ready-f1-{variant}/src/runtime/heap.h").read_bytes()
                (evidence / f"heap-{variant}.h.gz").write_bytes(gzip.compress(heap.read_bytes(),mtime=0))
            for mode in ("off","int"):
                folder = tmp / mode
                folder.mkdir()
                fixture = folder / "model.rizz"
                shutil.copy2(PRIOR/"model.rizz", fixture)
                run([compiler,"--overwrite-stdpath",stdlib,"--reuse-mode","hybrid","--perceus","off","--list-performance","both","--typed-backend","off","--scalar-continuations",mode,fixture,"-o",folder/"model"])
                gen = folder/"model.c"
                assert gen.read_bytes() == gzip.decompress((PRIOR/"evidence"/f"{mode}.c.gz").read_bytes())
                generated, _, _ = combined(gen.read_text())
                gen.write_text(generated)
                assert gen.read_bytes() == gzip.decompress((B/"verification/regression-evidence"/f"{mode}-b.c.gz").read_bytes())
                (evidence/f"{mode}-b.c.gz").write_bytes(gzip.compress(gen.read_bytes(),mtime=0))
                # Full active path on all five schedulers. Include exact historical inactive
                # controls on 0/4 for each independent compile-time gate.
                configs = [(s,1,1,1) for s in range(5)] if mode=="int" else []
                configs += [(s,d,f,t) for s in (0,4) for d,f,t in ([(1,1,1)] if mode=="off" else [(0,1,1),(1,0,1),(1,1,0)])]
                for (sched,dest,fusion,tail), platform in itertools.product(configs,("native","wasm")):
                    label = f"{mode}-{platform}-s{sched}-d{dest}-f{fusion}-t{tail}"
                    outputs = {}
                    for variant in ("b","direct"):
                        driver = PRIOR/"driver.c"
                        # Historical assertions only cover scan and ready4. Extend the
                        # identical invariant assertions to indexed schedulers, leaving
                        # every fixture, event and expected value unchanged.
                        if sched in (1,2,3):
                            source = driver.read_text()
                            source = source.replace("#if RZ_HEAP_SCHEDULER == 4\n    assert(rz_heap_index_available && !rz_heap_transitioning);", "#if RZ_HEAP_SCHEDULER != 0\n#if RZ_HEAP_SCHEDULER >= 3\n    assert(!rz_heap_transitioning);\n#endif\n    assert(rz_heap_index_available);")
                            source = source.replace("#if RZ_HEAP_SCHEDULER == 4\n    unsigned sources", "#if RZ_HEAP_SCHEDULER != 0\n    unsigned sources")
                            driver = folder/"indexed-driver.c"
                            driver.write_text(source)
                            (evidence/"indexed-driver.c").write_text(source)
                        flags = ["-DRZ_HEAP_STATS", f"-DTEST_SCALAR={int(mode=='int')}", f"-DRZ_HEAP_SCHEDULER={sched}",f"-DRZ_HEAP_DESTINATION={dest}",f"-DRZ_HEAP_DEFER_BLOCKS={int(sched==4)}",f"-DRZ_HEAP_STABLE_TAIL={2 if sched>=3 else 0}","-DRZ_HEAP_CHANNEL_HEADS=0",f"-DRZ_HEAP_DELAY_FUSION={fusion}",f"-DRZ_HEAP_TAIL_REPLACEMENT={tail}","-include",ROOT/"experiments/ho-auto-policy/ho-auto.h",f"-I{tmp/variant}",f"-I{folder}",driver]
                        binary = folder/(label+"-"+variant+(".js" if platform=="wasm" else ""))
                        if platform=="native":
                            run(["gcc","-std=gnu11","-O0","-g","-fsanitize=address,undefined","-fno-sanitize-recover=all","-fno-omit-frame-pointer","-fno-pie","-no-pie",*flags,"-o",binary,"-lm"])
                            stdout=run([binary])
                            files=[binary]
                        else:
                            run(["emcc","-O1","-g","-sASSERTIONS=1","-sEXIT_RUNTIME=1","-sENVIRONMENT=node",*flags,"-o",binary])
                            stdout=run(["node",binary])
                            files=[binary,binary.with_suffix(".wasm")]
                        hits=38 if mode=="int" and dest and tail else 0
                        assert stdout==expected+f"replacement hits={hits}\n",label
                        if label in oldrows:
                            assert oldrows[label]["replacement_hits"]==hits
                            assert oldrows[label]["output_sha256"]==hashlib.sha256(expected.encode()).hexdigest()
                        outputs[variant]=stdout
                        report["rows"].append(dict(label=label,variant=variant,platform=platform,scheduler=sched,replacement_hits=hits,stdout_sha256=hashlib.sha256(stdout.encode()).hexdigest(),artifacts={f.name:sha(f) for f in files}))
                        print("PASS",label,variant,flush=True)
                    assert outputs["b"]==outputs["direct"]
            patched, _, _ = combined((Path("/tmp/rizzo-tail-overhead.agnsXw/ready-f1-t1/web/.build/spreadsheet.c")).read_text())
            assert patched.encode()==(scratch/"ready-f1-b/web/.build/spreadsheet.c").read_bytes()
        report["status"]="PASS"
    finally:
        (evidence/"report.json.gz").write_bytes(gzip.compress(json.dumps(report,indent=2).encode(),mtime=0))

if __name__ == "__main__":
    main()

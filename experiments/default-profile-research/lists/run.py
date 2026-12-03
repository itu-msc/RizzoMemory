#!/usr/bin/env python3
"""Prepare exact local pure-list controls, or time already verified production artifacts."""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import shutil
import statistics
import subprocess
import tarfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
PIN = Path("/tmp/rizzo-publication-native.Nkqt9s/07cd286")
COMPILER = PIN / "_build/default/src/bin/main.exe"
COMPILER_SHA = "2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb"
REV = "07cd28629c216d8244e5d52abdb98ba15a521766"
MODES = {"scan-base": (0, 0), "ready-base": (4, 0), "scan-dense": (0, 1), "ready-dense": (4, 1)}
TARGETS = ("native", "wasm")
KINDS = ("production", "counted", "sanitized")
CASES = [(*p, 64) for p in itertools.product(("append", "reverse", "map-int", "map"), ("unique", "shared"))]
CASES += [("append", "shared", 1024), ("reverse", "unique", 1024),
          ("map-int", "unique", 1024), ("map", "shared", 1024)]
COMMON = ["-std=c11", "-DRZ_HEAP_DESTINATION=1", "-DRZ_HEAP_DEFER_BLOCKS=1",
          "-DRZ_HEAP_STABLE_TAIL=2", "-DRZ_HEAP_CHANNEL_HEADS=0"]
WASM = ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sSTACK_SIZE=1048576",
        "-sALLOW_MEMORY_GROWTH=1"]
ENV = {k:v for k,v in os.environ.items() if not k.startswith(("RIZZO_", "RZ_HEAP_")) and k not in ("EMCC_CFLAGS", "CC", "CFLAGS")}
ENV.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def dump(path, obj):
    with path.open("x") as f:
        json.dump(obj, f, indent=2)
        f.write("\n")

def run(*cmd, **kwargs):
    return subprocess.check_output([str(x) for x in cmd], env=ENV, text=True, **kwargs)

def case_name(case):
    return "-".join(map(str, case))

def dimensions(case):
    n = case[2]
    return (2**21 // n, 16384 // n)  # work per sample and live batch, in input nodes

def oracle(case):
    kind, sharing, n = case
    digest = 14695981039346656037
    def mix(v):
        nonlocal digest
        digest = ((digest ^ v) * 1099511628211) % 2**64
    def check(start, size, reverse=False, mapped=False):
        for i in range(size):
            v = start + (size-1-i if reverse else i)
            if kind == "map-int":
                mix(v + mapped)
            else:
                for b in (f"s{v}" + ("!" if mapped else "")).encode():
                    mix(b)
                mix(0)
        mix(size)
    check(0, 2*n if kind == "append" else n, kind == "reverse", kind in ("map", "map-int"))
    if sharing == "shared":
        check(0, n)
    if kind == "append":
        check(n, n)
    return f"{digest:016x}"

def binary(d, mode, target, kind):
    return d / mode / target / (kind + (".js" if target == "wasm" else ""))

def execute(d, mode, target, kind, case, iterations, batch, cpu=None):
    cmd = [str(binary(d, mode, target, kind)), *map(str, (*case, iterations, batch))]
    if target == "wasm":
        cmd.insert(0, "node")
    if cpu is not None:
        cmd = ["taskset", "-c", str(cpu), *cmd]
    return cmd

def validate(row, case, iterations, timed=False):
    assert row["digest"] == oracle(case), (case, row)
    assert row["iterations"] == iterations
    assert row["heap_epoch"] == row["heap_signals"] == 0
    assert (row["transform_ns"] > 0) if timed else row["transform_ns"] == 0

def files(d):
    return {str(p.relative_to(d)): sha(p) for p in sorted(d.rglob("*")) if p.is_file()
            and p.name not in ("manifest.json", "verification.json")}

def prepare(d):
    assert sha(COMPILER) == COMPILER_SHA
    assert run("git", "-C", ROOT, "rev-parse", "07cd286").strip() == REV
    run("git", "-C", ROOT, "diff", "--exit-code", REV, "--", "src")
    d.mkdir()
    # Copy pinned runtime/stdlib and validate against the immutable Git tree.
    archive = subprocess.check_output(["git", "-C", str(ROOT), "archive", REV, "src/runtime", "src/stdlib"])
    import io
    with tarfile.open(fileobj=io.BytesIO(archive)) as t:
        t.extractall(d, filter="data")
    for p in (d/"src").rglob("*"):
        if p.is_file():
            assert sha(p) == sha(PIN / p.relative_to(d)), p
    shutil.copytree(d/"src/runtime", d/"count-runtime")
    for name in ("driver.c", "counting.h", "run.py"):
        shutil.copy2(HERE/name, d/name)
    with (d/"count-runtime/allocation.h").open("a") as f:
        f.write("\n" + (d/"counting.h").read_text())
    shutil.copy2(ROOT/"experiments/ho-auto-policy/ho-auto.h", d/"ho-auto.h")
    with tarfile.open(ROOT/"experiments/list-performance/baseline/linked-code.tar.gz") as t:
        (d/"model.rizz").write_bytes(t.extractfile("perceus-model.rizz").read())
    oracle_source = ROOT/"experiments/perceus/driver.c"
    (d/"pure_oracles.h").write_text(oracle_source.read_text().split("int main(", 1)[0])
    shutil.copy2(oracle_source, d/"original-oracle.c")
    shutil.copy2(ROOT/"experiments/perceus/timing_driver.c", d/"original-timing-driver.c")
    manifest = {
        "revision": REV, "branch_head":run("git", "-C", ROOT, "rev-parse", "HEAD").strip(),
        "compiler": str(COMPILER), "compiler_sha256": COMPILER_SHA,
        "toolchain": {tool:run(tool, "--version") for tool in ("gcc", "emcc", "node")},
        "commands": [], "macros": {}, "sizes": {}, "digests": {case_name(c):oracle(c) for c in CASES},
        "cases": [list(c) for c in CASES],
        "dimensions": {case_name(c):dimensions(c) for c in CASES},
    }
    def build(cmd, log, cwd=None):
        manifest["commands"].append({"argv": [str(x) for x in cmd], "cwd": str(cwd or ROOT)})
        with log.open("w") as f:
            subprocess.run([str(x) for x in cmd], cwd=cwd or ROOT, env=ENV,
                           stdout=f, stderr=subprocess.STDOUT, check=True)
    for dense in (0,1):
        gp = d / ("generated-dense" if dense else "generated-base")
        gp.mkdir()
        cmd = [COMPILER, "--overwrite-stdpath", d/"src/stdlib", "--reuse-mode", "hybrid",
               "--perceus", "off", "--list-performance", "both", "--typed-backend", "off",
               "--scalar-continuations", "int" if dense else "off", "-o", gp/"model", d/"model.rizz"]
        build(cmd,gp/"generate.log", PIN)
        (gp/"model").unlink()  # CLI invokes C compiler; only emitted C is a benchmark input.
    for mode, (sched, dense) in MODES.items():
        md = d/mode
        md.mkdir()
        shutil.copy2(d/("generated-dense" if dense else "generated-base")/"model.c", md/"model.c")
        flags = COMMON + [f"-DRZ_HEAP_SCHEDULER={sched}", f"-DRZ_HEAP_DELAY_FUSION={dense}",
                          f"-DRZ_HEAP_TAIL_REPLACEMENT={dense}", "-include", str(d/"ho-auto.h")]
        for target in TARGETS:
            (md/target).mkdir()
            for kind in KINDS:
                counted = kind == "counted"
                runtime = d/("count-runtime" if counted else "src/runtime")
                cmd = ["gcc" if target == "native" else "emcc", *flags,
                       "-I", md, "-I", runtime, "-I", d]
                if target == "wasm":
                    cmd += WASM
                if counted:
                    cmd += ["-DRZ_HEAP_STATS"]
                if kind == "sanitized":
                    cmd += ["-O1", "-g", "-fsanitize=address,undefined", "-fno-sanitize-recover=all"]
                    if target == "native":
                        cmd += ["-fno-pie", "-no-pie"]
                    else:
                        # Full UBSan flags reject the existing zero-field constructor
                        # layout under Emscripten. Preserve that failure separately.
                        cmd += ["-fno-sanitize=object-size"]
                else:
                    cmd += ["-O3"]
                output = binary(d, mode, target, kind)
                build(cmd + [d/"driver.c", "-o", output, "-lm"], md/target/(kind+".build.log"))
            # Record real preprocessor values from a production compile.
            s = run("gcc" if target == "native" else "emcc", *flags, "-I", md,
                    "-I", d/"src/runtime", "-I", d, "-dM", "-E", d/"driver.c")
            macros = {l.split()[1]:l.split()[2] for l in s.splitlines()
                      if l.startswith("#define RZ_HEAP_") and len(l.split()) == 3}
            for name, value in {"SCHEDULER":sched,"DESTINATION":1,"DESTINATION_HO":int(sched==4),
                                "DEFER_BLOCKS":1,"STABLE_TAIL":2,"CHANNEL_HEADS":0,
                                "DELAY_FUSION":dense,"TAIL_REPLACEMENT":dense}.items():
                assert macros["RZ_HEAP_"+name] == str(value), (mode, target, macros)
            manifest["macros"][mode+"/"+target]=macros
            prod = binary(d, mode, target, "production")
            manifest["sizes"][mode+"/"+target] = {prod.name:prod.stat().st_size}
            if target == "wasm":
                wasm = prod.with_suffix(".wasm")
                manifest["sizes"][mode+"/"+target][wasm.name] = wasm.stat().st_size
            else:
                manifest["sizes"][mode+"/"+target]["size_output"] = run("size",prod)
        print("built", mode, flush=True)
    # Verify one full designated batch in production, counted, and sanitizers.
    rows = {}
    for target, mode, kind in itertools.product(TARGETS, MODES, KINDS):
        key = f"{target}/{mode}/{kind}"
        rows[key] = {}
        for case in CASES:
            _, batch = dimensions(case)
            cmd = execute(d,mode,target,kind,case,batch,batch)
            p = subprocess.run(cmd, env=ENV, text=True, input="v\n", capture_output=True)
            if p.returncode or p.stderr:
                print(key, case, p.stderr, flush=True)
                p.check_returncode()
                assert not p.stderr, p.stderr
            row = json.loads(p.stdout)
            validate(row,case,batch)
            if kind == "counted":
                assert row["scheduler_stats_zero"] and row["requested_final"] == 0
                assert row["requests"] == row["releases"]
            rows[key][case_name(case)] = row
        print("verified", key, flush=True)
    for target, dense in itertools.product(TARGETS, ("base","dense")):
        for case in CASES:
            a,b = [rows[f"{target}/{mode}-{dense}/counted"][case_name(case)] for mode in ("scan","ready")]
            assert {k:v for k,v in a.items() if not k.startswith("wasm_capacity")} == {k:v for k,v in b.items() if not k.startswith("wasm_capacity")}, (target,dense,case,a,b)
    assert sha(COMPILER) == COMPILER_SHA
    manifest["hashes"] = files(d)
    dump(d/"manifest.json",manifest)
    dump(d/"verification.json",{"manifest_sha256":sha(d/"manifest.json"),"rows":rows})
    print("all checks passed", flush=True)

def timing(d, out, order, cpu, preflight, sample_nodes):
    assert sample_nodes >= 16384 and sample_nodes % 16384 == 0
    assert os.environ.get("PUBLICATION_QUIET_WINDOW") == "confirmed"
    assert cpu in os.sched_getaffinity(0)
    assert not out.exists()
    m = json.loads((d/"manifest.json").read_text())
    v = json.loads((d/"verification.json").read_text())
    assert v["manifest_sha256"] == sha(d/"manifest.json")
    assert m["hashes"] == files(d)
    assert m["toolchain"]["node"] == run("node","--version")
    assert all(v["rows"][f"{t}/{mode}/production"][case_name(c)]["digest"] == oracle(c)
               for t,mode,c in itertools.product(TARGETS,MODES,CASES))
    if preflight:
        print("Preflight passed; no timing.")
        return
    cases = list(itertools.product(TARGETS, CASES))
    if order == "reverse":
        cases.reverse()
    results = {"manifest_sha256":sha(d/"manifest.json"),"verification_sha256":sha(d/"verification.json"),
               "order":order,"cpu":cpu,"warmup":3,"samples":21,"sample_nodes":sample_nodes,"timing_script_sha256":sha(Path(__file__)),
               "pairing":"ordinal samples, not adjacent measurements","cases":{}}
    for target, case in cases:
        modes = list(MODES)
        # Alternate the initial pair and direction by canonical case index.
        # Reverse is the exact inverse order for this case.
        index = list(itertools.product(TARGETS, CASES)).index((target,case))
        if (index // 2) % 2:
            modes = modes[2:] + modes[:2]
        if index % 2:
            modes.reverse()
        if order == "reverse":
            modes.reverse()
        _,batch = dimensions(case)
        iterations = sample_nodes // case[2]
        commands = {mode:execute(d,mode,target,"production",case,iterations,batch,cpu) for mode in modes}
        samples = {}
        for mode in modes:
            # Emscripten's Node stdin reads can return a short error on a
            # live pipe, so provide the complete request stream and close it.
            # All 21 samples still run in the warmed process. A whole mode
            # completes before the next starts; the reverse pass controls order.
            raw = subprocess.run(commands[mode], env=ENV, text=True, check=True,
                                 input="v\n"*3+"t\n"*21, capture_output=True)
            assert not raw.stderr, raw.stderr
            rows = [json.loads(line) for line in raw.stdout.splitlines()]
            assert len(rows) == 24
            for i,row in enumerate(rows):
                validate(row,case,iterations,i>=3)
            samples[mode] = rows[3:]
        ratios = {}
        for a,b in (("scan-base","ready-base"),("scan-dense","ready-dense"),
                    ("scan-base","scan-dense"),("ready-base","ready-dense")):
            ratios[b+"_over_"+a] = [y["transform_ns"]/x["transform_ns"] for x,y in zip(samples[a],samples[b])]
        name = f"{target}/{case_name(case)}"
        summaries = {}
        for mode,rows in samples.items():
            ns = sorted(r["transform_ns"] for r in rows)
            summaries[mode] = {"median_ns":statistics.median(ns),"p95_ns":ns[19]}
        results["cases"][name] = {"commands":commands,"order":modes,"samples":samples,
                                  "ordinal_ratios":ratios,"summaries":summaries,
                                  "median_ordinal_ratios":{pair:statistics.median(values) for pair,values in ratios.items()}}
        print(name,results["cases"][name]["median_ordinal_ratios"],flush=True)
    dump(out,results)

if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    s = p.add_subparsers(dest="command",required=True)
    b = s.add_parser("prepare"); b.add_argument("directory",type=Path)
    t = s.add_parser("time"); t.add_argument("directory",type=Path); t.add_argument("output",type=Path)
    t.add_argument("--order",choices=("forward","reverse"),required=True)
    t.add_argument("--cpu",type=int,required=True); t.add_argument("--preflight",action="store_true")
    t.add_argument("--sample-nodes",type=int,default=2**21)
    a = p.parse_args()
    if a.command == "prepare":
        prepare(a.directory.resolve())
    else:
        timing(a.directory.resolve(),a.output.resolve(),a.order,a.cpu,a.preflight,a.sample_nodes)

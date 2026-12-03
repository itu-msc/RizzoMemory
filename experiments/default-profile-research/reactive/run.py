#!/usr/bin/env python3
"""Prepare, verify and (separately) time the compiled reactive workloads."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import statistics
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
EX = ROOT / "experiments"
sys.path.insert(0, str(EX / "research-candidate"))
import runner as prior

PIN_ROOT = Path("/tmp/rizzo-publication-native.Nkqt9s/07cd286")
PIN = PIN_ROOT / "_build/default/src/bin/main.exe"
PIN_SHA = "2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb"
HO_HEADER = EX / "ho-auto-policy/ho-auto.h"
TOOLS = {"native": "/usr/bin/gcc",
         "wasm": "/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc",
         "node": "/usr/local/bin/node"}
VARIANTS = {
    "scan-base": (0, "off", None), "ready-base": (4, "off", None),
    "scan-dense": (0, "int", None), "ready-dense": (4, "int", None),
    "scan-base-ho1": (0, "off", 1), "scan-dense-ho1": (0, "int", 1),
    "ready-base-ho0": (4, "off", 0),
}
CASES = {
    "list-heavy": ("app", prior.CASES["list-heavy"]),
    "web-frp": ("app", prior.CASES["web-frp"]),
    "list-small": ("ho", ["list", 8, 0, 512]),
    "list-quarter": ("ho", ["list", 256, 768, 128]),
    "map-scan-small": ("ho", ["map-scan", 8, 0, 512]),
    "map-scan-quarter": ("ho", ["map-scan", 256, 768, 128]),
    "mixed-half": ("ho", ["mixed", 128, 128, 256]),
    "churn": ("scheduler", ["17", "2048"]),
}
FORCED_CASES = {"list-small", "list-quarter", "mixed-half"}
FIELDS = ["destination_attempts", "destination_hits", "scan_visits", "candidate_visits",
          "live_edges", "index_bytes", "index_peak_bytes", "index_peak_live_bytes",
          "index_peak_reserved_bytes", "block_peak_bytes", "stable_tail_skips"]
# Node -e keeps the original script path in argv[1]. A CommonJS module with
# the original filename preserves Emscripten relative Wasm loading and main args.
WASM_TIMING_LOADER = (
    'const fs=require("fs"),M=require("module"),p=require("path"),f=process.argv[1];'
    'let s=fs.readFileSync(f,"utf8");'
    'if(s.split("var ENV={};").length!==2)throw Error("unexpected ENV");'
    "s=s.replace(\"var ENV={};\",'var ENV={RZ_TIMING:\"1\"};');"
    'const m=new M(f,module);m.filename=f;m.paths=M._nodeModulePaths(p.dirname(f));m._compile(s,f)'
)
COMMANDS = []
ENV = {k: v for k, v in os.environ.items() if not k.startswith(("RIZZO_", "RZ_HEAP_"))
       and k not in ("RZ_TIMING", "ASAN_OPTIONS", "UBSAN_OPTIONS")}
ENV.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1")

def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()

def save(path, value):
    with path.open("x") as f:
        f.write(json.dumps(value, indent=2, sort_keys=True) + "\n")

def call(argv, *, timing=False, cwd=ROOT):
    argv = list(map(str, argv))
    COMMANDS.append({"argv": argv, "cwd": str(cwd), "timing": timing})
    p = subprocess.run(argv, cwd=cwd, env={**ENV, **({"RZ_TIMING":"1"} if timing else {})},
                       capture_output=True, text=True)
    if p.returncode:
        raise RuntimeError(f"{shlex.join(argv)}\n{p.stderr}\n{p.stdout[-4000:]}")
    if p.stderr and not any(str(t) in argv[0] for t in (TOOLS["native"], TOOLS["wasm"])):
        raise RuntimeError(f"unexpected stderr: {shlex.join(argv)}\n{p.stderr}")
    return p.stdout

def flags(v):
    sched, scalar, ho = VARIANTS[v]
    return [f"-DRZ_HEAP_SCHEDULER={sched}", "-DRZ_HEAP_DESTINATION=1",
            "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=2",
            "-DRZ_HEAP_CHANNEL_HEADS=0", f"-DRZ_HEAP_DELAY_FUSION={int(scalar=='int')}",
            f"-DRZ_HEAP_TAIL_REPLACEMENT={int(scalar=='int')}", "-include", str(HO_HEADER),
            *([] if ho is None else [f"-DRZ_HEAP_DESTINATION_HO={ho}"])]

def config(v):
    s, _, h = VARIANTS[v]
    return dict(scheduler=s, destination=1, defer_blocks=1, stable_tail=2,
                channel_heads=0, ho=int(s == 4) if h is None else h)

def allowed(v, c):
    return VARIANTS[v][2] is None or c in FORCED_CASES

def host_setup(tmp, runtime):
    # Reuse prior exact app and managed-list oracles. Change diagnostics only.
    prior.prepare_drivers(tmp, runtime)
    for name in ("base-driver.c", "ho-driver.c"):
        f = tmp / name
        s = f.read_text()
        start = s.index("static void snapshot(")
        end = s.index("#ifndef DP_DRIVER_MAIN" if name == "base-driver.c" else "static void finish(", start)
        s = s[:start] + prior.snapshot(FIELDS) + s[end:]
        # Verification never samples time. Timer enabled solely in timing phase.
        s = prior.once(s, "    struct timespec ts;", '    static int time_enabled = -1;\n    if (time_enabled < 0) time_enabled = getenv("RZ_TIMING") != NULL;\n    if (!time_enabled) return 0;\n    struct timespec ts;')
        # Assert index drained before heap_init resets stats, for every oracle.
        s = s.replace("    rz_heap_init();", "#ifdef RZ_HEAP_STATS\n    assert(rz_heap_stats.live_edges == 0);\n#endif\n    rz_heap_init();")
        f.write_text(s)
    f = tmp / "app-driver.c"
    f.write_text(f.read_text().replace("    rz_heap_init();", "#ifdef RZ_HEAP_STATS\n    assert(rz_heap_stats.live_edges == 0);\n#endif\n    rz_heap_init();"))
    # Existing scheduler oracle and full traces. Only step timing, counter snapshot,
    # and cleanup of the profiled host-global lists are added.
    s = (ROOT / "src/test/scheduler_native.c").read_text()
    s = s.replace('#include <errno.h>', '#define _POSIX_C_SOURCE 200809L\n#include <errno.h>\n#include <assert.h>\n#include <time.h>')
    s = prior.once(s, '#include "scheduler_model.c"', '#include "model.c"')
    s = prior.once(s, 'static void step(rz_channel_t channel, int64_t value)', '''
static uint64_t step_ns;
static uint64_t scheduler_now(void) {
    struct timespec ts;
    static int time_enabled = -1;\n    if (time_enabled < 0) time_enabled = getenv("RZ_TIMING") != NULL;\n    if (!time_enabled) return 0;
    assert(clock_gettime(CLOCK_MONOTONIC, &ts) == 0);
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}
static void step(rz_channel_t channel, int64_t value)''')
    s = prior.once(s, "    rz_step(channel, rz_make_int(value));",
        "    uint64_t start = scheduler_now();\n    rz_step(channel, rz_make_int(value));\n    step_ns += scheduler_now() - start;")
    s = prior.once(s, '    rz_heap_init();\n    free(rz_global_output_signals);',
        '''    printf("{\\\"kind\\\":\\\"scheduler\\\"");
    candidate_config();
    snapshot("events");
    rz_heap_init();
#ifdef DP_PROFILE
    dp_free(rz_global_output_signals);
#else
    free(rz_global_output_signals);
#endif''')
    s = prior.once(s, "    free(rz_global_port_output_signals);", '''#ifdef DP_PROFILE
    dp_free(rz_global_port_output_signals);
#else
    free(rz_global_port_output_signals);
#endif''')
    s = prior.once(s, "    rz_global_port_output_signals = NULL;\n    return EXIT_SUCCESS;",
        '''    rz_global_port_output_signals = NULL;
    snapshot("teardown");
    printf(",\\\"step_ns\\\":%" PRIu64 "}\\n", step_ns);
    return EXIT_SUCCESS;''')
    s = prior.once(s, '#include "scheduler-config.h"', '#include "scheduler-config.h"\n' + prior.CONFIG + prior.snapshot(FIELDS))
    (tmp / "scheduler-driver.c").write_text(s)
    # Use independent oracle and the exact allocation accounting from research-candidate.

def prepare(work, evidence):
    assert sha(PIN) == PIN_SHA
    assert evidence.is_dir() and not (evidence/"manifest.json").exists()
    assert not (evidence/"verification.json").exists()
    work.mkdir(parents=True, exist_ok=False)
    runtime = PIN_ROOT / "src/runtime"
    prof = work / "runtime-counted"
    prior.instrument_runtime(runtime, prof)
    # Count successful destination fills at the HO-forward branch itself, not
    # aggregate direct destination hits.
    p = prof / "metrics.h"
    p.write_text(prior.once(p.read_text(), "X(ho_forward)", "X(ho_forward) X(ho_hits)"))
    p = prof / "heap.h"
    p.write_text(prior.once(p.read_text(),
        "++dp.ho_forward; return rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);",
        "++dp.ho_forward; rz_box_t result = rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);\n"
        "        dp.ho_hits += dest->filled; return result;"))
    hosts = work / "drivers"
    host_setup(hosts, runtime)
    source, inputs = prior.con.source()
    (work/"app.rizz").write_text(source)
    shutil.copy(EX/"destination-higher-order/model.rizz", work/"ho.rizz")
    shutil.copy(ROOT/"src/test/scheduler_model.rizz", work/"scheduler.rizz")
    manifest = dict(revision=call(["git","rev-parse","HEAD"]).strip(), compiler=str(PIN), compiler_sha256=sha(PIN),
                    runtime=prior.hashes(runtime), stdlib=prior.hashes(PIN_ROOT/"src/stdlib"),
                    counted_runtime=prior.hashes(prof), hosts=prior.hashes(hosts),
                    tools={k:{"path":v,"sha256":sha(v),"version":call([v,"--version"]).splitlines()[0]} for k,v in TOOLS.items()},
                    app_inputs=inputs, source={g:sha(work/f"{g}.rizz") for g in ("app","ho","scheduler")},
                    ho_header_sha256=sha(HO_HEADER), source_runner=sha(__file__), variants={}, generated={}, binaries={}, preprocess={})
    for scalar in ("off", "int"):
        for group in ("app", "ho", "scheduler"):
            folder = work/scalar/group
            (folder/"counted").mkdir(parents=True)
            call([PIN, "--overwrite-stdpath", PIN_ROOT/"src/stdlib", "--reuse-mode","hybrid",
                  "--perceus","off","--list-performance","both","--typed-backend","off",
                  "--scalar-continuations",scalar, work/f"{group}.rizz","-o",folder/"model"])
            meta = prior.generated(folder/"model.c",folder/"counted/model.c")
            manifest["generated"][f"{scalar}/{group}"] = dict(meta, plain=sha(folder/"model.c"), counted=sha(folder/"counted/model.c"))
    for v,(sched,scalar,ho) in VARIANTS.items():
        manifest["variants"][v] = dict(flags=flags(v), config=config(v), scalar=scalar, ho_policy="auto" if ho is None else ho)
        for group in ("app","ho","scheduler") if ho is None else ("ho",):
            folder = work/scalar/group
            common = [*flags(v), "-I"+str(hosts), "-I"+str(EX/"consolidated"), "-I"+str(ROOT/"src/test")]
            driver = hosts/f"{group}-driver.c"
            for platform, cc in (("native",TOOLS["native"]),("wasm",TOOLS["wasm"])):
                for mode in ("plain","counted","sanitize") if platform=="native" else ("plain","counted"):
                    counted = mode=="counted"
                    output = bin_path(work,v,group,platform,mode)
                    output.parent.mkdir(exist_ok=True)
                    opt = ["-O3"] if mode!="sanitize" else ["-O0","-g","-fsanitize=address,undefined",
                            "-fno-sanitize-recover=all","-fno-omit-frame-pointer","-fno-pie","-no-pie"]
                    wasm = ["-sENVIRONMENT=node","-sEXIT_RUNTIME=1","-sALLOW_MEMORY_GROWTH=1"] if platform=="wasm" else []
                    call([cc,*opt,"-std=gnu11",*wasm,*common,
                          *(["-DDP_PROFILE","-DRZ_HEAP_STATS"] if counted else ["-DRZ_HEAP_STATS"] if mode=="sanitize" else []),
                          "-I"+str(prof if counted else runtime),"-I"+str(folder/"counted" if counted else folder),
                          driver,"-o",output,"-lm"])
                    for f in [output,*([output.with_suffix(".wasm")] if platform=="wasm" else [])]:
                        manifest["binaries"][str(f.relative_to(work))]=dict(sha256=sha(f),bytes=f.stat().st_size)
            # For metadata-inactive app/scheduler, opposite HO policy must give
            # byte-identical preprocessed C with line markers removed.
            if ho is None and group!="ho" and not manifest["generated"][f"{scalar}/{group}"]["ho_adapters"]:
                cmd=[TOOLS["native"],"-E","-P","-std=gnu11",*common,"-I"+str(runtime),"-I"+str(folder),driver]
                a=call(cmd)
                b=call([*cmd[:-1],f"-DRZ_HEAP_DESTINATION_HO={1-config(v)['ho']}",cmd[-1]])
                # Host configuration exposes HO, so normalize just that diagnostic.
                normalize=lambda s:re.sub(r'(printf\(",\\"ho\\":%d", )\d+(\);)',r'\g<1>HO\2',s)
                assert normalize(a)==normalize(b), (v,group)
                manifest["preprocess"][f"{v}/{group}"]={"auto":hashlib.sha256(a.encode()).hexdigest(),
                    "forced":hashlib.sha256(b.encode()).hexdigest(),"normalized":hashlib.sha256(normalize(a).encode()).hexdigest()}
            print("built",v,group,flush=True)
    manifest["commands"]=COMMANDS.copy()
    save(evidence/"manifest.json",manifest)
    # Retain generated code, disposable hosts, and counted runtime for audit.
    # Pass tar bytes through gzip.write, not its underlying file descriptor.
    raw_tar = subprocess.check_output(["tar","-C",str(work),"-cf","-","drivers","runtime-counted","app.rizz","ho.rizz","scheduler.rizz","off","int"])
    with gzip.open(evidence/"sources.tar.gz","xb") as f:
        f.write(raw_tar)

def bin_path(work,v,group,platform,mode):
    return work/platform/(f"{v}-{group}-{mode}"+(".js" if platform=="wasm" else ""))

def replay(work,manifest,v,c,platform,mode,timing=False,cpu=None):
    group,args=CASES[c]
    binary=bin_path(work,v,group,platform,mode)
    files=[binary,*([binary.with_suffix(".wasm")] if platform=="wasm" else [])]
    for f in files:
        assert sha(f)==manifest["binaries"][str(f.relative_to(work))]["sha256"]
    # Emscripten does not expose the Node process environment to C getenv.
    # In timing only, seed the generated loader's ENV object in memory.
    # The original loader and Wasm bytes remain pinned and unmodified.
    node = [TOOLS["node"]] if platform=="wasm" else []
    if platform=="wasm" and timing:
        node += ["-e", WASM_TIMING_LOADER]
    raw=call([*(["taskset","-c",cpu] if cpu is not None else []),
              *node,binary,*args],timing=timing)
    lines=raw.splitlines()
    trace="\n".join(lines[:-1])+"\n" if group=="scheduler" else None
    row=json.loads(lines[-1])
    assert row["configuration"]==config(v),(v,row["configuration"])
    assert row["teardown"]["signals"]==0
    assert (row["step_ns"]>0) if timing else row["step_ns"]==0
    if trace is not None:
        row["trace_sha256"]=hashlib.sha256(trace.encode()).hexdigest()
    if mode=="counted":
        p=row["teardown"]["profile"]["counts"]
        assert p["live_requested_bytes"]==0 and p["malloc_calls"]==p["free_calls"] and p["pap_alloc"]==p["pap_free"],p
        assert p["malloc_requested_bytes"]+p["realloc_new_bytes"]==p["free_requested_bytes"]+p["realloc_old_bytes"]
        assert row["teardown"]["live_edges"]==0
        assert row["events"]["profile"]["counts"]["ho_hits"]<=row["events"]["profile"]["counts"]["ho_forward"]
    return row,raw

def oracle(row):
    return {k:row[k] for k in ("kind","digest","active","idle","event_count","event_digests","trace_sha256") if k in row} | {
        ph:row[ph]["signals"] for ph in ("setup","events","teardown") if ph in row}

def verify(work,evidence):
    assert not (evidence/"verification.json").exists()
    if (evidence/"raw").exists():
        raise FileExistsError("Partial verification evidence exists; use a fresh evidence directory")
    m=json.loads((evidence/"manifest.json").read_text())
    rows={}
    for c in CASES:
        reference=None
        for v in VARIANTS:
            if not allowed(v,c):continue
            for platform in ("native","wasm"):
                for mode in ("plain","counted","sanitize") if platform=="native" else ("plain","counted"):
                    label=f"{c}/{v}/{platform}/{mode}"
                    row,raw=replay(work,m,v,c,platform,mode)
                    if reference is None: reference=oracle(row)
                    assert reference==oracle(row),(label,reference,oracle(row))
                    rows[label]=row
                    path=evidence/"raw"/(label.replace("/","--")+".gz")
                    path.parent.mkdir(exist_ok=True)
                    with path.open("xb") as f:
                        f.write(gzip.compress(raw.encode(),mtime=0))
            print("verified",c,v,flush=True)
    save(evidence/"verification.json",dict(rows=rows,commands=COMMANDS))

def timing(work,evidence,output,cpu,pairs,platforms):
    assert pairs>=2 and cpu in os.sched_getaffinity(0)
    m=json.loads((evidence/"manifest.json").read_text())
    verified=json.loads((evidence/"verification.json").read_text())["rows"]
    comparisons=[("scan-base","ready-base"),("scan-dense","ready-dense"),
                 ("scan-base-ho1","ready-base"),("scan-dense-ho1","ready-dense"),
                 ("scan-base","ready-base-ho0")]
    results={}
    for platform in platforms:
        for c in CASES:
            for l,r in comparisons:
                if not (allowed(l,c) and allowed(r,c)):continue
                key=f"{platform}/{c}/{l}={r}"
                samples={l:[],r:[]}; orders=[]
                for i in range(pairs):
                    order=[l,r] if i%2==0 else [r,l]; orders.append(order)
                    for v in order:
                        row,_=replay(work,m,v,c,platform,"plain",True,cpu)
                        assert oracle(row)==oracle(verified[f"{c}/{v}/{platform}/plain"])
                        samples[v].append(row["step_ns"])
                ratios=[b/a for a,b in zip(samples[l],samples[r],strict=True)]
                results[key]=dict(samples_ns=samples,orders=orders,ready_over_scan=ratios,median_ratio=statistics.median(ratios))
                print(key,statistics.median(ratios),flush=True)
    save(output,dict(manifest_sha256=sha(evidence/"manifest.json"),verification_sha256=sha(evidence/"verification.json"),cpu=cpu,pairs=pairs,rows=results,commands=COMMANDS))

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument("mode",choices=("prepare","verify","timing"))
    p.add_argument("--work",required=True,type=Path)
    p.add_argument("--evidence",type=Path)
    p.add_argument("--cpu",type=int,default=4)
    p.add_argument("--pairs",type=int,default=12)
    p.add_argument("--platform",action="append",choices=("native","wasm"))
    p.add_argument("--output",type=Path)
    a=p.parse_args()
    if a.mode in ("prepare", "verify") and a.evidence is None:
        p.error("prepare and verify require a fresh explicit --evidence directory")
    evidence = a.evidence or HERE
    if a.mode=="prepare":prepare(a.work.resolve(),evidence)
    elif a.mode=="verify":verify(a.work.resolve(),evidence)
    else:
        assert a.output and not a.output.exists()
        timing(a.work.resolve(),evidence,a.output,a.cpu,a.pairs,a.platform or ["native","wasm"])
if __name__=="__main__":main()

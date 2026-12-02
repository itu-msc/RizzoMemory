#!/usr/bin/env python3
"""Pinned native baseline, static C/O3 evidence, semantic oracles; timing opt-in."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shlex
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BASE = "e03ba81b77f95180d3f58a2ba7ea7d5fa29ca87e"
MODES = ("off", "immediate")
CASES = ("chain", "direct", "recursive", "wide", "mixed", "closure", "poly", "poly-box", "reactive")
KERNEL_CASES = ("chain", "direct", "wide")
RAW_VARIANTS = (("raw", "rizz_tb_direct", "raw-direct.c.inc"),
                ("raw-wide", "rizz_tb_wide_call", "raw-wide.c.inc"))
FLAGS = ("-O3",)
FUN = re.compile(r"^rz_box_t (\w+)\(size_t _, rz_box_t\* args\) \{\n.*?^\}", re.M | re.S)
CALL = re.compile(r"\brz_call\((\w+),\s*(\d+),")
SYMBOL = re.compile(r"^([\da-f]+) <([^>]+)>:\s*$", re.M)
INSN = re.compile(r"^\s*([\da-f]+):\s+([^\n]+)$", re.M)


def run(args, **kw):
    return subprocess.run([str(a) for a in args], check=True, text=True, **kw)


def capture(args, **kw):
    return run(args, stdout=subprocess.PIPE, **kw).stdout


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def shapes(source):
    result = {}
    for m in FUN.finditer(source):
        name, body = m[1], m[0]
        if not (name.startswith(("rizz_tb_", "rizz_lifted_fun", "rizz_map", "rizz_mk_sig"))):
            continue
        calls = CALL.findall(body)
        result[name] = {
            "line": source[:m.start()].count("\n") + 1,
            "boxed_declarations": len(re.findall(r"\brz_box_t \w+ =", body)),
            "args_loads": len(re.findall(r"= args\[\d+\]", body)),
            "compound_arg_arrays": body.count("(rz_box_t[]){"),
            "builtin_calls": [f for f,n in calls if f.startswith("rz_builtin_")],
            "direct_calls": [{"target": f, "arity": int(n)} for f,n in calls if f.startswith("rizz_")],
            "rc_inc": body.count("rz_refcount_inc_box("),
            "rc_dec": body.count("rz_refcount_dec_box("),
            "lift": body.count("rz_lift_c_fun("),
            "apply": len(re.findall(r"\brz_apply\w*\(", body)),
            "box_int": body.count("rz_make_int("),
            "source": body,
        }
    return result


def asm_evidence(binary, names):
    # Restrict to symbol sizes (not padding between symbols), preserving
    # exact disassembly for independent inspection and cold-path classification.
    nm = capture(["nm", "-S", "--defined-only", binary])
    sizes = {}
    for line in nm.splitlines():
        m = re.fullmatch(r"([0-9a-f]+) ([0-9a-f]+) [tT] (\S+)", line)
        if m:
            sizes[m[3]] = (int(m[1],16), int(m[2],16))
    dis = capture(["objdump", "-d", "--no-show-raw-insn", binary])
    symbols = list(SYMBOL.finditer(dis))
    result = {}
    for idx, symbol in enumerate(symbols):
        name = symbol[2]
        if name not in names or name not in sizes:
            continue
        start, size = sizes[name]
        section = dis[symbol.end():symbols[idx+1].start() if idx+1 < len(symbols) else len(dis)]
        instructions = [(int(m[1],16), m[2].strip()) for m in INSN.finditer(section)
                        if start <= int(m[1],16) < start+size]
        calls = [s for _,s in instructions if re.match(r"call\w*\s",s)]
        transfers = [s for _,s in instructions if re.match(r"jmp\w*\s",s)
                     and "<" in s and f"<{name}+" not in s and f"<{name}>" not in s]
        result[name] = {"symbol_bytes": size, "instructions": len(instructions),
                        "call_sites": calls, "external_jumps": transfers,
                        "assembly": "\n".join(f"{addr:x}: {s}" for addr,s in instructions)}
    missing = set(names) - result.keys()
    if missing:
        raise RuntimeError(f"assembly symbols missing: {sorted(missing)}")
    return result


def compile_native(cc, runtime, folder, model):
    binary = folder/"model-O3"
    oracle = folder/"oracle"
    run([*cc,*FLAGS,f"-I{runtime}",model,"-o",binary,"-lm"])
    run([*cc,*FLAGS,f"-I{runtime}",f"-I{folder}",HERE/"driver.c","-o",oracle,"-lm"])
    return binary, oracle


def kernel_digest(case, n):
    # Independent formula and FNV-style digest, evaluated outside sample calls.
    expected = {"chain": lambda x,y: 16*x-5*y,
                "direct": lambda x,y: 10*x+2*y,
                "wide": lambda x,y: x*y+(x+1)*(y+2)-(x-3)*(y-4)+(x+5)*(y+6)}[case]
    digest = 14695981039346656037
    mask = (1 << 64) - 1
    for i in range(n):
        x, y = i % 127 - 63, (i * 31) % 89 - 44
        digest = ((digest ^ (expected(x,y) & mask)) * 1099511628211) & mask
    return f"{digest:016x}"


def measure(oracles, a):
    import time
    smoke = a.timing_smoke
    n = 1 if smoke else a.iterations
    pairs = 1 if smoke else a.pairs
    comparisons = [("off","immediate",CASES)]
    if a.raw:
        for mode in MODES:
            comparisons += [(mode,mode+"-raw",("direct",)),
                            (mode,mode+"-raw-wide",("wide",))]
    expected = {case: kernel_digest(case,n) for case in KERNEL_CASES}
    original_affinity = os.sched_getaffinity(0)
    if a.cpu is not None:
        os.sched_setaffinity(0, {a.cpu})
    try:
        effective_affinity = sorted(os.sched_getaffinity(0))
        samples = []
        for left,right,cases in comparisons:
            for case in cases:
                kernel = case in KERNEL_CASES
                for pair in range(pairs):
                    order = (left,right) if pair % 2 == 0 else (right,left)
                    row = {"case": case, "pair": pair, "variants": [left,right],
                           "order": list(order), "iterations": n,
                           "scope": "boxed kernel loop" if kernel else "end-to-end oracle process"}
                    durations = {}
                    for name in order:
                        args = [oracles[name],case,n]
                        if kernel:
                            count, digest, ns = capture([*args,"kernel"]).split()
                            if int(count) != n or digest != expected[case] or int(ns) < 0:
                                raise RuntimeError(f"kernel count, oracle or clock mismatch: {name}/{case}")
                            if not smoke:
                                durations[name] = int(ns)
                        else:
                            start = time.perf_counter_ns() if not smoke else None
                            digest = capture(args).strip()
                            if not smoke:
                                durations[name] = time.perf_counter_ns() - start
                        if "digest" in row and row["digest"] != digest:
                            raise RuntimeError(f"paired semantic digest mismatch: {name}/{case}")
                        row["digest"] = digest
                    if not smoke:
                        row["wall_ns"] = durations
                    samples.append(row)
        return {"scope": {"kernel": "native monotonic wall time around boxed calls and result stores",
                          "other": "end-to-end native oracle process wall time"},
                "cpu_requested": a.cpu, "cpu_affinity": effective_affinity,
                "pairs": pairs, "iterations": n,
                **({"checks": samples} if smoke else {"samples": samples})}
    finally:
        if a.cpu is not None:
            os.sched_setaffinity(0, original_affinity)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--raw", action="store_true", help="separate manual direct and wide feasibility copies")
    timing = p.add_mutually_exclusive_group()
    timing.add_argument("--timing", action="store_true", help="serial paired kernel/end-to-end timing; opt in only")
    timing.add_argument("--timing-smoke", action="store_true", help="one iteration/pair per comparison; discard durations")
    p.add_argument("--cpu", type=int, help="pin timing runs to this allowed CPU")
    p.add_argument("--pairs", type=int, default=9)
    p.add_argument("--iterations", type=int, default=100000)
    p.add_argument("--oracle-iterations", type=int, default=128)
    a = p.parse_args()
    if min(a.pairs,a.iterations,a.oracle_iterations) < 1 or max(a.iterations,a.oracle_iterations) > 2**32-1:
        p.error("counts must be positive and iteration counts must fit unsigned 32-bit")
    if a.cpu is not None and (not (a.timing or a.timing_smoke) or a.cpu not in os.sched_getaffinity(0)):
        p.error("--cpu requires timing or timing-smoke and a CPU in the current affinity mask")
    cc = shlex.split(os.environ.get("CC", "gcc"))
    result = {"commit": BASE, "cc": capture([*cc,"--version"]).splitlines()[0],
              "platform": platform.platform(), "flags": list(FLAGS),
              "reuse": "eager", "oracle_iterations": a.oracle_iterations,
              "input_sha256": {f: sha(HERE/f) for f in ("model.rizz","driver.c","run.py","raw-direct.c.inc","raw-wide.c.inc")},
              "variants": {}}
    with tempfile.TemporaryDirectory(prefix="rizzo-typed-backend-") as tmp:
        tmp = Path(tmp)
        baseline = tmp/"compiler"
        baseline.mkdir()
        # Rebuild the exact commit. No checkout, source edit, or reliance on a
        # prebuilt binary from a potentially different commit.
        archive = tmp/"source.tar"
        run(["git","-C",ROOT,"archive","-o",archive,BASE,"src","dune-project","rizzoc.opam"])
        run(["tar","-xf",archive,"-C",baseline])
        run(["opam","exec","--","dune","build","--disable-promotion","src/bin/main.exe"], cwd=baseline)
        compiler = baseline/"_build/default/src/bin/main.exe"
        runtime = baseline/"src/runtime"
        result["compiler_sha256"] = sha(compiler)
        result["runtime_sha256"] = {f.name: sha(f) for f in sorted(runtime.glob("*.h"))}
        oracles = {}
        for mode in MODES:
            folder = tmp/mode
            folder.mkdir()
            model = folder/"model.c"
            with (folder/"rc.txt").open("w") as rc:
                run([compiler,"--overwrite-stdpath",baseline/"src/stdlib","--reuse-mode","eager",
                     "--perceus",mode,"--print-ast:rc",HERE/"model.rizz","-o",folder/"model"],
                    stdout=rc,cwd=baseline)
            source = model.read_text()
            variants = [(mode,folder,model,source,None)]
            if a.raw:
                for suffix, target, replacement in RAW_VARIANTS:
                    matches = [m for m in FUN.finditer(source) if m[1] == target]
                    if len(matches) != 1:
                        raise RuntimeError(f"expected one definition of {target}")
                    raw_folder = tmp/(mode+"-"+suffix)
                    raw_folder.mkdir()
                    m = matches[0]
                    raw_source = source[:m.start()] + (HERE/replacement).read_text() + source[m.end():]
                    raw_model = raw_folder/"model.c"
                    raw_model.write_text(raw_source)
                    variants.append((mode+"-"+suffix,raw_folder,raw_model,raw_source,target))
            for name, f, model_file, c, replacement in variants:
                binary, oracle = compile_native(cc,runtime,f,model_file)
                c_shapes = shapes(c)
                digests = {case: capture([oracle,case,a.oracle_iterations]).strip() for case in CASES}
                kernel_checks = {}
                for case in KERNEL_CASES:
                    count, digest, ns = capture([oracle,case,a.oracle_iterations,"kernel-check"]).split()
                    if int(count) != a.oracle_iterations or digest != digests[case] or ns != "0":
                        raise RuntimeError(f"untimed kernel oracle mismatch: {name}/{case}")
                    kernel_checks[case] = {"iterations": int(count), "digest": digest}
                oracles[name] = oracle
                result["variants"][name] = {
                    "generated_c_sha256": sha(model_file),
                    "manual_copy": replacement is not None,
                    "manual_replacement": replacement,
                    "c": c_shapes, "o3": asm_evidence(binary,c_shapes), "oracle": digests,
                    "kernel_oracle": kernel_checks,
                    "oracle_o3": asm_evidence(oracle, {"kernel","rizz_tb_chain",
                                                      "rizz_tb_direct","rizz_tb_wide_call"}),
                }
        digests = [v["oracle"] for v in result["variants"].values()]
        if not all(d == digests[0] for d in digests):
            raise RuntimeError("semantic digest mismatch")
        for case in KERNEL_CASES:
            if digests[0][case] != kernel_digest(case,a.oracle_iterations):
                raise RuntimeError(f"independent digest mismatch: {case}")
        if a.timing or a.timing_smoke:
            result["timing_smoke" if a.timing_smoke else "timing"] = measure(oracles,a)
    a.output.write_text(json.dumps(result,indent=2)+"\n")


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Current compiler typed backend: static evidence and native oracles by default."""
import argparse
import gzip
import json
import os
from pathlib import Path
import platform
import re
import shlex
import sys
import tempfile

sys.dont_write_bytecode = True
import run as baseline

HERE, ROOT = baseline.HERE, baseline.ROOT
TYPED_MODES = ("off", "int")
PINNED = HERE / "feasibility-timing.json.gz"
# The generated raw helpers return int64_t. Match definitions, not declarations.
HELPER = re.compile(
    r"^(?:(?:static|inline)\s+)*int64_t\s+(rz_raw_\w+)\s*\([^;{}]*\)\s*\{\n.*?^\}",
    re.M | re.S,
)


def helper_shapes(source, boxed):
    helpers = {m[1]: {"line": source[:m.start()].count("\n") + 1,
                      "source": m[0]} for m in HELPER.finditer(source)}
    names = set(helpers)
    for shape in (*boxed.values(), *helpers.values()):
        body = shape["source"].split("{", 1)[1]
        shape["helper_calls"] = [name for name in re.findall(r"\b(\w+)\s*\(", body)
                                 if name in names]
        shape["integer_locals"] = len(re.findall(r"\bint64_t\s+\w+\s*=", body))
        shape["kind_checks"] = body.count("rz_box_kind(")
        shape["unbox_int"] = body.count("rz_unbox_int(")
    return helpers


def native_evidence(binary, boxed_names, helpers):
    nm = baseline.capture(["nm", "-S", "--defined-only", binary])
    # GCC can inline away helpers or emit specialized clones.
    symbols = set(re.findall(r"^[0-9a-f]+ [0-9a-f]+ [tT] (\S+)$", nm, re.M))
    helper_symbols = {name: sorted(s for s in symbols
                                   if s == name or s.startswith(name + "."))
                      for name in helpers}
    emitted = {s for matches in helper_symbols.values() for s in matches}
    asm = baseline.asm_evidence(binary, set(boxed_names) | emitted)
    sections = baseline.capture(["size", "-A", binary])
    text = re.search(r"^\.text\s+(\d+)\s", sections, re.M)
    if not text:
        raise RuntimeError(f"missing .text size: {binary}")
    return {
        "file_bytes": binary.stat().st_size,
        "text_bytes": int(text[1]),
        "helper_symbols": helper_symbols,
        "functions": asm,
    }


def check_oracle(oracle, n, name):
    digests = {case: baseline.capture([oracle, case, n]).strip()
               for case in baseline.CASES}
    checks = {}
    for case in baseline.KERNEL_CASES:
        count, digest, ns = baseline.capture([oracle, case, n, "kernel-check"]).split()
        if (int(count) != n or digest != digests[case] or ns != "0"
                or digest != baseline.kernel_digest(case, n)):
            raise RuntimeError(f"untimed kernel oracle mismatch: {name}/{case}")
        checks[case] = {"iterations": int(count), "digest": digest}
    return digests, checks


def measure(oracles, a):
    # Reuse the pinned runner's alternating pair order, affinity handling,
    # independent kernel oracle, and exact timing scopes. Compare typed off
    # versus int independently within each Perceus mode.
    timings = {}
    a.raw = False
    a.timing_smoke = False
    for mode in baseline.MODES:
        names = {"off": f"{mode}-off", "immediate": f"{mode}-int"}
        timing = baseline.measure({k: oracles[v] for k, v in names.items()}, a)
        for row in timing["samples"]:
            for key in ("variants", "order"):
                row[key] = [names[v] for v in row[key]]
            row["wall_ns"] = {names[k]: v for k, v in row["wall_ns"].items()}
        timings[mode] = timing
    return timings


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", required=True, type=Path)
    mode = p.add_mutually_exclusive_group()
    mode.add_argument("--count-only", action="store_true",
                      help="static C/O3 analysis and untimed oracles (default)")
    mode.add_argument("--timing", action="store_true",
                      help="also collect serial paired timing; coordinate before use")
    p.add_argument("--cpu", type=int, help="pin both members of each timing pair to this CPU")
    p.add_argument("--pairs", type=int, default=9)
    p.add_argument("--iterations", type=int, default=100000)
    p.add_argument("--oracle-iterations", type=int, default=128)
    a = p.parse_args()
    if min(a.pairs, a.iterations, a.oracle_iterations) < 1 or max(a.iterations, a.oracle_iterations) > 2**32-1:
        p.error("counts must be positive and iteration counts must fit unsigned 32-bit")
    if a.cpu is not None and (not a.timing or a.cpu not in os.sched_getaffinity(0)):
        p.error("--cpu requires timing and a CPU in the current affinity mask")

    with gzip.open(PINNED, "rt") as f:
        pinned = json.load(f)
    if pinned["commit"] != baseline.BASE:
        raise RuntimeError("wrong pinned compiler commit in feasibility record")

    cc = shlex.split(os.environ.get("CC", "gcc"))
    build = ["opam", "exec", "--", "dune", "build", "--disable-promotion", "src/bin/main.exe"]
    baseline.run(build, cwd=ROOT)
    compiler = ROOT / "_build/default/src/bin/main.exe"
    runtime, stdlib = ROOT / "src/runtime", ROOT / "src/stdlib"
    result = {
        "commit": baseline.capture(["git", "rev-parse", "HEAD"], cwd=ROOT).strip(),
        "git_status": baseline.capture(["git", "status", "--porcelain"], cwd=ROOT).splitlines(),
        "build": build,
        "compiler_sha256": baseline.sha(compiler),
        "runtime_sha256": {f.name: baseline.sha(f) for f in sorted(runtime.glob("*.h"))},
        "stdlib_sha256": {f.name: baseline.sha(f) for f in sorted(stdlib.iterdir()) if f.is_file()},
        "input_sha256": {f: baseline.sha(HERE / f) for f in
                         ("model.rizz", "driver.c", "run.py", "prototype.py")},
        "pinned": {
            "commit": pinned["commit"],
            "record": PINNED.name,
            "sha256": baseline.sha(PINNED),
            "generated_c_sha256": {mode: pinned["variants"][mode]["generated_c_sha256"]
                                    for mode in baseline.MODES},
        },
        "cc": baseline.capture([*cc, "--version"]).splitlines()[0],
        "cc_command": cc,
        "platform": platform.platform(),
        "flags": list(baseline.FLAGS),
        "reuse": "eager",
        "oracle_iterations": a.oracle_iterations,
        "variants": {},
    }
    result["pinned"]["runtime_matches"] = result["runtime_sha256"] == pinned["runtime_sha256"]
    result["pinned"]["fixtures_match"] = {
        f: result["input_sha256"][f] == pinned["input_sha256"][f]
        for f in ("model.rizz", "driver.c", "run.py")
    }
    if not all(result["pinned"]["fixtures_match"].values()):
        raise RuntimeError("baseline fixture hashes do not match the pinned feasibility record")

    with tempfile.TemporaryDirectory(prefix="rizzo-typed-prototype-") as tmp:
        tmp = Path(tmp)
        oracles = {}
        for perceus in baseline.MODES:
            for typed in TYPED_MODES:
                name = f"{perceus}-{typed}"
                folder = tmp / name
                folder.mkdir()
                model = folder / "model.c"
                args = [compiler, "--overwrite-stdpath", stdlib,
                        "--reuse-mode", "eager", "--perceus", perceus,
                        "--typed-backend", typed, HERE / "model.rizz",
                        "-o", folder / "model"]
                baseline.run(args, cwd=ROOT)
                digest = baseline.sha(model)
                pinned_match = digest == result["pinned"]["generated_c_sha256"][perceus]
                if typed == "off" and not pinned_match:
                    raise RuntimeError(f"typed-off C differs from pinned baseline: {name}: {digest}")
                source = model.read_text()
                c = baseline.shapes(source)
                helpers = helper_shapes(source, c)
                if typed == "int" and not helpers:
                    raise RuntimeError(f"no raw integer helpers in {name}")
                if typed == "off" and helpers:
                    raise RuntimeError(f"unexpected raw helpers in {name}")
                binary, oracle = baseline.compile_native(cc, runtime, folder, model)
                digests, checks = check_oracle(oracle, a.oracle_iterations, name)
                oracles[name] = oracle
                result["variants"][name] = {
                    "perceus": perceus,
                    "typed_backend": typed,
                    "generated_c_sha256": digest,
                    "pinned_c_match": pinned_match,
                    "generated_c_bytes": model.stat().st_size,
                    "c": c,
                    "helper_count": len(helpers),
                    "helpers": helpers,
                    "o3": native_evidence(binary, c, helpers),
                    "oracle": digests,
                    "kernel_oracle": checks,
                    "oracle_o3": native_evidence(
                        oracle, {"kernel", "rizz_tb_chain", "rizz_tb_direct", "rizz_tb_wide_call"}, helpers),
                }
        digests = [v["oracle"] for v in result["variants"].values()]
        if any(d != digests[0] for d in digests):
            raise RuntimeError("semantic digest mismatch across compiler modes")
        if a.oracle_iterations == pinned["oracle_iterations"]:
            if any(digests[0] != pinned["variants"][m]["oracle"] for m in baseline.MODES):
                raise RuntimeError("semantic digest mismatch against pinned baseline")
        if a.timing:
            result["timing"] = measure(oracles, a)
    a.output.write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()

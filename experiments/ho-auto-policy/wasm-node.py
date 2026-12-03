#!/usr/bin/env python3
"""Generate actual C with the pinned compiler; verify counted Wasm with Node."""
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
COMPILER = ROOT / "_build/default/src/bin/main.exe"
EXPECTED = "b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798"
RUNTIME = ROOT / "src/runtime"
HEADER = HERE / "ho-auto.h"
MATRIX = ROOT / "experiments/list-performance/compiler-matrix.py"
spec = importlib.util.spec_from_file_location("matrix", MATRIX)
matrix = importlib.util.module_from_spec(spec)
spec.loader.exec_module(matrix)
CONFIGS = {
    "default": ["--reuse-mode", "eager", "--perceus", "off", "--typed-backend", "off", "--list-performance", "off"],
    "combined": ["--reuse-mode", "hybrid", "--perceus", "both-stores", "--typed-backend", "int", "--list-performance", "both"],
}
POLICIES = [(s, 1, m) for s in (0, 4) for m in ("auto", "0", "1")] + [(4, 0, "auto"), (4, 0, "0")]
CASES = {**matrix.ho.CASES, "controls": ["controls"]}
ENV = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_") and k != "EMCC_CFLAGS"}


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    assert sha(COMPILER) == EXPECTED
    output = {"compiler_sha256": sha(COMPILER), "header_sha256": sha(HEADER), "groups": {}, "commands": []}
    log = HERE / "wasm-node.log"
    log.write_text("")
    def run(*args):
        cmd = list(map(str, args))
        output["commands"].append(shlex.join(cmd))
        with log.open("a") as f:
            f.write("$ " + shlex.join(cmd) + "\n")
            p = subprocess.run(cmd, cwd=ROOT, env=ENV, text=True, stdout=subprocess.PIPE, stderr=f)
            if p.returncode:
                f.write(p.stdout)
                raise RuntimeError(f"exit {p.returncode}: {shlex.join(cmd)}")
        return p.stdout
    output["revision"] = run("git", "rev-parse", "HEAD").strip()
    output["emcc"] = run("emcc", "--version")
    output["node"] = run("node", "--version").strip()
    output["runtime_hashes"] = {p.name: sha(p) for p in sorted(RUNTIME.glob("*.h"))}
    refs = json.loads((ROOT/"experiments/destination-higher-order/counts.json").read_text())["results"]

    def group(name, cfg, src, host, cases, counted_runtime, tmp, dashboard=False):
        d = tmp / f"{name}-{cfg}"
        d.mkdir()
        model = d / "model.c"
        run(COMPILER, "--overwrite-stdpath", ROOT/"src/stdlib", *CONFIGS[cfg], "-o", d/"model", src)
        data = {"generated_c_sha256": sha(model), "source_sha256": sha(src), "host_sha256": sha(host), "variants": {}}
        output["groups"][f"{name}/{cfg}"] = data
        if dashboard:
            (d/"counted").mkdir()
            matrix.instrument(model, d/"counted/model.c")
            include = d/"counted"
            data["instrumented_c_sha256"] = sha(include/"model.c")
        else:
            include = d
        for scheduler, dest, mode in POLICIES:
            key = f"s{scheduler}-d{dest}-{mode}"
            binpath = d / (key + ".js")
            flags = ["-include", HEADER, f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={dest}",
                     "-DRZ_HEAP_DEFER_BLOCKS=0", "-DRZ_HEAP_STABLE_TAIL=0", "-DRZ_HEAP_CHANNEL_HEADS=0"]
            if mode != "auto":
                flags += [f"-DRZ_HEAP_DESTINATION_HO={mode}"]
            run("emcc", "-O2", "-std=c11", *flags, "-DRZ_HEAP_STATS",
                "-DDP_PROFILE" if dashboard else "-DDH_COUNT",
                "-I"+str(include), "-I"+str(counted_runtime), host,
                "-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sSTACK_SIZE=1048576",
                "-sALLOW_MEMORY_GROWTH=1", "-o", binpath)
            row = {"js_sha256": sha(binpath), "wasm_sha256": sha(binpath.with_suffix(".wasm")), "cases": {}}
            data["variants"][key] = row
            active_ho = (mode == "1" or (mode == "auto" and scheduler == 4)) and dest
            ref_mode = "ho" if active_ho else "direct" if dest else "off"
            for case, args in cases.items():
                result = json.loads(run("node", binpath, *args))
                if dashboard:
                    # The oracle checks every event; the retained fixture counts
                    # ordinary allocations, PAPs, RC, and scheduler operations.
                    assert result["step_ns"] == 0
                    assert result["teardown"]["signals"] == 0
                    for phase in ("setup", "events", "teardown"):
                        matrix.check_profile(result[phase]["profile"])
                    matrix.cleanup({"ordinary_alloc": 0, "pap_alloc": 0}, result["teardown"]["profile"]["counts"])
                else:
                    matrix.ho.verify(result, args, ref_mode)
                    matrix.ho.compare(result, refs[f"s{scheduler}-{case}"][ref_mode])
                row["cases"][case] = result
                if key != "s0-d1-auto":
                    matrix.compare(result, data["variants"]["s0-d1-auto"]["cases"][case])
            print(name, cfg, key, "passed", flush=True)
        for a, b in [("s4-d1-auto", "s4-d1-1"), ("s0-d1-auto", "s0-d1-0"), ("s4-d0-auto", "s4-d0-0")]:
            x, y = (data["variants"][k] for k in (a, b))
            assert x["wasm_sha256"] == y["wasm_sha256"], (name, cfg, a, b)
            assert x["cases"] == y["cases"], (name, cfg, a, b)

    try:
        with tempfile.TemporaryDirectory(prefix="ho-auto-wasm-") as td:
            tmp = Path(td)
            ho = ROOT/"experiments/destination-higher-order"
            for cfg in CONFIGS:
                group("higher-order", cfg, ho/"model.rizz", ho/"host.c", CASES, RUNTIME, tmp)
            # Same counted dashboard fixture used by compiler-matrix.py.
            fixtures = matrix.prepare("reactive", tmp)
            matrix.runtime(tmp/"runtime")
            for _, source, host, _, _, _, cases in fixtures:
                group("dashboard", "combined", source, host, cases, tmp/"runtime", tmp, dashboard=True)
    finally:
        assert sha(COMPILER) == EXPECTED
        (HERE/"wasm-node-results.json").write_text(json.dumps(output, indent=2)+"\n")


if __name__ == "__main__":
    main()

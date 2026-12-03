#!/usr/bin/env python3
"""Check automatic scalar continuations on the unchanged original regression fixture."""
import argparse
import gzip
import hashlib
import itertools
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
REV = "07cd28629c216d8244e5d52abdb98ba15a521766"
PIN = "2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb"
ORIGINAL = HERE.parent / "regression"
MIN, MAX = -(1 << 63), (1 << 63) - 1


def sha(data):
    return hashlib.sha256(data).hexdigest()


def digest(path):
    return sha(path.read_bytes())


def oracle():
    # Independent mathematical oracle. The C driver only supplies int64_t
    # values, reads boxed observations and checks ownership, not arithmetic.
    scenarios = [
        (0, 0, 1, [MIN, MAX, MIN, 0, -1, 1, 0, MAX]),
        (1, 1, -1, [MIN + 1, MAX - 1, -1, 0, 1, 1, -17, 23]),
        (-7, -5, 3, [-100, 100, 0, -1, 1, -123456789, 0, 123456789]),
        (8, -9, 0, [0, -9, 9, 0, -2, 2, -10000000000, 10000000000]),
        (MIN, MAX, MIN, [0, 1, 0, 1, 1, 0, 1, 0]),
        (MAX, MIN, 0, [-1, MIN, -2, -17, MIN + 1, -1, -1, -23]),
    ]
    out = []
    for trial, (a, b, m, inputs) in enumerate(scenarios):
        ticks = [(inputs[0], False)]
        for x in inputs[1:]:
            ticks.extend([(x, True), (x, False)])
        for tick, (x, updated) in enumerate(ticks):
            plus, minus, times = a + x, x - b, m * x
            assert all(MIN <= n <= MAX for n in (x, a, b, m, plus, minus, times))
            if tick == 0 or updated:
                out.append("\x1b[2;3H\x1b[4;5H")
            label = "managed:zero" if x == 0 else "managed:nonzero"
            eq = f"11{int(plus == minus)}{int(times == x)}"
            out.append(f"case {trial} tick {tick} updated {int(updated)} "
                       f"{x} {plus} {minus} {times} {plus} {plus} {label} {x} {plus} eq {eq}\n")
        out.append(f"escaped {trial} {a + inputs[0]}\n")
    out.append("retired heap=0 edges=0\n")
    return "".join(out)


def body(source, name):
    return re.search(rf"(?m)^rz_box_t {name}\([^\n]*\) \{{\n(.*?)^\}}", source, re.S | re.M)[1]


def shapes(source, mode, typed):
    helpers = sorted(re.findall(r"(?m)^static int64_t (rz_raw_\w+)\([^\n]*\) \{", source))
    expected = sorted(f"rz_raw_rizz_sc_{op}" for op in ("add", "sub", "mul")) if typed == "int" else []
    assert helpers == expected, helpers
    mappings = dict(re.findall(r"if \(fn == (rizz_\w+)\) return (\w+);", source.split("static rz_fun *rz_delay_fusion_target")[1].split("}")[0]))
    result = {}
    for op in ("add", "sub", "mul"):
        name = f"rizz_sc_{op}_map"
        formula = f"rizz_sc_{op}"
        code = body(source, name)
        if mode == "off":
            assert re.search(rf"rz_lift_c_fun\({formula}_ALL_OWNED\d+, 2, \(rz_box_t\[\]\)\{{rizz_cap\}}, 1\)", code)
            assert "rz_call(rizz_map, 2," in code
            result[op] = "formula PAP, generic map"
        else:
            clone = re.search(r"rz_call\((rizz_\w+_SCALAR_CONTINUATION\d+), 2, \(rz_box_t\[\]\)\{rizz_cap, rizz_s\}\)", code)[1]
            assert "rz_call(rizz_map," not in code and f"rz_lift_c_fun({formula}_" not in code
            clone_body = body(source, clone)
            assert f"rz_call({formula}, 2, (rz_box_t[]){{rizz_f, rizz_sig_head73}})" in clone_body
            assert "rz_apply1(" not in clone_body
            thunk = re.search(r"rz_lift_c_fun\((rizz_\w+_SCALAR_CONTINUATION_THUNK\d+), 2, \(rz_box_t\[\]\)\{rizz_f\}, 1\)", clone_body)[1]
            assert mappings[thunk] == clone
            assert f"rz_lift_c_fun({clone}, 2, (rz_box_t[]){{rizz_f}}, 1)" in body(source, thunk)
            result[op] = {"direct_formula": formula, "clone": clone, "captured_thunk": thunk, "certified_target": clone}
    clones = set(re.findall(r"(?m)^rz_box_t (rizz_\w+_SCALAR_CONTINUATION\d+)\([^\n]*\) \{", source))
    assert clones == ({m["clone"] for m in result.values()} if mode == "int" else set())
    setup = body(source, "rizz_sc_setup")
    assert setup.count("rz_call(rizz_map, 2,") == 4
    assert "rz_lift_c_fun(rizz_sc_label_ALL_OWNED" in setup
    assert "rz_lift_c_fun(rizz_sc_add_ALL_OWNED" in setup
    assert "rz_lift_c_fun(rizz_sc_effect_ALL_OWNED" in setup
    assert setup.count("(rz_box_t[]){rizz_f, rizz_source}") == 2
    return {"helpers": helpers, "maps": result}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, required=True)
    p.add_argument("--evidence", type=Path, required=True)
    p.add_argument("--cc", default="gcc")
    p.add_argument("--emcc", default="emcc")
    p.add_argument("--node", default="node")
    args = p.parse_args()
    compiler, evidence = args.compiler.resolve(), args.evidence.resolve()
    assert digest(compiler) == PIN
    evidence.mkdir(parents=True, exist_ok=False)
    expected = oracle()
    (evidence / "oracle.txt").write_text(expected)
    report = {"revision": REV, "compiler_sha256": PIN, "oracle_sha256": sha(expected.encode()),
              "commands": [], "source_variants": [], "rows": []}
    env = dict((k, v) for k, v in os.environ.items() if not k.startswith("RIZZO_"))
    env.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1",
               UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")

    report["environment"] = {k: env[k] for k in ("ASAN_OPTIONS", "UBSAN_OPTIONS")}

    def run(argv, cwd=ROOT):
        argv = list(map(str, argv))
        proc = subprocess.run(argv, cwd=cwd, env=env, text=True, capture_output=True)
        report["commands"].append(dict(argv=argv, cwd=str(cwd), exit=proc.returncode,
                                       stdout=proc.stdout, stderr=proc.stderr))
        if proc.returncode or proc.stderr:
            raise RuntimeError(f"{argv}: {proc.returncode}\n{proc.stdout}{proc.stderr}")
        return proc.stdout

    try:
        report["toolchain"] = {tool: run([exe, "--version"]).splitlines()[0]
                               for tool, exe in (("cc", args.cc), ("emcc", args.emcc), ("node", args.node))}
        with tempfile.TemporaryDirectory(prefix="rizzo-scalar-regression-") as temporary:
            tmp = Path(temporary)
            # Only read local immutable revision. All compiler and runtime
            # files, generated source, and binaries live in scratch.
            archive = subprocess.check_output(["git", "-C", os.environ["ORIGINAL_REPO"], "archive", REV, "src/runtime", "src/stdlib",
                                               "experiments/ho-auto-policy/ho-auto.h"], cwd=ROOT)
            report["archive_sha256"] = sha(archive)
            subprocess.run(["tar", "-x", "-C", tmp], input=archive, check=True)
            pin = tmp / "_build/default/src/bin/main.exe"
            pin.parent.mkdir(parents=True)
            shutil.copy2(compiler, pin)
            assert digest(pin) == PIN
            runtime, stdlib = tmp / "src/runtime", tmp / "src/stdlib"
            ho = tmp / "experiments/ho-auto-policy/ho-auto.h"
            report["input_hashes"] = {
                str(path.relative_to(tmp)): digest(path) for path in [*sorted(runtime.rglob("*")),
                    *sorted(stdlib.rglob("*")), ho] if path.is_file()}
            report["test_hashes"] = {name: digest(ORIGINAL / name) for name in ("model.rizz", "driver.c", "run.py")}
            report["runner_sha256"] = digest(HERE / "run.py")
            original = (ORIGINAL / "model.rizz").read_bytes()
            for mode, typed in itertools.product(("off", "int"), ("off", "int")):
                folder = tmp / f"{mode}-{typed}"
                folder.mkdir()
                fixture = folder / "model.rizz"
                fixture.write_bytes(original)
                run([pin, "--overwrite-stdpath", stdlib, "--reuse-mode", "hybrid",
                     "--perceus", "off", "--list-performance", "both", "--typed-backend", typed, "--scalar-continuations", mode,
                     fixture, "-o", folder / "model"])
                gen = folder / "model.c"
                report["source_variants"].append(dict(mode=mode, typed=typed,
                    fixture_sha256=digest(fixture), generated_sha256=digest(gen),
                    shapes=shapes(gen.read_text(), mode, typed)))
                (evidence / f"{mode}-{typed}.c.gz").write_bytes(gzip.compress(gen.read_bytes(), mtime=0))
                for platform, sched, fusion in itertools.product(("wasm",), (0, 4), (0, 1)):
                    label = f"{mode}-{typed}-{platform}-s{sched}-f{fusion}"
                    flags = ["-DRZ_HEAP_STATS", f"-DRZ_HEAP_SCHEDULER={sched}", "-DRZ_HEAP_DESTINATION=1",
                             f"-DRZ_HEAP_DEFER_BLOCKS={int(sched == 4)}",
                             f"-DRZ_HEAP_STABLE_TAIL={2 if sched == 4 else 0}", "-DRZ_HEAP_CHANNEL_HEADS=0",
                             f"-DRZ_HEAP_DELAY_FUSION={fusion}", "-include", ho,
                             f"-I{runtime}", f"-I{folder}", ORIGINAL / "driver.c"]
                    binary = folder / (label + (".js" if platform == "wasm" else ""))
                    if platform == "native":
                        run([args.cc, "-std=gnu11", "-O0", "-g", "-fsanitize=address,undefined",
                             "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie",
                             *flags, "-o", binary, "-lm"])
                        files = [binary]
                        stdout = run([binary])
                    else:
                        run([args.emcc, "-O1", "-g", "-sASSERTIONS=1", "-sEXIT_RUNTIME=1",
                             "-sENVIRONMENT=node", *flags, "-o", binary])
                        files = [binary, binary.with_suffix(".wasm")]
                        stdout = run([args.node, binary])
                    actual, sep, hits = stdout.rpartition("fusion hits=")
                    assert sep and re.fullmatch(r"\d+\n", hits)
                    assert actual == expected, label
                    assert int(hits) == (336 if fusion else 0), label
                    report["rows"].append(dict(label=label, mode=mode, typed=typed, platform=platform,
                        scheduler=sched, fusion=fusion, fusion_hits=int(hits), output_sha256=sha(actual.encode()),
                        artifacts={file.name: digest(file) for file in files}))
                    print(f"PASS {label}, fusion hits={int(hits)}", flush=True)
        assert len(report["rows"]) == 16
        report["status"] = "PASS"
        print("PASS 16 rows, exactly matching the independent oracle", flush=True)
    finally:
        (evidence / "report.json.gz").write_bytes(gzip.compress(json.dumps(report, indent=2).encode(), mtime=0))


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Native sanitizer and Node Wasm differential, with independent exact stdout oracle."""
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
REV = "0bb98410bead0d1cee9c32349e287b16160a2654"
PIN = "26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769"
HEAP_PIN = "5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc"
MIN, MAX = -(1 << 63), (1 << 63) - 1


def sha(data):
    return hashlib.sha256(data).hexdigest()


def digest(path):
    return sha(path.read_bytes())


def ctor(tag, rc, *fields):
    return f"ctor({tag}, ref: {rc}) {{ " + ", ".join(map(str, fields)) + "}"


def pap(rc):
    return f"pap(ref: {rc}, arity: 2, applied_vars: 1)"


def signal(rc, head, tail, updated):
    return f"signal(ref: {rc}, head: {head}, tail: {tail}, updated: {int(updated)})"


def oracle():
    # Describe the public print representation using Rizzo's ordinary tags,
    # independent of allocator addresses and of the patched runtime.
    out = []
    def shells(channel, value, source_rc, updated, held=None):
        counts = [1 + (i == held) for i in range(4)]
        src = signal(source_rc, value, ctor(6, 1, ctor(0, 1, pap(1)), ctor(1, 2, channel)), updated)
        delay = ctor(0, counts[1], pap(counts[2]))
        tail = ctor(2, counts[3], src)
        app = ctor(6, counts[0], delay, tail)
        return app, delay, pap(counts[2]), tail
    def report(label, c, value, source_rc, updated, held=None):
        app = shells(c, value, source_rc, updated, held)[0]
        out.append(f"{label} source_rc={source_rc} eq=100 heap=2 " +
                   signal(1, value + 7, app, updated) + "\n")
    for held in range(4):
        c = 2 + held * 2
        report("held-before", c, -5, 2, False, held)
        source_rc = 3 if held in (0, 3) else 2
        report("held-after", c, 12, source_rc, True)
        out.append(f"old shell {held} {shells(c, 12, source_rc, True)[held]}\n")
        report("released", c, -9, 2, True)
    cases = [(0, [MIN, MAX, -1]), (MIN, [0, 1, MAX]), (MAX, [0, -1, MIN]),
             (1, [MIN, MAX - 1, 0]), (-1, [MAX, MIN + 1, 0])]
    for i, (cap, inputs) in enumerate(cases):
        for j, x in enumerate(inputs):
            y = cap + x
            assert MIN <= y <= MAX
            out.append(f"boundary {i} {j} {x} {y} {y}\n")
    a, b, active, old = 1, 10, 0, 1
    for i, (channel, value) in enumerate([("a", 2), ("b", 20), ("sw", 1), ("a", 3),
                                          ("b", 30), ("sw", 0), ("a", 4)]):
        updated = channel == "sw" or channel == ("b" if active else "a")
        if channel == "a":
            a = value
        elif channel == "b":
            b = value
        else:
            active = value
        head = b if active else a
        assert updated or head == old
        old = head
        out.append(f"switch {i} active={active} updated={int(updated)} {head} {head+7} {head+107}\n")
    state = 1
    def draw():
        nonlocal state
        state ^= (state << 13) & ((1 << 64) - 1)
        state ^= state >> 7
        state ^= (state << 17) & ((1 << 64) - 1)
        return state % 1000000
    out.append(f"\x1b[2;3Hfallback initial 11 {draw()+2}\n")
    for j, x in enumerate((5, 6)):
        out.append(f"\x1b[2;3Hfallback tick {j} {x+9} 6 5 {draw()+x}\n")
    out.append("escaped 132\n")
    state = 1
    first, second = draw(), draw()
    assert (first, second) == (269761, 853505)
    out.append(f"shared draws {first} {second} state={state}\n")
    out.append("retired heap=0 edges=0\n")
    return "".join(out)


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
    assert digest(ROOT / "src/runtime/heap.h") == HEAP_PIN
    evidence.mkdir(parents=True, exist_ok=False)
    expected = oracle()
    (evidence / "oracle.txt").write_text(expected)
    report = {"revision": REV, "compiler_sha256": PIN, "heap_sha256": HEAP_PIN,
              "oracle_sha256": sha(expected.encode()), "commands": [], "source_variants": [], "rows": []}
    env = {k: v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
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
        with tempfile.TemporaryDirectory(prefix="rizzo-tail-regression-") as temporary:
            tmp = Path(temporary)
            runtime, stdlib = tmp / "src/runtime", tmp / "src/stdlib"
            shutil.copytree(ROOT / "src/runtime", runtime)
            shutil.copytree(ROOT / "src/stdlib", stdlib)
            assert digest(runtime / "heap.h") == HEAP_PIN
            ho = tmp / "ho-auto.h"
            shutil.copy2(ROOT / "experiments/ho-auto-policy/ho-auto.h", ho)
            pin = tmp / "_build/default/src/bin/main.exe"
            pin.parent.mkdir(parents=True)
            shutil.copy2(compiler, pin)
            assert digest(pin) == PIN
            report["input_hashes"] = {str(f.relative_to(tmp)): digest(f) for f in
                [*sorted(runtime.rglob("*")), *sorted(stdlib.rglob("*")), ho] if f.is_file()}
            report["test_hashes"] = {name: digest(HERE / name) for name in ("model.rizz", "driver.c", "run.py")}
            for mode in ("off", "int"):
                folder = tmp / mode
                folder.mkdir()
                fixture = folder / "model.rizz"
                shutil.copy2(HERE / "model.rizz", fixture)
                run([pin, "--overwrite-stdpath", stdlib, "--reuse-mode", "hybrid",
                     "--perceus", "off", "--list-performance", "both", "--typed-backend", "off",
                     "--scalar-continuations", mode, fixture, "-o", folder / "model"])
                gen = folder / "model.c"
                source = gen.read_text()
                mappings = re.findall(r"if \(fn == (\w+)\) return (\w+);",
                                      source.split("static rz_fun *rz_tail_replacement_formula")[1].split("}")[0]) if "static rz_fun *rz_tail_replacement_formula" in source else []
                assert mappings == ([("rizz_map_SCALAR_CONTINUATION_THUNK0", "rizz_tr_add")] if mode == "int" else [])
                assert ("#define RZ_TAIL_REPLACEMENT_METADATA 1" in source) == (mode == "int")
                assert ("rizz_map_SCALAR_CONTINUATION0" in source) == (mode == "int")
                assert "return fn == rizz_tr_apply;" in source
                report["source_variants"].append(dict(mode=mode, generated_sha256=digest(gen),
                                                       replacement_mappings=mappings))
                (evidence / f"{mode}.c.gz").write_bytes(gzip.compress(gen.read_bytes(), mtime=0))
                for platform, sched, dest, fusion, tail in itertools.product(("native", "wasm"), (0, 4), (0, 1), (0, 1), (0, 1)):
                    label = f"{mode}-{platform}-s{sched}-d{dest}-f{fusion}-t{tail}"
                    flags = ["-DRZ_HEAP_STATS", f"-DTEST_SCALAR={int(mode == 'int')}",
                             f"-DRZ_HEAP_SCHEDULER={sched}", f"-DRZ_HEAP_DESTINATION={dest}",
                             f"-DRZ_HEAP_DEFER_BLOCKS={int(sched == 4)}",
                             f"-DRZ_HEAP_STABLE_TAIL={2 if sched == 4 else 0}", "-DRZ_HEAP_CHANNEL_HEADS=0",
                             f"-DRZ_HEAP_DELAY_FUSION={fusion}", f"-DRZ_HEAP_TAIL_REPLACEMENT={tail}",
                             "-include", ho, f"-I{runtime}", f"-I{folder}", HERE / "driver.c"]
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
                    actual, sep, hits = stdout.rpartition("replacement hits=")
                    assert sep and re.fullmatch(r"\d+\n", hits)
                    if actual != expected:
                        import difflib
                        raise AssertionError(label + "\n" + "".join(difflib.unified_diff(expected.splitlines(True), actual.splitlines(True))))
                    assert int(hits) == (38 if mode == "int" and dest and tail else 0), label
                    report["rows"].append(dict(label=label, mode=mode, platform=platform, scheduler=sched,
                        destination=dest, fusion=fusion, tail=tail, replacement_hits=int(hits),
                        output_sha256=sha(actual.encode()), artifacts={file.name: digest(file) for file in files}))
                    print(f"PASS {label} replacement hits={int(hits)}", flush=True)
        assert len(report["rows"]) == 64
        report["status"] = "PASS"
    finally:
        (evidence / "report.json.gz").write_bytes(gzip.compress(json.dumps(report, indent=2).encode(), mtime=0))


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Run finite compiled-C continuation ownership checks with the pinned executable.

No Dune build, timing, or modification of product sources. All commands and
their outputs are retained in the evidence directory, with SHA-256 witnesses.
"""
import argparse
import gzip
import hashlib
from itertools import product
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
COMPILER_PIN = "5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b"
BACKEND_PIN = "d983a06fadc8787c671ad8331bf59033ce86545acf5b2eb78a3cf579d08c3819"
HEAP_PIN = "595705f526b78b5f1c8019664dbe8efd978fa0cd521b551af132dae946a57df7"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def metadata(source):
    block = re.search(r"static rz_fun \*rz_delay_fusion_target\(rz_fun \*fn\) \{\n(.*?)\n\}", source, re.S)
    assert block
    mappings = dict(re.findall(r"if \(fn == (\w+)\) return (\w+);", block[1]))
    cases = {}
    # Inspect the actual thunk entry referenced in each generated root,
    # including the independently certified body and its all-owned wrapper.
    expected = {
        "fresh": ["fuse_int"],
        "string_root": ["fuse_string"],
        "list_root": ["fuse_list"],
        "shared_root": ["fuse_shared"],
        "order": ["fuse_draw_target", None],
        "effect": [None, None],
        "ostar": [None, None],
        "unknown": [None],
        "under": [None, None],
        "nested": [None, "fuse_int"],
        "nested_unknown": [None, "fuse_int"],
        "ho_root": ["fuse_ho_apply"],
    }
    for root, expected_targets in expected.items():
        body = re.search(rf"(?m)^rz_box_t rizz_fuse_{root}\([^\n]+\) \{{\n(.*?)^\}}", source, re.S | re.M)[1]
        entries = re.findall(r"rz_lift_c_fun\((rizz_thunk_\w+), (\d+),", body)
        assert len(entries) == len(expected_targets), (root, entries)
        cases[root] = []
        for (entry, arity), target in zip(entries, expected_targets):
            actual = mappings.get(entry)
            if target:
                assert arity == "2" and actual is not None
                assert re.fullmatch(rf"rizz_{target}(?:_ALL_OWNED\d+)?", actual), (root, entry, actual)
                unwrapped = re.sub(r"_ALL_OWNED\d+$", "", entry)
                assert unwrapped != entry and mappings[unwrapped] == actual
            else:
                assert actual is None, (root, entry, actual)
            cases[root].append({"entry": entry, "arity": int(arity), "target": actual})
    assert "return fn == rizz_fuse_ho_apply;" in source
    return {"mapping": mappings, "root_checks": cases}


def compare(off, on):
    pattern = re.compile(r"event (\S+) fusion=(\d+) malloc=(\d+) attempts=(\d+) destination=(\d+)")
    counts = []
    assert len(off.splitlines()) == len(on.splitlines())
    for before, after in zip(off.splitlines(), on.splitlines()):
        a, b = pattern.fullmatch(before), pattern.fullmatch(after)
        if a is None:
            # Includes exact printed values, object layout and retirement.
            assert before == after, (before, after)
        else:
            assert b and a[1] == b[1] and a[2] == "0"
            assert a[4] == b[4] and a[5] == b[5]
            saved = int(a[3]) - int(b[3])
            assert saved == int(b[2]), (before, after)
            counts.append({"event": a[1], "hits": int(b[2]), "malloc_saved": saved})
    assert sum(row["hits"] for row in counts) >= 10
    assert off.endswith("retired heap=0 edges=0\nPASS\n")
    return counts


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, required=True)
    p.add_argument("--evidence", type=Path, required=True)
    p.add_argument("--cc", default="cc")
    p.add_argument("--emcc", default="emcc")
    p.add_argument("--node", default="node")
    args = p.parse_args()
    compiler = args.compiler.resolve()
    evidence = args.evidence.resolve()
    evidence.mkdir(parents=True, exist_ok=False)
    assert digest(compiler) == COMPILER_PIN
    assert digest(ROOT / "src/lib/backend_c.ml") == BACKEND_PIN
    assert digest(ROOT / "src/runtime/heap.h") == HEAP_PIN
    report = {"compiler_sha256": COMPILER_PIN, "backend_sha256": BACKEND_PIN,
              "heap_sha256": HEAP_PIN, "commands": [], "variants": [], "pair_checks": []}
    env = os.environ | {"ASAN_OPTIONS": "detect_leaks=1:halt_on_error=1",
                        "UBSAN_OPTIONS": "halt_on_error=1:print_stacktrace=1"}

    def run(command, cwd=ROOT):
        command = list(map(str, command))
        completed = subprocess.run(command, cwd=cwd, env=env, text=True,
                                   stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        entry = {"argv": command, "cwd": str(cwd), "exit": completed.returncode,
                 "stdout": completed.stdout, "stderr": completed.stderr}
        report["commands"].append(entry)
        if completed.returncode != 0 or completed.stderr:
            raise RuntimeError(f"{command}: {completed.returncode}\n{completed.stdout}{completed.stderr}")
        return completed.stdout

    try:
        report["toolchain"] = {tool: run([exe, "--version"]).splitlines()[0]
                               for tool, exe in (("cc", args.cc), ("emcc", args.emcc), ("node", args.node))}
        report["source_hashes"] = {
            str(path.relative_to(ROOT)): digest(path)
            for path in [HERE / "regression.rizz", HERE / "regression.c", HERE / "run.py",
                         *sorted((ROOT / "src/runtime").glob("*.h")),
                         *sorted((ROOT / "src/stdlib").rglob("*.rizz"))]
        }
        with tempfile.TemporaryDirectory(prefix="rizzo-delay-regression-") as temporary:
            tmp = Path(temporary)
            runtime = tmp / "src/runtime"
            stdlib = tmp / "src/stdlib"
            shutil.copytree(ROOT / "src/runtime", runtime)
            shutil.copytree(ROOT / "src/stdlib", stdlib)
            pin = tmp / "_build/default/src/bin/main.exe"
            pin.parent.mkdir(parents=True)
            shutil.copy2(compiler, pin)
            assert digest(pin) == COMPILER_PIN
            assert digest(runtime / "heap.h") == HEAP_PIN
            # Compile from the pinned executable and immutable local runtime.
            generated = tmp / "regression-generated.c"
            run([pin, "--overwrite-stdpath", stdlib, "--print-ast:rc",
                 HERE / "regression.rizz", "-o", generated.with_suffix("")])
            report["generated_c_sha256"] = digest(generated)
            report["metadata"] = metadata(generated.read_text())
            (evidence / "generated.c.gz").write_bytes(gzip.compress(generated.read_bytes(), mtime=0))
            outputs = {}
            for platform, scheduler, dest, ho, fusion in product(
                    ("native", "wasm"), (0, 4), (0, 1), (0, 1), (0, 1)):
                flags = ["-DRZ_HEAP_STATS", f"-DRZ_HEAP_SCHEDULER={scheduler}",
                         f"-DRZ_HEAP_DESTINATION={dest}", f"-DRZ_HEAP_DESTINATION_HO={ho}",
                         f"-DRZ_HEAP_DELAY_FUSION={fusion}"]
                common = [*flags, "-I" + str(tmp), "-I" + str(runtime), HERE / "regression.c"]
                label = f"{platform}-s{scheduler}-d{dest}-ho{ho}-f{fusion}"
                binary = tmp / (label + (".js" if platform == "wasm" else ""))
                if platform == "native":
                    run([args.cc, "-O0", "-g", "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
                         "-fno-omit-frame-pointer", "-fno-pie", "-no-pie", *common, "-o", binary, "-lm"])
                    files = {binary.name: digest(binary)}
                    stdout = run([binary])
                else:
                    run([args.emcc, "-O1", "-g", "-sASSERTIONS=1", "-sEXIT_RUNTIME=1",
                         "-sENVIRONMENT=node", *common, "-o", binary])
                    files = {file.name: digest(file) for file in (binary, binary.with_suffix(".wasm"))}
                    stdout = run([args.node, binary])
                assert stdout.endswith("retired heap=0 edges=0\nPASS\n"), stdout
                outputs[(platform, scheduler, dest, ho, fusion)] = stdout
                report["variants"].append({"label": label, "flags": flags, "artifact_sha256": files,
                                           "output_sha256": hashlib.sha256(stdout.encode()).hexdigest()})
                print(f"PASS {label}", flush=True)
                if fusion:
                    counts = compare(outputs[(platform, scheduler, dest, ho, 0)], stdout)
                    report["pair_checks"].append({"label": label, "event_counts": counts})
            # Across all variants the checked values and retirement must be identical,
            # not merely identical within each fusion pair.
            values = {tuple(line for line in stdout.splitlines() if line.startswith(("value ", "retired ")))
                      for stdout in outputs.values()}
            assert len(values) == 1
            report["status"] = "PASS"
            print(f"PASS {len(report['variants'])} variants; {len(report['pair_checks'])} allocation/layout comparisons", flush=True)
    finally:
        (evidence / "report.json").write_text(json.dumps(report, indent=2) + "\n")


if __name__ == "__main__":
    main()

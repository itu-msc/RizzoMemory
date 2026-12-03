#!/usr/bin/env python3
"""Bounded native sanitizer and Node Wasm oracle comparison, no timing."""
import argparse
import ast
import gzip
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
EXP = HERE.parents[1]
sys.path.insert(0, str(EXP / "profile-correctness"))
import run as correctness
from reference import validate_reference

candidate = correctness.candidate
CASES = ("capture", "pure-string", "pure-structures", "reactive-history",
         "reactive-switch", "output_ho")
POLICIES = {"default": "candidate-default", "lean": "lean-ready"}
FLAGS = {
    "sanitize": ["-O1", "-std=gnu11", "-g", "-fno-omit-frame-pointer",
                 "-fsanitize=address,undefined", "-fno-sanitize-recover=all", "-no-pie"],
    "wasm": ["-O2", "-std=gnu11", "-sENVIRONMENT=node", "-sEXIT_RUNTIME=1",
             "-sALLOW_MEMORY_GROWTH=1"],
}
SAN_ENV = {"ASAN_OPTIONS": "detect_leaks=1:halt_on_error=1",
           "UBSAN_OPTIONS": "halt_on_error=1:print_stacktrace=1"}
BYTE_FIELDS = {"malloc_requested_bytes", "free_requested_bytes", "realloc_old_bytes",
               "realloc_new_bytes", "live_requested_bytes", "peak_requested_bytes", "pap_bytes"}


def load_modifier():
    # Reuse only declarations. count.py's top-level code would rerun counts
    # and overwrite its existing evidence.
    tree = ast.parse((HERE / "count.py").read_text())
    selected = [node for node in tree.body
                if (isinstance(node, ast.Assign)
                    and len(node.targets) == 1
                    and isinstance(node.targets[0], ast.Name)
                    and node.targets[0].id == "hist")
                or (isinstance(node, ast.FunctionDef)
                    and node.name in {"modify", "check_delta"})]
    assert len(selected) == 3
    namespace = {}
    exec(compile(ast.Module(body=selected, type_ignores=[]), str(HERE / "count.py"), "exec"),
         namespace)
    return namespace["modify"], namespace["check_delta"]


def compare_logical(native, wasm):
    assert len(native) == len(wasm)
    for a, b in zip(native, wasm):
        assert {k: v for k, v in a.items() if k != "profile"} == {
            k: v for k, v in b.items() if k != "profile"}
        ac, bc = a["profile"]["counts"], b["profile"]["counts"]
        assert ac.keys() == bc.keys()
        assert {k: v for k, v in ac.items() if k not in BYTE_FIELDS} == {
            k: v for k, v in bc.items() if k not in BYTE_FIELDS}
        assert sorted(a["profile"]["apply_histogram"]) == sorted(b["profile"]["apply_histogram"])


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archives", required=True, type=Path)
    p.add_argument("--work", required=True, type=Path)
    p.add_argument("--output", required=True, type=Path)
    a = p.parse_args()
    archives, work, output = (x.resolve() for x in (a.archives, a.work, a.output))
    assert not work.exists() and not output.exists()
    work.mkdir()
    archive = archives / "966f97f"
    countfile = HERE / "counts.json.gz"
    with gzip.open(countfile, "rt") as f:
        counts = json.load(f)
    env = {k: v for k, v in os.environ.items() if not k.startswith(("RIZZO_", "RZ_HEAP_"))}
    result = {"status": "running", "commands": [], "hashes": {}, "rows": {},
              "counts_sha256": candidate.sha(countfile), "work": str(work),
              "policies": POLICIES, "cases": CASES, "targets": list(FLAGS)}

    def run(cmd, cwd=work, overrides=None, clean_stderr=False):
        cmd = list(map(str, cmd))
        record = {"argv": cmd, "cwd": str(cwd), "environment_overrides": overrides or {}}
        result["commands"].append(record)
        proc = subprocess.run(cmd, cwd=cwd, env={**env, **(overrides or {})},
                              stdin=subprocess.DEVNULL, capture_output=True, timeout=180)
        record.update(returncode=proc.returncode, stdout=proc.stdout.decode(errors="replace"),
                      stderr=proc.stderr.decode(errors="replace"))
        assert proc.returncode == 0, (cmd, record["stderr"])
        if clean_stderr:
            assert not proc.stderr, (cmd, record["stderr"])
        return proc.stdout

    def old_hash(suffix):
        matches = [v for k, v in counts["hashes"].items() if k.endswith("/" + suffix)]
        assert len(matches) == 1, suffix
        return matches[0]

    try:
        reference = validate_reference(archives, json.loads((archives / "build-reference.json").read_text()),
                                       "966f97f")
        assert reference["compiler_sha256"] == counts["compiler_sha256"]
        assert reference["commit"] == counts["pin"]
        result["reference"] = reference
        for path in (Path(__file__), HERE / "count.py", EXP / "profile-correctness/run.py",
                     EXP / "profile-correctness/corpus.h", EXP / "research-candidate/runner.py",
                     EXP / "research-candidate/metrics.h", correctness.HO_HEADER):
            result["hashes"][str(path)] = candidate.sha(path)
        for tool in ("cc", "emcc", "node"):
            run([tool, "--version"])
        modify, check_delta = load_modifier()
        runtimes = {}
        for counted in (False, True):
            for transfer in (False, True):
                name = f"runtime-{int(counted)}-{int(transfer)}"
                d = work / name
                if counted:
                    candidate.instrument_runtime(archive / "src/runtime", d)
                else:
                    shutil.copytree(archive / "src/runtime", d)
                modify(d, counted, transfer)
                hashes = candidate.hashes(d)
                assert hashes == old_hash(name), name
                result["hashes"][name] = hashes
                runtimes[counted, transfer] = d
        shutil.copyfile(EXP / "profile-correctness/corpus.h", work / "corpus.h")
        for policy, variant in POLICIES.items():
            _, opts, flags, config = correctness.VARIANTS[variant]
            for case in CASES:
                source = HERE / case if case == "capture" else EXP / "profile-correctness/fixtures" / case
                src, host, expected_file = (source.with_suffix(s) for s in (".rizz", ".c", ".expected"))
                for path in (src, host, expected_file):
                    result["hashes"][str(path)] = candidate.sha(path)
                expected = expected_file.read_bytes()
                model = work / f"{policy}-{case}"
                model.mkdir()
                run([reference["compiler"], *opts, "--overwrite-stdpath", archive / "src/stdlib",
                     src, "-o", model / "model"], archive)
                (model / "counted").mkdir()
                candidate.generated(model / "model.c", model / "counted/model.c")
                assert candidate.sha(model / "model.c") == old_hash(f"{policy}-{case}/model.c")
                for path in (model / "model.c", model / "counted/model.c"):
                    result["hashes"][str(path)] = candidate.sha(path)
                for target, target_flags in FLAGS.items():
                    row = result["rows"][f"{policy}/{case}/{target}"] = {"runs": {}}
                    for transfer in (False, True):
                        for counted in (False, True):
                            kind = f"{int(counted)}-{int(transfer)}"
                            binary = work / f"{target}-{policy}-{case}-{kind}"
                            if target == "wasm":
                                binary = binary.with_suffix(".cjs")
                            run(["cc" if target == "sanitize" else "emcc", *target_flags, *flags,
                                 *(["-DDP_PROFILE", "-DRZ_HEAP_STATS"] if counted else []),
                                 "-I", runtimes[counted, transfer],
                                 "-I", model / "counted" if counted else model,
                                 "-I", work, host, "-o", binary, "-lm"])
                            result["hashes"][str(binary)] = candidate.sha(binary)
                            if target == "wasm":
                                wasm = binary.with_suffix(".wasm")
                                result["hashes"][str(wasm)] = candidate.sha(wasm)
                            stdout = run([*(["node"] if target == "wasm" else []), binary],
                                         overrides=SAN_ENV if target == "sanitize" else None,
                                         clean_stderr=True)
                            semantic, snaps = correctness.split_stdout(stdout, counted)
                            assert semantic == expected, (policy, case, target, kind)
                            if counted:
                                correctness.check_resources(snaps, config)
                                original = counts["cases"][f"{policy}/{case}"][str(transfer)]
                                if target == "sanitize":
                                    assert snaps == original, (policy, case, target, kind)
                                else:
                                    compare_logical(original, snaps)
                                if policy == "lean" and case == "output_ho":
                                    assert (snaps[-2]["destination_attempts"], snaps[-2]["destination_hits"],
                                            snaps[-2]["profile"]["counts"]["ho_forward"]) == (2, 1, 2)
                            row["runs"][kind] = {"semantic_stdout": semantic.decode(), "resources": snaps,
                                                 "binary": str(binary)}
                    base = row["runs"]["1-0"]["resources"][-1]["profile"]
                    transfer = row["runs"]["1-1"]["resources"][-1]["profile"]
                    row["delta"] = check_delta(base, transfer)
                    assert row["delta"] == counts["cases"][f"{policy}/{case}"]["delta"]
                    row["status"] = "pass"
                    print(f"PASS {policy}/{case}/{target}", flush=True)
        result["status"] = "pass"
    except Exception as exc:
        result["status"] = "failed"
        result["failure"] = repr(exc)
        raise
    finally:
        assert candidate.sha(countfile) == result["counts_sha256"]
        with gzip.open(output, "xt") as f:
            json.dump(result, f, indent=2)
            f.write("\n")


if __name__ == "__main__":
    main()

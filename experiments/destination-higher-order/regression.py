#!/usr/bin/env python3
"""Compile the regression fixture, run sanitized variants, and compare ordinary frames."""
import argparse
import difflib
import hashlib
import json
import os
from pathlib import Path
import re
import resource
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]


def run(args, **kwargs):
    result = subprocess.run([str(a) for a in args], cwd=ROOT, text=True,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE, **kwargs)
    if result.returncode or result.stderr:
        raise RuntimeError(f"{args}: exit={result.returncode}\n{result.stdout}{result.stderr}")
    return result.stdout


def digest(data):
    return hashlib.sha256(data).hexdigest()


def ordinary_stack(path):
    rows = {}
    for line in path.read_text().splitlines():
        location, size, kind = line.split("\t")
        fn = location.rsplit(":", 1)[1]
        if ("ordinary" in fn or fn in ("rz_apply1", "rz_apply1_destination", "rz_call", "main")):
            rows[fn] = {"bytes": int(size), "kind": kind}
    return rows


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--compiler", type=Path, default=ROOT / "_build/default/src/bin/main.exe")
    p.add_argument("--baseline-c", type=Path,
                   help="Optional C produced from the unchanged fixture by the pre-HO compiler")
    p.add_argument("--cc", default="cc")
    p.add_argument("--output", type=Path, required=True)
    args = p.parse_args()
    env = os.environ | {"ASAN_OPTIONS": "detect_leaks=1:halt_on_error=1",
                        "UBSAN_OPTIONS": "halt_on_error=1"}
    report = {"revision": run(["git", "rev-parse", "HEAD"]).strip(),
              "cc": run([args.cc, "--version"]).splitlines()[0],
              "fixture_sha256": {name: digest((HERE / name).read_bytes())
                                 for name in ("regression.rizz", "regression.c")},
              "sanitized": [], "ordinary": []}
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-regression-") as d:
        d = Path(d)
        generated = d / "regression-generated.c"
        run([args.compiler.resolve(), "--print-ast:rc", HERE / "regression.rizz",
             "-o", generated.with_suffix("")])
        src = generated.read_text()
        meta = re.findall(
            r"(?m)^#if (?:defined\(RZ_HEAP_DESTINATION\) && defined\(RZ_HEAP_DESTINATION_HO\) && )?RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO\n"
            r"(?:#define RZ_DESTINATION_HO_ADAPTERS 1\n|"
            r"static bool rz_destination_is_adapter\(rz_fun \*fn\) \{\n[^\n]+\n\}\n)"
            r"#endif\n(?:\n(?=rz_box_t))?", src)
        assert len(meta) == 2, meta
        assert "fn == rizz_ho_apply || fn == rizz_ho_finish_partial || fn == rizz_ho_wrapper" in meta[1]
        unmarked = src
        for block in meta:
            unmarked = unmarked.replace(block, "", 1)
        report["generated_c"] = {"sha256": digest(src.encode()), "metadata": meta}
        if args.baseline_c:
            baseline = args.baseline_c.read_text()
            assert unmarked == baseline, "C differs outside adapter metadata"
            report["generated_c"].update(
                baseline_sha256=digest(baseline.encode()), metadata_only=True,
                diff="".join(difflib.unified_diff(baseline.splitlines(True), src.splitlines(True),
                                                fromfile="baseline.c", tofile=generated.name)))

        def compile_variant(sched, dest, ho, heads=0, tail=0, sanitizer=True):
            flags = [f"-DRZ_HEAP_SCHEDULER={sched}", f"-DRZ_HEAP_DESTINATION={dest}",
                     f"-DRZ_HEAP_DESTINATION_HO={ho}", "-DRZ_HEAP_STATS",
                     f"-DRZ_HEAP_CHANNEL_HEADS={heads}", f"-DRZ_HEAP_STABLE_TAIL={tail}"]
            opts = (["-O1", "-g", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie",
                     "-fsanitize=address,undefined"] if sanitizer else ["-O3", "-fstack-usage"])
            exe = d / f"s{sched}-d{dest}-ho{ho}-h{heads}-t{tail}"
            run([args.cc, *opts, "-I" + str(ROOT / "src/runtime"), "-I" + str(d),
                 *flags, HERE / "regression.c", "-o", exe, "-lm"])
            return exe, flags, opts

        for sched, heads, tail in [(0, 0, 0), (4, 0, 0), (4, 1, 0), (4, 0, 1), (4, 1, 1)]:
            for dest, ho in [(0, 0), (0, 1), (1, 0), (1, 1)]:
                exe, flags, opts = compile_variant(sched, dest, ho, heads, tail)
                stdout = run([exe], env=env)
                report["sanitized"].append({"flags": flags, "options": opts,
                                             "exit": 0, "stderr": "", "stdout": stdout})
        stack_limit = resource.getrlimit(resource.RLIMIT_STACK)[0]
        # Require at least 8 MiB before running a fixed, finite ordinary input.
        # At depth 4096 the measured ordinary recursion frames are far below this
        # limit. No failure-threshold search or sanitizer deep recursion.
        assert stack_limit == resource.RLIM_INFINITY or stack_limit >= 8 * 1024 * 1024
        report["stack_limit_bytes"] = stack_limit
        for dest in (0, 1):
            for ho in (0, 1):
                exe, flags, opts = compile_variant(4, dest, ho, sanitizer=False)
                su = d / (exe.name + "-regression.su")
                frames = ordinary_stack(su)
                report["ordinary"].append({"flags": flags, "options": opts, "frames": frames,
                                           "stdout": run([exe, "--deep"]), "stderr": "", "exit": 0})
        # Compare the same toolchain's ordinary frames with HO disabled and
        # enabled at each direct-destination setting. Require the recursive
        # controls and the existing application routine to be present.
        # This is a local GCC resource regression check, not a stack bound.
        for dest in (0, 1):
            off, on = report["ordinary"][2 * dest:2 * dest + 2]
            required = {"rizz_ho_ordinary_direct", "rizz_ho_ordinary_dynamic",
                        "rizz_ho_ordinary_callback", "ordinary"}
            if dest:
                required.add("rz_apply1_destination")
            assert required <= off["frames"].keys() and required <= on["frames"].keys()
            for name in required:
                assert on["frames"][name]["bytes"] <= off["frames"][name]["bytes"], (
                    dest, name, off["frames"][name], on["frames"][name])
                assert on["frames"][name]["kind"] == off["frames"][name]["kind"]
        report["ordinary_frame_check"] = "required frames present; no growth with HO enabled"
    args.output.write_text(json.dumps(report, indent=2) + "\n")
    print(f"Passed {len(report['sanitized'])} sanitized variants and {len(report['ordinary'])} ordinary deep runs.")


if __name__ == "__main__":
    main()

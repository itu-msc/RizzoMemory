#!/usr/bin/env python3
"""Compile actual application models and compare reuse and runtime opt-ins."""
import argparse
import hashlib
import importlib.util
import itertools
import json
import os
from pathlib import Path
import re
import shlex
import statistics
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.dont_write_bytecode = True
spec = importlib.util.spec_from_file_location("frame_profiler", HERE.parent / "frame-limited" / "bench.py")
frame = importlib.util.module_from_spec(spec)
spec.loader.exec_module(frame)
dp = frame.dp
CASES = {**dp.CASES, "dashboard-sparse": ["dashboard", 256, 32, 256],
         "dashboard-dense": ["dashboard", 256, 1, 256],
         "todo": ["todo", 128, 0, 256], "web-frp": ["web-frp", 1, 0, 512]}
# Full ready-block factorial with heads separately off/on; scan and delta controls.
RUNTIME_MODES = ("0", "0-dest", "3", "3-single", "3-dest", "3-single-dest",
                 "4", "4-dest", "4-defer", "4-single", "4-defer-single",
                 "4-defer-dest", "4-single-dest", "4-defer-single-dest",
                 "4-stable", "4-stable-dest", "4-defer-stable", "4-defer-stable-dest",
                 "4-heads", "4-heads-defer-single-dest")


SWEEP_CASES = {f"dashboard-g{g}": ["dashboard", 256, g, 256] for g in (1, 2, 4, 8, 16, 32, 64, 128, 256)}
SWEEP_CASES.update({f"dashboard-small{n}": ["dashboard", n, n, 256] for n in (1, 8, 32)})
BUDGETS = (-1, 5, 10, 20, 40, 80)
ADAPTIVE_MODES = tuple(f"4-budget{p if p > 0 else 'scan'}{suffix}"
                       for p in BUDGETS for suffix in ("", "-defer-single-dest", "-heads-defer-single-dest"))
ALL_CASES = {**CASES, **SWEEP_CASES}

def scan_budget(mode):
    matches = re.findall(r"-budget(scan|\d+)", mode)
    return (-1 if matches[0] == "scan" else int(matches[0])) if matches else 0

def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()


def source():
    paths = [ROOT / "src/test/scheduler_model.rizz", ROOT / "experiments/destination-passing/model.rizz",
             ROOT / "web/spreadsheet.rizz", ROOT / "web/todo.rizz", ROOT / "web/model.rizz", HERE / "dashboard.rizz"]
    parts = []
    for path in paths:
        text = path.read_text()
        if path.name == "scheduler_model.rizz":
            text, n = re.subn(r"^fun entry _ = retain_scheduler_model \(.*\)$", "", text, flags=re.M)
            assert n == 1
        if path.parent.name == "web":
            text, n = re.subn(r"^@effectful fun retain_for_host _ = 0\n", "", text, flags=re.M)
            assert n == 1
            text, n = re.subn(r"^fun entry _ = retain_for_host \(.*\)$", "", text, flags=re.M)
            assert n == 1
        parts.append(text)
    parts.append("fun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, dashboard_panel, sheet_global, todo_model, todo_event, web_model, web_list_model)")
    return "\n".join(parts), {str(p.relative_to(ROOT)): sha(p) for p in paths}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--case", action="append", choices=ALL_CASES)
    p.add_argument("--mode", action="append", choices=(*RUNTIME_MODES, "2", *ADAPTIVE_MODES))
    p.add_argument("--reuse", action="append", choices=frame.REUSE_MODES)
    p.add_argument("--wasm", action="store_true")
    p.add_argument("--sanitize", action="store_true")
    p.add_argument("--repetitions", type=int, default=0)
    p.add_argument("--cpu", type=int, default=4)
    args = p.parse_args()
    if args.output.exists() or args.repetitions < 0 or ((args.wasm or args.sanitize) and args.repetitions):
        p.error("Use a fresh output; only native production builds may time")
    policies = args.reuse or list(frame.REUSE_MODES)
    modes = args.mode or list(RUNTIME_MODES)
    cases = args.case or list(CASES)
    variants = [(r, m) for r, m in itertools.product(policies, modes)]
    cc = shlex.split(os.environ.get("EMCC", "emcc") if args.wasm else os.environ.get("CC", "cc"))
    flags = ["-O3", "-std=c11"]
    if args.wasm:
        flags += ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sALLOW_MEMORY_GROWTH=1"]
    if args.sanitize:
        flags = ["-O1", "-g", "-std=c11", "-fsanitize=address,undefined", "-fno-omit-frame-pointer",
                 "-fno-sanitize-recover=all", "-fno-pie", "-no-pie"]
    src, input_hashes = source()
    commands = []
    def execute(cmd, run=False):
        cmd = [str(x) for x in cmd]
        if run:
            cmd = ["taskset", "-c", str(args.cpu)] + (["node"] if args.wasm else []) + cmd
        commands.append(cmd)
        if run:
            proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
            if proc.returncode:
                print(proc.stderr, file=sys.stderr); print(proc.stdout[-1000:], file=sys.stderr)
                proc.check_returncode()
            return json.loads(proc.stdout)
        subprocess.run(cmd, cwd=ROOT, check=True, stdout=sys.stderr)
    result = {"revision": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
              "status": subprocess.check_output(["git", "status", "--porcelain"], cwd=ROOT, text=True),
              "compiler": subprocess.check_output([*cc, "--version"], text=True).splitlines()[0],
              "target": "wasm-node" if args.wasm else "native", "flags": flags, "cpu": args.cpu,
              "timing_repetitions": args.repetitions, "commands": commands,
              "inputs": input_hashes, "combined_source_sha256": hashlib.sha256(src.encode()).hexdigest(),
              "runtime_sha256": {p.name: sha(p) for p in dp.RUNTIME.glob("*.h")},
              "driver_sha256": sha(HERE / "app-driver.c"), "profiler_sha256": sha(Path(__file__)),
              "support_sha256": {str(p.relative_to(ROOT)): sha(p) for p in [HERE.parent / "frame-limited" / "bench.py",
                HERE.parent / "destination-passing" / "profile.py", HERE.parent / "destination-passing" / "profile.h",
                HERE.parent / "destination-passing" / "driver.c"]},
              "generated": {}, "variants": {}, "cases": {}, "timing": {}}
    with tempfile.TemporaryDirectory(prefix="rizzo-combined-frame-") as path:
        tmp = Path(path)
        (tmp / "src").symlink_to(ROOT / "src", target_is_directory=True)
        (tmp / "model.rizz").write_text(src)
        frame.instrument_runtime(tmp / "runtime")
        for reuse in policies:
            generated = tmp / reuse; generated.mkdir()
            counted = generated / "counted"; counted.mkdir()
            execute(["opam", "exec", "--", "dune", "exec", "--disable-promotion", "--build-dir", tmp / "build",
                     "rizzoc", "--", "--reuse-mode", reuse, "--overwrite-stdpath", ROOT / "src/stdlib",
                     tmp / "model.rizz", "-o", generated / "model"])
            sites, reuse_sites = frame.instrument_generated(generated / "model.c", counted / "model.c", reuse)
            result["generated"][reuse] = {"sha256": sha(generated / "model.c"),
                "instrumented_sha256": sha(counted / "model.c"), "reuse_sites": reuse_sites, "return_sites": sites}
        plain, counted = {}, {}
        suffix = ".cjs" if args.wasm else ""
        for reuse, mode in variants:
            v = f"{reuse}/{mode}"
            mode_flags = dp.mode_flags(mode)
            budget = scan_budget(mode)
            expected = dict(zip(("scheduler","destination","defer_blocks","stable_tail","channel_heads"),
                                map(lambda f: int(f.split("=")[1]), mode_flags), strict=True))
            mode_flags = [*mode_flags, f"-DRZ_HEAP_SCAN_BUDGET={budget}"]
            result["variants"][v] = {"reuse": reuse, "flags": mode_flags, "configuration": expected, "scan_budget": budget}
            for is_counted, bins, runtime_dir, generated_dir in [
                (False, plain, dp.RUNTIME, tmp / reuse),
                (True, counted, tmp / "runtime", tmp / reuse / "counted")]:
                binary = tmp / f"{reuse}-{mode}-{'counted' if is_counted else 'plain'}{suffix}"
                execute([*cc, *flags, *mode_flags, *(["-DDP_PROFILE", "-DRZ_HEAP_STATS"] if is_counted else []),
                         f"-I{runtime_dir}", f"-I{generated_dir}", HERE / "app-driver.c", "-o", binary, "-lm"])
                bins[v] = binary
        for case in cases:
            records = result["cases"].setdefault(case, {})
            for reuse, mode in variants:
                v = f"{reuse}/{mode}"
                print(case, v, flush=True)
                a = execute([counted[v], *ALL_CASES[case]], run=True)
                b = execute([plain[v], *ALL_CASES[case]], run=True)
                assert a["configuration"] == b["configuration"] == result["variants"][v]["configuration"]
                dp.same_workload(a, b)
                if ALL_CASES[case][0] in ("dashboard", "todo", "web-frp"):
                    assert a["scan_budget"] == b["scan_budget"] == scan_budget(mode)
                    assert len(a["event_counts"]) == ALL_CASES[case][-1]
                elif scan_budget(mode):
                    raise ValueError("Adaptive modes require an application driver")
                frame.verify(a, mode.removesuffix("-dest"), int(mode.endswith("-dest")), reuse)
                for old in records.values():
                    dp.same_workload(a, old["profile"])
                    assert a["event_delta"]["advances"] == old["profile"]["event_delta"]["advances"]
                records[v] = {"profile": a, "plain": b}
            if args.repetitions:
                names = list(records)
                samples = {v: [] for v in names}; orders = []
                for rep in range(args.repetitions):
                    pivot = rep % len(names); order = names[pivot:] + names[:pivot]
                    if rep % 2: order.reverse()
                    orders.append(order)
                    for v in order:
                        trial = execute([plain[v], *ALL_CASES[case]], run=True)
                        dp.same_workload(trial, records[v]["profile"])
                        assert trial["configuration"] == result["variants"][v]["configuration"]
                        if "scan_budget" in trial:
                            assert trial["scan_budget"] == result["variants"][v]["scan_budget"]
                        samples[v].append(trial["event_ns"])
                result["timing"][case] = {"orders": orders, "event_ns": samples,
                    "run_mean_ns": {v: dp.summarize([statistics.mean(r) for r in runs]) for v, runs in samples.items()}}
        args.output.write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()

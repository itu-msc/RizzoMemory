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
from profile import instrument, instrument_driver

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
OLD = HERE.parent / "combined-frame"
sys.dont_write_bytecode = True
spec = importlib.util.spec_from_file_location("frame_profiler", HERE.parent / "frame-limited" / "bench.py")
frame = importlib.util.module_from_spec(spec)
spec.loader.exec_module(frame)
dp = frame.dp
CASES = {**dp.CASES, "dashboard-sparse": ["dashboard", 256, 32, 256],
         "dashboard-dense": ["dashboard", 256, 1, 256],
         "todo": ["todo", 128, 0, 256], "web-frp": ["web-frp", 1, 0, 512],
         "sheet-sparse": ["spreadsheet", 1280, 0, 128], "sheet-dense": ["spreadsheet", 1280, 1, 64],
         "sheet-mixed": ["spreadsheet", 1280, 2, 128],
         "list-unique": ["pure-list", 64, 0, 256], "list-shared": ["pure-list", 64, 1, 256]}
# Factor compiler policy at the same combined scheduler. Cross representative
# endpoints with static scan/delta and isolate prior runtime options.
COMBINED = "4-defer-single-dest"
PERCEUS = ("off", "drop", "immediate", "both", "drop-stores", "both-stores")
POLICIES = ("eager", "drop-guided", "hybrid", "disabled")
MATRIX = tuple(dict.fromkeys(
    [("eager", "off", m) for m in ("0", "0-dest", "3", "3-single-dest", "4", "4-dest", "4-defer-single", COMBINED, "4-heads-defer-single-dest")]
    + [(r, p, COMBINED) for r in POLICIES for p in (PERCEUS if r != "disabled" else ("off", "both-stores"))]
    + [(r, p, m) for r, p in (("eager", "both-stores"), ("hybrid", "off"), ("hybrid", "both-stores"))
       for m in ("0-dest", "3-single-dest")]
    + [("hybrid", "both-stores", m) for m in ("0", "4", "4-heads-defer-single-dest")]
))
def label(triple):
    return "/".join(triple)


def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()


def source():
    paths = [ROOT / "src/test/scheduler_model.rizz", ROOT / "experiments/destination-passing/model.rizz",
             ROOT / "web/spreadsheet.rizz", ROOT / "web/todo.rizz", ROOT / "web/model.rizz", OLD / "dashboard.rizz", HERE / "extra.rizz"]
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
    parts.append("fun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, dashboard_panel, sheet_global, todo_model, todo_event, web_model, web_list_model, sheet_left, sheet_right, sheet_diamond, sheet_dependent, sheet_child, eval_reverse)")
    return "\n".join(parts), {str(p.relative_to(ROOT)): sha(p) for p in paths}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--case", action="append", choices=CASES)
    p.add_argument("--variant", action="append", choices=tuple(map(label, MATRIX)))
    p.add_argument("--wasm", action="store_true")
    p.add_argument("--sanitize", action="store_true")
    p.add_argument("--repetitions", type=int, default=0)
    p.add_argument("--cpu", type=int, default=4)
    args = p.parse_args()
    if args.output.exists() or args.repetitions < 0 or (args.sanitize and args.repetitions):
        p.error("Use a fresh output; only production builds may time")
    variants = [tuple(v.split("/")) for v in args.variant] if args.variant else list(MATRIX)
    cases = args.case or list(CASES)
    policies = list(dict.fromkeys((r, p) for r, p, _ in variants))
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
              "ocaml_version": subprocess.check_output(["opam", "exec", "--", "ocamlc", "-version"], text=True).strip(),
              "dune_version": subprocess.check_output(["opam", "exec", "--", "dune", "--version"], text=True).strip(),
              "node_version": subprocess.check_output(["node", "--version"], text=True).strip() if args.wasm else None,
              "timing_repetitions": args.repetitions, "commands": commands,
              "inputs": input_hashes, "combined_source_sha256": hashlib.sha256(src.encode()).hexdigest(),
              "runtime_sha256": {p.name: sha(p) for p in dp.RUNTIME.glob("*.h")},
              "driver_sha256": sha(OLD / "app-driver.c"), "profiler_sha256": sha(Path(__file__)),
              "support_sha256": {str(p.relative_to(ROOT)): sha(p) for p in [HERE.parent / "frame-limited" / "bench.py",
                HERE.parent / "destination-passing" / "profile.py", HERE.parent / "destination-passing" / "profile.h",
                HERE.parent / "destination-passing" / "driver.c", OLD / "bench.py", HERE / "profile.py", HERE / "driver-extra.inc", ROOT / "web/spreadsheet-host.c"]},
              "compiler_sources": {str(p.relative_to(ROOT)): sha(p) for folder in ("src/bin","src/lib","src/stdlib") for p in (ROOT/folder).rglob("*") if p.is_file()},
              "generated": {}, "variants": {}, "cases": {}, "timing": {}}
    with tempfile.TemporaryDirectory(prefix="rizzo-combined-frame-") as path:
        tmp = Path(path)
        (tmp / "src").symlink_to(ROOT / "src", target_is_directory=True)
        (tmp / "model.rizz").write_text(src)
        instrument(frame, tmp / "runtime")
        driver = instrument_driver(ROOT, tmp)
        result["instrumented_driver_sha256"] = sha(driver)
        result["host_inc_sha256"] = sha(tmp / "sheet-host.inc")
        result["instrumented_runtime_sha256"] = {p.name: sha(p) for p in (tmp/"runtime").glob("*.h")}
        for reuse, perceus in policies:
            policy = reuse + "-" + perceus
            generated = tmp / policy; generated.mkdir()
            counted = generated / "counted"; counted.mkdir()
            execute(["opam", "exec", "--", "dune", "exec", "--disable-promotion", "--build-dir", tmp / "build",
                     "rizzoc", "--", "--reuse-mode", reuse, "--perceus", perceus, "--overwrite-stdpath", ROOT / "src/stdlib",
                     tmp / "model.rizz", "-o", generated / "model"])
            sites, reuse_sites = frame.instrument_generated(generated / "model.c", counted / "model.c", reuse)
            code = (generated / "model.c").read_text()
            drops = len(re.findall(r"\brz_perceus_try_drop\(", code))
            stores = len(re.findall(r"\brz_reuse_object_preserving\(", code))
            assert (drops > 0) == (perceus in ("drop","both","drop-stores","both-stores"))
            assert not stores or perceus.endswith("-stores")
            result["generated"][policy] = {"reuse": reuse, "perceus": perceus, "drop_sites": drops, "store_sites": stores,"sha256": sha(generated / "model.c"),
                "instrumented_sha256": sha(counted / "model.c"), "reuse_sites": reuse_sites, "return_sites": sites}
        plain, counted = {}, {}
        suffix = ".cjs" if args.wasm else ""
        for reuse, perceus, mode in variants:
            policy = reuse + "-" + perceus
            v = label((reuse, perceus, mode))
            mode_flags = dp.mode_flags(mode)
            expected = dict(zip(("scheduler","destination","defer_blocks","stable_tail","channel_heads"),
                                map(lambda f: int(f.split("=")[1]), mode_flags), strict=True))
            result["variants"][v] = {"reuse": reuse, "perceus": perceus, "flags": mode_flags, "configuration": expected}
            for is_counted, bins, runtime_dir, generated_dir in [
                (False, plain, dp.RUNTIME, tmp / policy),
                (True, counted, tmp / "runtime", tmp / policy / "counted")]:
                binary = tmp / f"{policy}-{mode}-{'counted' if is_counted else 'plain'}{suffix}"
                execute([*cc, *flags, *mode_flags, *(["-DDP_PROFILE", "-DRZ_HEAP_STATS"] if is_counted else []),
                         f"-I{runtime_dir}", f"-I{generated_dir}", f"-I{HERE}", f"-I{tmp}", driver, "-o", binary, "-lm"])
                bins[v] = binary
        for case in cases:
            records = result["cases"].setdefault(case, {})
            for reuse, perceus, mode in variants:
                v = label((reuse, perceus, mode))
                print(case, v, flush=True)
                a = execute([counted[v], *CASES[case]], run=True)
                b = execute([plain[v], *CASES[case]], run=True)
                assert a["configuration"] == b["configuration"] == result["variants"][v]["configuration"]
                dp.same_workload(a, b)
                frame.verify(a, mode.removesuffix("-dest"), int(mode.endswith("-dest") and CASES[case][0] != "pure-list"), reuse)
                assert a["teardown"]["profile"]["counts"]["live_requested_bytes"] == 0
                assert a["setup"]["profile"]["counts"]["peak_requested_bytes"] <= a["events"]["profile"]["counts"]["peak_requested_bytes"]
                assert (a["event_delta"]["omitted_payload_stores"] == 0) or perceus.endswith("-stores")
                for old in records.values():
                    dp.same_workload(a, old["profile"])
                    assert a["event_delta"]["advances"] == old["profile"]["event_delta"]["advances"]
                records[v] = {"profile": a, "plain": b}
            if args.repetitions:
                names = list(records)
                samples = {v: [] for v in names}; orders = []
                for rep in range(args.repetitions):
                    # Deterministic shuffled rotations, retain exact orders.
                    import random
                    order = list(names); random.Random(20261202 + 1000 * list(CASES).index(case) + rep).shuffle(order)
                    orders.append(order)
                    for v in order:
                        trial = execute([plain[v], *CASES[case]], run=True)
                        dp.same_workload(trial, records[v]["profile"])
                        assert trial["configuration"] == result["variants"][v]["configuration"]
                        samples[v].append(trial["event_ns"])
                result["timing"][case] = {"orders": orders, "event_ns": samples,
                    "run_mean_ns": {v: dp.summarize([statistics.mean(r) for r in runs]) for v, runs in samples.items()}}
        args.output.write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    main()

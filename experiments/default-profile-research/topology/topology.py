#!/usr/bin/env python3
"""Prepare and verify a matched scheduler comparison; time only in a quiet window."""
import argparse
from dataclasses import asdict
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import platform
import shlex
import shutil
import statistics
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
SUITE = ROOT / "experiments/ready-blocks"
RUNTIME = ROOT / "src/runtime"
AUTO = ROOT / "experiments/ho-auto-policy/ho-auto.h"
REVISION = "89195917385e35cfecf68fab9669f60cf3674eb8"
spec = importlib.util.spec_from_file_location("ready_bench", SUITE / "bench.py")
bench = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = bench
spec.loader.exec_module(bench)
CASE_NAMES = (
    "fixed-0", "fixed-100", "fixed-1000", "fixed-100000",
    "clustered", "scattered", "dense", "mixed", "rewire", "grow-shrink",
)
CASES = [case for case in bench.CASES if case.name in CASE_NAMES]
MODES = ("scan", "ready")
TARGETS = ("native", "wasm")
COMMON = [
    "-D_POSIX_C_SOURCE=200809L", "-include", str(AUTO), "-DRZ_HEAP_DESTINATION=1",
    "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=2",
    "-DRZ_HEAP_CHANNEL_HEADS=0", "-DRZ_HEAP_DELAY_FUSION=0",
    "-DRZ_HEAP_TAIL_REPLACEMENT=0",
]
STATS = [
    "-DRZ_HEAP_STATS", "-DRZ_BENCH_RELABEL_VISITS", "-DRZ_BENCH_EXTENDED_STATS",
    "-DRZ_BENCH_CHANNEL_HEAD_STATS", "-DRZ_BENCH_STABLE_TAIL_STATS",
    "-DRZ_BENCH_DESTINATION_STATS",
]
OPT = ["-O3", "-std=c11"]
SAN = [
    "-O1", "-g", "-std=c11", "-fno-omit-frame-pointer",
    "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
    "-fno-pie", "-no-pie",
]
WASM = ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sALLOW_MEMORY_GROWTH=1"]
SAN_ENV = {**os.environ, "ASAN_OPTIONS": "halt_on_error=1:detect_leaks=1",
           "UBSAN_OPTIONS": "halt_on_error=1"}


def capture(cmd, **kwargs):
    return subprocess.check_output(list(map(str, cmd)), cwd=ROOT, text=True, **kwargs)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def write_json(path, value):
    with path.open("x") as file:
        json.dump(value, file, indent=2)
        file.write("\n")


def source_pins():
    paths = sorted(RUNTIME.glob("*.h")) + [
        AUTO, SUITE / "bench.c", SUITE / "bench.py", SUITE / "block-probe.c",
        HERE / "layout.c", HERE / "topology.py", HERE / "time.sh",
    ]
    git_inputs = [str(p.relative_to(ROOT)) for p in paths if not p.is_relative_to(HERE)]
    subprocess.run(["git", "diff", "--exit-code", REVISION, "--", *git_inputs],
                   cwd=ROOT, check=True)
    # The research scripts live on a descendant of the immutable product pin.
    # Require that ancestry and compare the actual historical input files.
    subprocess.run(["git", "merge-base", "--is-ancestor", REVISION, "HEAD"],
                   cwd=ROOT, check=True)
    subprocess.run(["git", "diff", "--exit-code", REVISION, "--", "src/runtime"],
                   cwd=ROOT, check=True)
    return {str(path.relative_to(ROOT)): sha(path) for path in paths}


def artifact_pins(directory):
    return {path.name: {"sha256": sha(path), "bytes": path.stat().st_size}
            for path in sorted(directory.iterdir()) if path.is_file()}


def identity(sample):
    return (sample["digest"], sample["outputs"], sample["peak_signals_after_event"])


def run_cmd(directory, target, mode, variant):
    path = directory / f"{target}-{mode}-{variant}"
    return [str(path)] if target == "native" else [NODE, str(path) + ".js"]


def checked_count(sample):
    assert sample["counted"] is True
    for name in ("setup", "warmup", "events", "teardown"):
        stats = sample[f"after_{name}"]
        assert stats["index_bytes"] == stats["index_live_bytes"] + stats["index_reserved_bytes"]
        assert stats["index_peak_bytes"] >= stats["index_bytes"]
    teardown = sample["after_teardown"]
    assert all(teardown[key] == 0 for key in
               ("signals", "live_edges", "index_live_bytes", "live_wait_heads", "wait_head_bytes"))
    assert teardown.get("block_count", 0) == teardown.get("block_bytes", 0) == 0


def verify_preparation(directory):
    manifest = json.loads((directory / "manifest.json").read_text())
    assert manifest["revision"] == REVISION
    actual = source_pins()
    # The archived manifest pins the original coordinator source. Accept that
    # exact preserved snapshot only for the repaired replay entry point.
    runner = str((HERE / "topology.py").relative_to(ROOT))
    original = HERE / "results/original-topology.py"
    if manifest["sources"].get(runner) == sha(original):
        actual[runner] = sha(original)
    assert manifest["sources"] == actual
    assert manifest["runtime_sha256"] == bench.runtime_hash()
    assert manifest["node"]["version"] == capture([NODE, "--version"]).strip()
    assert manifest["node"]["sha256"] == sha(Path(NODE).resolve())
    for name, expected in manifest["artifacts"].items():
        path = directory / name
        assert expected == {"sha256": sha(path), "bytes": path.stat().st_size}, name
    assert json.loads((directory / "verification.json").read_text())["passed"]
    return manifest


def prepare(directory):
    directory.mkdir(exist_ok=False)
    sources = source_pins()
    compilers = {
        "native": shlex.split(os.environ.get("CC", "cc")),
        "wasm": shlex.split(os.environ.get("EMCC", "emcc")),
    }
    manifest = {
        "revision": REVISION, "sources": sources, "runtime_sha256": bench.runtime_hash(),
        "platform": platform.platform(),
        "timestamp_utc": datetime.now(timezone.utc).isoformat(),
        "node": {"path": NODE, "version": capture([NODE, "--version"]).strip(),
                 "sha256": sha(Path(NODE).resolve())},
        "compilers": {target: {"command": cmd, "version": capture(cmd + ["--version"]).strip(),
                              "path": shutil.which(cmd[0])}
                      for target, cmd in compilers.items()},
        "workloads": {c.name: asdict(c) for c in CASES},
        "commands": {}, "macros": {}, "layout": {},
    }
    counts = {}
    block = {}
    for target in TARGETS:
        compiler = compilers[target]
        for mode in MODES:
            mode_number = 0 if mode == "scan" else 4
            flags = [*COMMON, f"-DRZ_HEAP_SCHEDULER={mode_number}", "-I" + str(RUNTIME)]
            variants = ["timing", "counted", "layout"]
            if target == "native":
                variants += ["sanitized", "block"]
            for variant in variants:
                name = f"{target}-{mode}-{variant}"
                binary = directory / (name + (".js" if target == "wasm" else ""))
                source = HERE / "layout.c" if variant == "layout" else (
                    SUITE / "block-probe.c" if variant == "block" else SUITE / "bench.c")
                cmd = [*compiler, *(SAN if variant in ("sanitized", "block") else OPT),
                       *flags, *(STATS if variant in ("counted", "sanitized") else []),
                       *(WASM if target == "wasm" else []), str(source), "-o", str(binary), "-lm"]
                print(f"Build {name}", file=sys.stderr)
                manifest["commands"][name] = cmd
                subprocess.run(cmd, cwd=ROOT, check=True)
            cmd = [*compiler, *OPT, *flags, "-dM", "-E", str(SUITE / "bench.c")]
            macros = {}
            for line in capture(cmd).splitlines():
                fields = line.split(maxsplit=2)
                if len(fields) == 3 and fields[1].startswith("RZ_HEAP_"):
                    macros[fields[1]] = fields[2]
            expected = {"SCHEDULER": mode_number, "DESTINATION": 1,
                        "DESTINATION_HO": int(mode == "ready"), "DEFER_BLOCKS": 1,
                        "STABLE_TAIL": 2, "CHANNEL_HEADS": 0, "DELAY_FUSION": 0,
                        "TAIL_REPLACEMENT": 0}
            assert all(macros["RZ_HEAP_" + key] == str(value) for key, value in expected.items())
            manifest["commands"][f"{target}-{mode}-macros"] = cmd
            manifest["macros"][f"{target}-{mode}"] = macros
            manifest["layout"][f"{target}-{mode}"] = json.loads(
                capture(run_cmd(directory, target, mode, "layout")))
            if target == "native":
                block[mode] = capture(run_cmd(directory, target, mode, "block"), env=SAN_ENV)
            for case in CASES:
                print(f"Verify {target}-{mode} {case.name}", file=sys.stderr)
                cmd = run_cmd(directory, target, mode, "counted") + case.command()
                sample = json.loads(capture(cmd))
                checked_count(sample)
                counts.setdefault(case.name, {})[f"{target}-{mode}"] = sample
                if target == "native":
                    cmd = run_cmd(directory, target, mode, "sanitized") + case.command()
                    sanitized = json.loads(capture(cmd, env=SAN_ENV))
                    assert sanitized == sample, (case.name, mode, "sanitized counters")
                    counts[case.name][f"{target}-{mode}-sanitized"] = sanitized
    assert block["scan"] == block["ready"], block
    for name, results in counts.items():
        assert len({identity(sample) for sample in results.values()}) == 1, name
    assert manifest["sources"] == source_pins()
    write_json(directory / "counts.json", counts)
    write_json(directory / "verification.json", {"passed": True, "block_probe": block,
               "counted_runs": len(CASES) * 4, "sanitized_runs": len(CASES) * 2,
               "digest_order_checks": len(CASES),
               "production_timing_executed": False})
    manifest["artifacts"] = artifact_pins(directory)
    write_json(directory / "manifest.json", manifest)
    verify_preparation(directory)


def time_runs(directory, output, order, samples):
    if os.environ.get("PUBLICATION_QUIET_WINDOW") != "confirmed":
        raise RuntimeError("No confirmed quiet window")
    if output.exists():
        raise FileExistsError(output)
    manifest = verify_preparation(directory)
    counts = json.loads((directory / "counts.json").read_text())
    target_order = TARGETS if order == "forward" else TARGETS[::-1]
    case_order = CASES if order == "forward" else CASES[::-1]
    mode_order = MODES if order == "forward" else MODES[::-1]
    orders = list(bench.rotations(mode_order, samples))
    result = {
        "prepared_manifest_sha256": sha(directory / "manifest.json"),
        "timing_runner_sha256": sha(Path(__file__)),
        "timestamp_utc": datetime.now(timezone.utc).isoformat(),
        "platform": platform.platform(), "cpu_affinity": sorted(os.sched_getaffinity(0)),
        "order": order, "paired_rotation_orders": orders,
        "clock": "CLOCK_MONOTONIC", "targets": {},
    }
    for target in target_order:
        cases = result["targets"].setdefault(target, {})
        for case in case_order:
            print(f"Timing {target} {case.name}", file=sys.stderr)
            raw = {mode: [] for mode in MODES}
            for rotation in orders:
                for mode in rotation:
                    run = json.loads(capture(run_cmd(directory, target, mode, "timing") + case.command()))
                    assert not run["counted"]
                    assert len(run["event_ns"]) == case.events
                    assert run["peak_signals_after_event"] == counts[case.name][f"{target}-{mode}"]["peak_signals_after_event"]
                    raw[mode].append(run)
            paired = [statistics.mean(a["event_ns"]) / statistics.mean(b["event_ns"])
                      for a, b in zip(raw["scan"], raw["ready"], strict=True)
                      if statistics.mean(b["event_ns"]) != 0]
            cases[case.name] = {
                "workload": asdict(case),
                "modes": {mode: bench.timing_stats(raw[mode], None, raw_samples=True) for mode in MODES},
                "raw": raw,
                "paired_scan_over_ready": bench.quantiles(paired) if paired else None,
                "pairs_with_nonzero_ready_mean": len(paired),
            }
    verify_preparation(directory)
    write_json(output, result)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("prepare", "preflight", "time"))
    parser.add_argument("directory", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--order", choices=("forward", "reverse"), default="forward")
    parser.add_argument("--samples", type=int, default=21)
    args = parser.parse_args()
    directory = args.directory.resolve()
    if args.action == "prepare":
        prepare(directory)
    elif args.action == "preflight":
        verify_preparation(directory)
        print("Verified prepared inputs and artifacts; no timing executed.")
    else:
        if args.output is None or args.samples < 1:
            parser.error("time requires --output and a positive --samples")
        time_runs(directory, args.output.resolve(), args.order, args.samples)


if __name__ == "__main__":
    NODE = shutil.which(os.environ.get("NODE", "node"))
    if NODE is None:
        raise RuntimeError("Node unavailable")
    main()

#!/usr/bin/env python3
import argparse
from collections import defaultdict
from dataclasses import asdict, dataclass, replace
from datetime import datetime, timezone
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import re
import shlex
import statistics
import subprocess
import sys
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
RUNTIME = ROOT / "src" / "runtime"
DEFAULT_MODES = (0, 3, 4)
MODE_NAMES = {
    0: "scan", 3: "indexed delta", 4: "ready blocks",
    "4-heads": "ready blocks with channel heads", "4-stable": "ready blocks with stable tails",
    "3-stable": "indexed delta with stable tails",
    "3-single": "indexed delta with one-pass singleton refresh",
    "4-single": "ready blocks with one-pass singleton refresh",
    "4-defer-single": "deferred blocks and one-pass singleton refresh",
    "4-defer": "ready blocks with deferred block registration",
    "4-defer-stable": "deferred block registration and stable tails",
    "4-heads-stable": "channel heads and stable tails",
    "4-heads-defer-single": "channel heads, deferred blocks and singleton refresh",
    "4-dest": "ready blocks with destination passing",
    "4-defer-single-dest": "deferred blocks, singleton refresh and destination passing",
}
MODE_FLAGS = {
    mode: [f"-DRZ_HEAP_SCHEDULER={mode}"] for mode in DEFAULT_MODES
} | {
    "4-heads": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_CHANNEL_HEADS=1"],
    "4-stable": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_STABLE_TAIL=1", "-DRZ_HEAP_CHANNEL_HEADS=0"],
    "3-stable": ["-DRZ_HEAP_SCHEDULER=3", "-DRZ_HEAP_STABLE_TAIL=1"],
    "3-single": ["-DRZ_HEAP_SCHEDULER=3", "-DRZ_HEAP_STABLE_TAIL=2"],
    "4-single": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_STABLE_TAIL=2"],
    "4-defer-single": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=2"],
    "4-defer": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DEFER_BLOCKS=1"],
    "4-defer-stable": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=1"],
    "4-heads-stable": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_CHANNEL_HEADS=1", "-DRZ_HEAP_STABLE_TAIL=1"],
    "4-heads-defer-single": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_CHANNEL_HEADS=1", "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=2"],
    "4-dest": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=1"],
    "4-defer-single-dest": ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=1", "-DRZ_HEAP_DEFER_BLOCKS=1", "-DRZ_HEAP_STABLE_TAIL=2"],
}


@dataclass(frozen=True)
class Case:
    name: str
    kind: str
    idle: int
    active: int
    events: int
    warmup: int = 8
    batch: int = 0

    def command(self):
        return [self.kind, *map(str, (self.idle, self.active, self.batch, self.warmup, self.events))]


CASES = (
    *(Case(f"fixed-{idle}", "fixed", idle, 8, 256) for idle in (0, 100, 1000, 10000, 100000)),
    Case("clustered", "clustered", 32768, 128, 256),
    Case("scattered", "scattered", 32768, 128, 256),
    Case("dense", "dense", 0, 8192, 64),
    Case("mixed", "mixed", 12288, 4096, 96),
    Case("rewire", "rewire", 8192, 1024, 192),
    Case("same-gap", "gap", 100000, 2, 120, warmup=0, batch=16),
    Case("grow-shrink", "grow-shrink", 1024, 2, 140, warmup=0, batch=32),
)
# Each workload has 32768 channel edges, including eight active waits.
CHANNEL_CASES = (
    Case("few-channels", "few-channels", 32760, 8, 256),
    Case("many-channels", "many-channels", 32760, 8, 256),
)
STABLE_CASES = (
    Case("stable-sparse", "stable", 32768, 128, 256),
    Case("stable-dense", "stable", 0, 8192, 64),
    Case("stable-scattered", "stable-scattered", 32768, 128, 256),
)


def build(directory, modes, counted_only, sanitize, compiled_model=False, cpu_clock=False):
    compiler = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-O3", "-std=c11"]
    if sanitize:
        flags = [
            "-O1", "-g", "-std=c11", "-fno-omit-frame-pointer",
            "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
        ]
        if sys.platform.startswith("linux"):
            flags += ["-fno-pie", "-no-pie"]
    if cpu_clock:
        flags.append("-DRZ_BENCH_CPU_CLOCK")
    # Allow modes 0 and 3 to run against the original runtime as a baseline.
    heap_header = (RUNTIME / "heap.h").read_text()
    stats_flags = ["-DRZ_HEAP_STATS"]
    if re.search(r"\brelabel_visits\b", heap_header):
        stats_flags.append("-DRZ_BENCH_RELABEL_VISITS")
    if re.search(r"\bwait_rehash_edges\b", heap_header):
        stats_flags.append("-DRZ_BENCH_EXTENDED_STATS")
    head_fields = (
        "live_wait_heads", "wait_bucket_bytes", "wait_head_bytes", "wait_head_visits",
        "wait_head_links", "wait_head_unlinks", "wait_rehash_heads",
    )
    if all(re.search(rf"\b{field}\b", heap_header) for field in head_fields):
        stats_flags.append("-DRZ_BENCH_CHANNEL_HEAD_STATS")
    if all(re.search(rf"\b{field}\b", heap_header) for field in
           ("stable_tail_checks", "stable_tail_skips", "stable_tail_nodes")):
        stats_flags.append("-DRZ_BENCH_STABLE_TAIL_STATS")
    if all(re.search(rf"\b{field}\b", heap_header) for field in ("destination_attempts", "destination_hits")):
        stats_flags.append("-DRZ_BENCH_DESTINATION_STATS")
    runtime_headers = "\n".join(path.read_text() for path in RUNTIME.glob("*.h"))
    for feature in ("RZ_HEAP_CHANNEL_HEADS", "RZ_HEAP_STABLE_TAIL", "RZ_HEAP_DEFER_BLOCKS", "RZ_HEAP_DESTINATION"):
        if any(flag.startswith(f"-D{feature}=") and not flag.endswith("=0")
               for mode in modes for flag in MODE_FLAGS[mode]) and feature not in runtime_headers:
            raise RuntimeError(f"The runtime does not support {feature}")
    if any("-DRZ_HEAP_STABLE_TAIL=2" in MODE_FLAGS[mode] for mode in modes):
        if not re.search(r"\bRZ_HEAP_STABLE_TAIL\s*==\s*2\b", runtime_headers):
            raise RuntimeError("The runtime does not support RZ_HEAP_STABLE_TAIL=2")
    model_flags = []
    if compiled_model:
        # Use the normal compiler pipeline, isolated from the repository build directory.
        (directory / "src").symlink_to(ROOT / "src", target_is_directory=True)
        subprocess.run([
            "opam", "exec", "--", "dune", "exec", "--disable-promotion",
            "--build-dir", str(directory / "build"), "rizzoc", "--",
            str(ROOT / "experiments" / "stable-tail" / "model.rizz"),
            "-o", str(directory / "stable_model"),
        ], cwd=ROOT, check=True, stdout=sys.stderr)
        model_flags = [f"-I{directory}", "-DRZ_BENCH_COMPILED_MODEL"]
    binaries = {}
    for mode in modes:
        for counted in ((True,) if counted_only else (False, True)):
            binary = directory / f"bench-{mode}-{'counted' if counted else 'timing'}"
            command = [
                *compiler, *flags, f"-I{RUNTIME}", *MODE_FLAGS[mode],
                *model_flags, *(stats_flags if counted else []), str(HERE / "bench.c"), "-o", str(binary), "-lm",
            ]
            subprocess.run(command, cwd=ROOT, check=True)
            binaries[mode, counted] = binary
    compiler_version = subprocess.check_output([*compiler, "--version"], text=True).splitlines()[0]
    return binaries, {
        "command": compiler, "version": compiler_version, "flags": flags, "stats_flags": stats_flags,
        "mode_flags": {mode: MODE_FLAGS[mode] for mode in modes},
        "generated_sha256": hashlib.sha256((directory / "stable_model.c").read_bytes()).hexdigest() if compiled_model else None,
    }


def run(binary, case):
    return json.loads(subprocess.check_output([str(binary), *case.command()], cwd=ROOT, text=True))


def quantiles(values):
    ordered = sorted(values)
    return {
        "median": statistics.median(ordered),
        "p95": ordered[math.ceil(0.95 * len(ordered)) - 1],
    }


def phase_stats(count):
    phases = {}
    previous = {}
    for name in ("setup", "warmup", "events", "teardown"):
        snapshot = count[f"after_{name}"]
        phases[name] = {
            key: value if key.endswith("_bytes") or key in ("signals", "live_edges", "block_count", "live_wait_heads")
            else value - previous.get(key, 0)
            for key, value in snapshot.items()
        }
        previous = snapshot
    return phases


def rotations(modes, repetitions):
    for number in range(repetitions):
        pivot = number % len(modes)
        order = modes[pivot:] + modes[:pivot]
        yield order if number // len(modes) % 2 == 0 else order[::-1]


def timing_stats(samples, reference, ready_blocks_reference=None, raw_samples=False):
    averages = [statistics.mean(sample["event_ns"]) for sample in samples]
    by_kind = defaultdict(list)
    for sample in samples:
        for event_kind, duration in zip(sample.get("event_kinds", ()), sample["event_ns"]):
            by_kind[event_kind].append(duration)
    result = {
        "setup_ns": quantiles([sample["setup_ns"] for sample in samples]),
        "teardown_ns": quantiles([sample["teardown_ns"] for sample in samples]),
        "run_mean_ns_per_event": quantiles(averages),
        "individual_event_ns": quantiles(
            [duration for sample in samples for duration in sample["event_ns"]]
        ),
        "paired_samples": [
            {"setup_ns": sample["setup_ns"], "teardown_ns": sample["teardown_ns"], "mean_ns_per_event": average}
            for sample, average in zip(samples, averages, strict=True)
        ],
    }
    if raw_samples:
        result["raw_samples"] = [
            {"event_ns": sample["event_ns"], "event_kinds": sample.get("event_kinds"),
             "event_quantiles": quantiles(sample["event_ns"])}
            for sample in samples
        ]
    if by_kind:
        result["individual_event_ns_by_kind"] = {
            kind: quantiles(durations) for kind, durations in by_kind.items()
        }
    if reference is not None:
        result["paired_speedup_vs_mode_3"] = quantiles([
            statistics.mean(baseline["event_ns"]) / average
            for baseline, average in zip(reference, averages, strict=True)
        ])
    if ready_blocks_reference is not None:
        result["paired_speedup_vs_mode_4"] = quantiles([
            statistics.mean(baseline["event_ns"]) / average
            for baseline, average in zip(ready_blocks_reference, averages, strict=True)
        ])
    return result


def run_case(case, binaries, modes, orders, raw_samples=False):
    # All timing runs finish before the counted passes for this case.
    samples = defaultdict(list)
    for order in orders:
        for mode in order:
            samples[mode].append(run(binaries[mode, False], case))

    counts = {mode: run(binaries[mode, True], case) for mode in modes}
    expectations = (
        (count["digest"], count["outputs"], count["peak_signals_after_event"])
        for count in counts.values()
    )
    expected = next(expectations)
    if any(value != expected for value in expectations):
        differences = {mode: count["digest"] for mode, count in counts.items()}
        raise RuntimeError(f"{case.name}: counted traces differ across modes: {differences}")

    result = {"workload": asdict(case), "digest": expected[0], "outputs": expected[1], "modes": {}}
    for mode, count in counts.items():
        phases = phase_stats(count)
        if mode == 3 and case.kind == "gap" and phases["events"]["relabels"] == 0:
            raise RuntimeError(f"{case.name}: the original scheduler did not relabel")
        result["modes"][mode] = {
            "peak_signals_after_event": count["peak_signals_after_event"],
            "runtime_stats": phases,
        }
        if samples[mode]:
            if any(sample["peak_signals_after_event"] != count["peak_signals_after_event"]
                   for sample in samples[mode]):
                raise RuntimeError(f"{case.name}: timed and counted runs differ in mode {mode}")
            reference = samples.get(3) if mode != 3 else None
            ready_blocks_reference = samples.get(4) if isinstance(mode, str) and mode.startswith("4-") else None
            result["modes"][mode]["timing"] = timing_stats(samples[mode], reference, ready_blocks_reference, raw_samples)
    return result


def runtime_hash():
    digest = hashlib.sha256()
    for path in sorted(RUNTIME.glob("*.h")):
        digest.update(path.name.encode())
        digest.update(b"\0")
        digest.update(path.read_bytes())
        digest.update(b"\0")
    return digest.hexdigest()


def mode_id(value):
    return value if value in MODE_NAMES else int(value)


def arguments():
    parser = argparse.ArgumentParser(description="Benchmark Rizzo's native heap schedulers.")
    parser.add_argument("--modes", type=mode_id, nargs="+", choices=MODE_NAMES, default=list(DEFAULT_MODES))
    parser.add_argument("--case", action="append", choices=[case.name for case in CASES + CHANNEL_CASES + STABLE_CASES],
                        help="Select cases. Channel cases default to 4-heads; compiled stable cases default to 4-stable.")
    parser.add_argument("--repetitions", type=int, default=24)
    parser.add_argument("--quick", action="store_true", help="Run fewer events per workload.")
    parser.add_argument("--counted-only", action="store_true")
    parser.add_argument("--sanitize", action="store_true", help="Run the counted pass with ASan and UBSan.")
    parser.add_argument("--event-multiplier", type=int, default=1, help="Multiply measured event counts.")
    parser.add_argument("--cpu-clock", action="store_true", help="Use thread CPU time instead of monotonic wall time.")
    parser.add_argument("--raw-samples", action="store_true", help="Retain per-event timing samples for tail analysis.")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    if args.event_multiplier < 1:
        parser.error("--event-multiplier must be positive")
    if args.repetitions < 1:
        parser.error("--repetitions must be positive")
    if len(set(args.modes)) != len(args.modes):
        parser.error("--modes requires distinct scheduler modes")
    return args


def main():
    args = arguments()
    if args.case is None:
        cases = CASES
        if any("heads" in str(mode) for mode in args.modes):
            cases += CHANNEL_CASES
        if any(any(flag in str(mode) for flag in ("stable", "single", "defer")) for mode in args.modes):
            cases += STABLE_CASES
    else:
        cases = [case for case in CASES + CHANNEL_CASES + STABLE_CASES if case.name in args.case]
    if args.quick:
        quick_events = {"gap": 48, "grow-shrink": 28}
        cases = [replace(case, events=quick_events.get(case.kind, 16)) for case in cases]
    cases = [replace(case, events=case.events * args.event_multiplier) for case in cases]
    orders = [] if args.counted_only or args.sanitize else list(rotations(args.modes, args.repetitions))
    with tempfile.TemporaryDirectory(prefix="rizzo-ready-blocks-") as directory:
        runtime_version = runtime_hash()
        binaries, compiler = build(Path(directory), args.modes, not orders, args.sanitize,
                                   compiled_model=any(case.kind.startswith("stable") for case in cases),
                                   cpu_clock=args.cpu_clock)
        if runtime_hash() != runtime_version:
            raise RuntimeError("The runtime headers changed during compilation. Run the benchmark again.")
        result = {
            "timestamp_utc": datetime.now(timezone.utc).isoformat(),
            "platform": platform.platform(),
            "revision": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
            "runtime_sha256": runtime_version,
            "bench_c_sha256": hashlib.sha256((HERE / "bench.c").read_bytes()).hexdigest(),
            "bench_py_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
            "compiler": compiler,
            "clock": "thread CPU" if args.cpu_clock else "monotonic wall",
            "mode_names": {mode: MODE_NAMES[mode] for mode in args.modes},
            "paired_rotation_orders": orders,
            "cases": {},
        }
        if hasattr(os, "sched_getaffinity"):
            result["cpu_affinity"] = sorted(os.sched_getaffinity(0))
        for case in cases:
            print(f"Running {case.name}", file=sys.stderr)
            result["cases"][case.name] = run_case(case, binaries, args.modes, orders, args.raw_samples)
    content = json.dumps(result, indent=2) + "\n"
    if args.output is None:
        print(content, end="")
    else:
        args.output.write_text(content)


if __name__ == "__main__":
    main()

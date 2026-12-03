#!/usr/bin/env python3
"""Compile, verify, or time the archived production spreadsheet host."""
import argparse
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import platform
import statistics
import subprocess
import math

HERE = Path(__file__).resolve().parent
HO = HERE.parent.parent / "ho-auto-policy/ho-auto.h"

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def exclusive(path, value):
    with path.open("x") as file:
        json.dump(value, file, indent=2)
        file.write("\n")

def mode_profile(scratch, mode):
    defaults = {"lean-scan": [0, 1], "lean-ready": [4, 11], "lean-delta": [3, 9]}
    scheduler, flags = defaults.get(mode) or json.loads((scratch / mode / "mode.json").read_text())
    assert (scheduler, flags) in [(0, 1), (4, 11), (3, 9)]
    return scheduler, flags

def inputs(source):
    files = [source / "web/spreadsheet-host.c", source / "web/.build/spreadsheet.c",
             source / "web/.build/spreadsheet-counted.c"]
    files += sorted((source / "src/runtime").rglob("*.h"))
    assert len(files) > 3
    return {str(p.relative_to(source)): sha(p) for p in files}

def build(scratch, mode, source, delay_fusion, tail_replacement):
    out = scratch / "native" / mode
    out.mkdir(parents=True, exist_ok=False)
    scheduler, flags = mode_profile(scratch, mode)
    baseline = scratch / "lean-ready" / "web/spreadsheet-host.c"
    assert sha(source / "web/spreadsheet-host.c") == sha(baseline)
    compiler = os.environ.get("CC", "cc")
    common = [compiler, "-std=gnu11", "-O2", "-include", str(HO),
              f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={flags & 1}",
              f"-DRZ_HEAP_DEFER_BLOCKS={(flags >> 1) & 1}", f"-DRZ_HEAP_STABLE_TAIL={(flags >> 2) & 3}",
              "-DRZ_HEAP_CHANNEL_HEADS=0", f"-DRZ_HEAP_DELAY_FUSION={delay_fusion}", f"-DRZ_HEAP_TAIL_REPLACEMENT={tail_replacement}", "-DSHEET_SCHEDULER_BUILD",
              "-I", str(source / "web"), "-I", str(source / "src/runtime"),
              "-I", str(source / "web/.build"), str(HERE / "native.c")]
    commands, hashes = {}, {}
    before = inputs(source)
    for kind in ["production", "counted"]:
        binary = out / kind
        cmd = common + (["-DSHEET_INSTRUMENT"] if kind == "counted" else []) + ["-o", str(binary), "-lm"]
        subprocess.run(cmd, check=True)
        commands[kind], hashes[kind] = cmd, sha(binary)
    assert inputs(source) == before
    exclusive(out / "build.json", {"source": str(source), "inputs": before, "commands": commands,
                                   "binaries": hashes, "scheduler": scheduler, "flags": flags,
                                   "driverSha256": sha(HERE / "native.c"), "hoSha256": sha(HO), "delayFusion": delay_fusion, "tailReplacement": tail_replacement,
                                   "compiler": subprocess.check_output([compiler, "--version"], text=True)})

def run(scratch, modes, phase, samples, output):
    if output.exists():
        raise FileExistsError(output)
    fixture_dir = scratch / "fixtures"
    fixtures = [fixture_dir / f"{rows}-{scenario}.bin"
                for rows in [128, 1280] for scenario in ["dense", "sparse", "switch", "churn", "diamond"]]
    fixture_hashes = {p.name: sha(p) for p in fixtures}
    builds = {m: json.loads((scratch / "native" / m / "build.json").read_text()) for m in modes}
    verified = {}
    for mode, build in builds.items():
        for kind, digest in build["binaries"].items():
            assert sha(scratch / "native" / mode / kind) == digest
        if phase == "time":
            # A verification report belongs to the exact binary and fixture set.
            report = json.loads((scratch / "native" / mode / "verification.json").read_text())
            assert report["fixtures"] == fixture_hashes
            assert report["builds"][mode] == build
            verified[mode] = sha(scratch / "native" / mode / "verification.json")
    started = datetime.now(timezone.utc).isoformat()
    cases = []
    for i, fixture in enumerate(fixtures):
        rotated = modes[i % len(modes):] + modes[:i % len(modes)]
        results = {}
        for mode in rotated:
            build = builds[mode]
            results[mode] = {}
            for kind in (["production", "counted"] if phase == "verify" else ["production"]):
                with fixture.open("rb") as file:
                    result = json.loads(subprocess.check_output(
                        [scratch / "native" / mode / kind, "verify" if phase == "verify" else str(samples)],
                        stdin=file))
                assert (result["scheduler"], result["flags"]) == (build["scheduler"], build["flags"])
                assert result["disposed"]
                if phase == "time":
                    raw = result["samples"]
                    assert len(raw) == samples
                    values = sorted(s["coreNs"] / 1e6 for s in raw)
                    result["summaryMs"] = {"median": statistics.median(values),
                                           "p95": values[math.ceil(.95 * samples) - 1]}
                results[mode][kind] = result
        cases.append({"fixture": fixture.name, "order": rotated, "results": results})
    exclusive(output, {"phase": phase, "startedAt": started, "platform": platform.platform(),
                       "cpuInfo": Path("/proc/cpuinfo").read_text().split("\n\n")[0], "fixtures": fixture_hashes,
                       "builds": builds, "verification": verified, "cases": cases})
    if phase == "verify":
        for mode, build in builds.items():
            exclusive(scratch / "native" / mode / "verification.json",
                      {"fixtures": fixture_hashes, "builds": {mode: build},
                       "cases": [{"fixture": c["fixture"], "results": c["results"][mode]} for c in cases]})

parser = argparse.ArgumentParser()
parser.add_argument("scratch", type=Path)
sub = parser.add_subparsers(dest="command", required=True)
b = sub.add_parser("build")
b.add_argument("mode")
b.add_argument("source", type=Path)
b.add_argument("--delay-fusion", type=int, choices=[0, 1], default=0)
b.add_argument("--tail-replacement", type=int, choices=[0, 1], default=0)
for phase in ["verify", "time"]:
    p = sub.add_parser(phase)
    p.add_argument("output", type=Path)
    p.add_argument("modes", nargs="+")
    if phase == "time":
        p.add_argument("--samples", type=int, default=21)
args = parser.parse_args()
scratch = args.scratch.resolve()
if args.command == "build":
    build(scratch, args.mode, args.source.resolve(), args.delay_fusion, args.tail_replacement)
else:
    run(scratch, args.modes, args.command, getattr(args, "samples", 0), args.output)

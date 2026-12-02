#!/usr/bin/env python3
"""Compare actual compiler output across destination modes. Counts are the default."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import statistics
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
RUNTIME = ROOT / "src/runtime"
TERMINAL = ROOT / "experiments/destination-passing/terminal-call-opportunity"
MODES = {"off": (0, 0), "direct": (1, 0), "ho": (1, 1)}
KINDS = ("exact", "wrapper", "direct", "list", "map-scan", "adjust", "mixed")
CASES = {f"{k}-{density}": [k, active, idle, 64]
         for k in KINDS
         for density, active, idle in (("dense", 1024, 0), ("sparse", 32, 4064))}
SCHEDULERS = (0, 4)


def run(cmd, *, env=None):
    cmd = list(map(str, cmd))
    completed = subprocess.run(cmd, cwd=ROOT, text=True, capture_output=True, env=env)
    if completed.returncode:
        raise RuntimeError(f"Command failed ({completed.returncode}): {shlex.join(cmd)}\n"
                           f"{completed.stdout}\n{completed.stderr}")
    return completed.stdout


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def write_json(path, data):
    path.write_text(json.dumps(data, indent=2, sort_keys=True) + "\n")


def generate(compiler, source, out, stem, commands):
    cmd = [compiler, "--print-ast:rc", source, "-o", out / stem]
    commands.append(shlex.join(map(str, cmd)))
    rc = run(cmd)
    (out / f"{stem}.rc").write_text(re.sub(r"\x1b\[[0-9;]*m", "", rc))
    c = out / f"{stem}.c"
    assert c.exists()
    # Fail rather than measure a stale pre-experiment compiler.
    assert "RZ_DESTINATION_HO_ADAPTERS" in c.read_text(), c
    return c


def compile_host(cc, out, scheduler, mode, *, counted, terminal=False, sanitize=False, commands):
    dest, ho = MODES[mode]
    name = f"{'terminal' if terminal else 'model'}-s{scheduler}-{mode}"
    binary = out / (name + ("-counts" if counted else "-timing"))
    cmd = [cc, "-O1" if sanitize else "-O2" if counted else "-O3",
           "-I" + str(RUNTIME), "-I" + str(out),
           f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={dest}",
           f"-DRZ_HEAP_DESTINATION_HO={ho}"]
    if counted:
        cmd += ["-DRZ_HEAP_STATS"]
        if not terminal:
            cmd += ["-DDH_COUNT"]
    if sanitize:
        cmd += ["-g", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie", "-fsanitize=address,undefined"]
    if terminal:
        cmd += ['-DMODEL_HEADER="terminal.c"', TERMINAL.with_suffix(".c")]
    else:
        cmd += [HERE / "host.c"]
    cmd += ["-o", binary, "-lm"]
    commands.append(shlex.join(map(str, cmd)))
    run(cmd)
    return binary


def event_delta(result):
    return {k: result["events"][k] - result["setup"][k]
            for k in ("allocation_requests", "requested_bytes", "signal_allocations",
                      "reallocation_requests", "attempts", "hits")}


def verify(result, args, mode):
    assert result["teardown"]["heap_signals"] == result["teardown"]["live_edges"] == 0
    delta = event_delta(result)
    if args == ["controls"]:
        assert delta["attempts"] == (mode != "off")
        assert delta["hits"] == delta["signal_allocations"] == 0
    else:
        k, active, idle, events = args
        advances = active * events * (3 if k == "map-scan" else 1)
        assert delta["attempts"] == (advances if mode != "off" else 0)
        assert result["events"]["heap_signals"] == (active + idle) * (3 if k == "map-scan" else 1)
        assert len(result["event_digests"]) == events
        assert result["event_digests"][-1] == result["digest"]
        assert result["step_ns"] == 0
        expected_hits = 0
        if mode != "off" and k in ("direct", "map-scan"):
            expected_hits = advances
        if mode == "ho":
            if k in ("exact", "wrapper", "list"):
                expected_hits = advances
            elif k == "mixed":
                expected_hits = ((active + 1) // 2) * events
        assert delta["hits"] == expected_hits, (k, mode, delta, expected_hits)
        assert delta["signal_allocations"] == advances - expected_hits
    result["event_delta"] = delta


def compare(a, b):
    assert a["digest"] == b["digest"]
    assert a.get("event_digests") == b.get("event_digests")
    for phase in ("setup", "events", "teardown"):
        assert a[phase]["heap_signals"] == b[phase]["heap_signals"]


def count_matrix(args, out, commands):
    results = {}
    references = {}
    env = os.environ.copy()
    if args.sanitize:
        env.update(ASAN_OPTIONS="detect_leaks=1:halt_on_error=1", UBSAN_OPTIONS="halt_on_error=1")
    for scheduler in SCHEDULERS:
        terminal = {}
        for mode in MODES:
            exe = compile_host(args.cc, out, scheduler, mode, counted=True, sanitize=args.sanitize,
                               terminal=True, commands=commands)
            cmd = [exe]
            commands.append(shlex.join(map(str, cmd)))
            raw = run(cmd, env=env).strip()
            row = {k: int(v) for k, v in re.findall(r"(\w+)=(\d+)", raw)}
            assert row["roots"] == 1024 and row["events"] == 64
            n = 1024 * 64
            assert row["attempts"] == (n if mode != "off" else 0)
            assert row["hits"] == (n if mode == "ho" else 0)
            assert row["signals"] == n - row["hits"]
            terminal[mode] = row
        for mode in ("direct", "ho"):
            saved = terminal[mode]["hits"]
            assert terminal["off"]["allocs"] - terminal[mode]["allocs"] == saved
            assert terminal["off"]["bytes"] - terminal[mode]["bytes"] == 88 * saved
        results[f"s{scheduler}-original-terminal"] = terminal

        bins = {mode: compile_host(args.cc, out, scheduler, mode, counted=True,
                                   sanitize=args.sanitize, commands=commands) for mode in MODES}
        for case, argv in {**CASES, "controls": ["controls"]}.items():
            rows = {}
            for mode, exe in bins.items():
                cmd = [exe, *argv]
                commands.append(shlex.join(map(str, cmd)))
                row = json.loads(run(cmd, env=env))
                verify(row, argv, mode)
                if case in references:
                    compare(row, references[case])
                else:
                    references[case] = row
                rows[mode] = row
            results[f"s{scheduler}-{case}"] = rows
            if case == "exact-dense":
                for mode in MODES:
                    delta = rows[mode]["event_delta"]
                    for a, b in (("allocation_requests", "allocs"), ("requested_bytes", "bytes"),
                                 ("signal_allocations", "signals"), ("hits", "hits")):
                        assert delta[a] == terminal[mode][b], (scheduler, mode, delta, terminal[mode])
    return results


def timing_matrix(args, out, commands):
    # Pin entire serial child sequence to one CPU. Each adjacent pair has the
    # opposite order; rotate which variant begins successive pairs.
    assert args.cpu in os.sched_getaffinity(0), "CPU is outside allowed affinity"
    reference = json.loads(args.counts.read_text())["results"]
    assert args.repetitions >= 2 and args.repetitions % 2 == 0
    results = {}
    for scheduler in SCHEDULERS:
        bins = {mode: compile_host(args.cc, out, scheduler, mode, counted=False,
                                   commands=commands) for mode in MODES}
        for case, argv in CASES.items():
            key = f"s{scheduler}-{case}"
            samples = {mode: [] for mode in MODES}
            orders = []
            names = list(MODES)
            for rep in range(args.repetitions):
                offset = (rep // 2) % len(names)
                order = names[offset:] + names[:offset]
                if rep % 2:
                    order.reverse()
                orders.append(order)
                for mode in order:
                    cmd = ["taskset", "-c", args.cpu, bins[mode], *argv]
                    commands.append(shlex.join(map(str, cmd)))
                    row = json.loads(run(cmd))
                    compare(row, reference[key][mode])
                    assert row["step_ns"] > 0
                    samples[mode].append(row["step_ns"])
            paired = {"ho_over_direct": [h/d for h, d in zip(samples["ho"], samples["direct"])],
                      "direct_over_off": [d/o for d, o in zip(samples["direct"], samples["off"])]}
            results[key] = {"orders": orders, "samples_ns": samples, "paired_ratios": paired,
                            "median_ns": {m: statistics.median(v) for m, v in samples.items()},
                            "median_paired_ratios": {m: statistics.median(v) for m, v in paired.items()}}
    return results


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, required=True)
    p.add_argument("--cc", default="cc")
    p.add_argument("--output", type=Path, required=True, help="JSON result path")
    p.add_argument("--evidence", type=Path, required=True, help="new directory for generated C/RC, commands, and binaries")
    p.add_argument("--sanitize", action="store_true")
    p.add_argument("--timing", action="store_true", help="only run after timing coordination")
    p.add_argument("--cpu", type=int)
    p.add_argument("--repetitions", type=int, default=8)
    p.add_argument("--counts", type=Path, help="count JSON from the exact source/compiler used for timing")
    args = p.parse_args()
    if args.timing and (args.cpu is None or args.counts is None or args.sanitize):
        p.error("--timing requires --cpu and --counts, without --sanitize")
    args.compiler = args.compiler.resolve()
    out = args.evidence.resolve()
    out.mkdir(parents=True, exist_ok=False)
    commands = []
    hashes = {str(p.relative_to(ROOT)): sha(p) for p in
              (HERE / "host.c", HERE / "model.rizz", HERE / "run.py",
               TERMINAL.with_suffix(".c"), TERMINAL.with_suffix(".rizz"),
               ROOT / "src/lib/backend_c.ml", *sorted(RUNTIME.glob("*.h")))}
    metadata = {"revision": run(["git", "rev-parse", "HEAD"]).strip(),
                "compiler": str(args.compiler), "compiler_sha256": sha(args.compiler),
                "cc": run([args.cc, "--version"]).splitlines()[0],
                "source_hashes": hashes, "sanitizer": args.sanitize, "timing": args.timing,
                "cpu": args.cpu, "evidence_dir": str(out)}
    if args.timing:
        ref = json.loads(args.counts.read_text())
        assert ref["metadata"]["source_hashes"] == hashes
        assert ref["metadata"]["compiler_sha256"] == metadata["compiler_sha256"]
        assert not ref["metadata"]["timing"]
    try:
        generate(args.compiler, HERE / "model.rizz", out, "model", commands)
        generate(args.compiler, TERMINAL.with_suffix(".rizz"), out, "terminal", commands)
        metadata["generated_sha256"] = {p.name: sha(p) for p in sorted(out.glob("*.c"))}
        if args.timing:
            assert ref["metadata"]["generated_sha256"] == metadata["generated_sha256"]
            assert not ref["metadata"]["sanitizer"]
        results = timing_matrix(args, out, commands) if args.timing else count_matrix(args, out, commands)
        write_json(args.output, {"metadata": metadata, "results": results})
    finally:
        (out / "commands.txt").write_text("\n".join(commands) + "\n")
    print(args.output)


if __name__ == "__main__":
    main()

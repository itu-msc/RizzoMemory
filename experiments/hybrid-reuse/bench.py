#!/usr/bin/env python3
"""Replay the archived combined-frame applications with the current compiler.

Read the model, host, profiler, reference counts and runtime from Git object
5c7d403. No historical compiler is built or companion worktree is required.
"""
import argparse
import gzip
import hashlib
import importlib.util
import itertools
import json
import os
from pathlib import Path
import platform
import shlex
import statistics
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
REFERENCE = "5c7d403"
COMBINED = "experiments/combined-frame"
COUNT_PATH = f"{COMBINED}/results/native-counts.json.gz"
SUPPORT = (
    "experiments/frame-limited/bench.py",
    "experiments/destination-passing/profile.py",
    "experiments/destination-passing/profile.h",
    "experiments/destination-passing/driver.c",
)
ARCHIVE = (
    f"{COMBINED}/bench.py", f"{COMBINED}/app-driver.c", f"{COMBINED}/dashboard.rizz",
    COUNT_PATH, *SUPPORT, "experiments/destination-passing/model.rizz",
    "src/test/scheduler_model.rizz", "src/runtime", "src/stdlib",
    "web/spreadsheet.rizz", "web/todo.rizz", "web/model.rizz",
)
POLICIES = ("eager", "drop-guided", "hybrid", "disabled")
MODES = ("4", "4-defer-single-dest")
CASES = ("mk-sparse", "mk-dense", "map-sparse", "map-dense", "mixed", "list-heavy",
         "dashboard-sparse", "dashboard-dense", "todo", "web-frp")
sys.dont_write_bytecode = True


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def compiler_hashes():
    files = [p for folder in ("src/bin", "src/lib", "src/stdlib")
             for p in (ROOT / folder).rglob("*") if p.is_file()]
    files += [ROOT / p for p in ("dune-project", "dune", "rizzo.opam") if (ROOT / p).is_file()]
    return {str(p.relative_to(ROOT)): sha(p) for p in sorted(files)}


def archive(tmp):
    target = tmp / "archive"
    target.mkdir()
    tar = subprocess.check_output(["git", "archive", REFERENCE, *ARCHIVE], cwd=ROOT)
    subprocess.run(["tar", "-xf", "-", "-C", str(target)], input=tar, check=True)
    return target


def load_combined(archived):
    spec = importlib.util.spec_from_file_location("combined", archived / COMBINED / "bench.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def equal(actual, prior, label):
    # Report the first divergent field rather than a full profile in the terminal.
    if isinstance(prior, dict):
        assert set(actual) == set(prior), (label, actual.keys(), prior.keys())
        for key in prior:
            equal(actual[key], prior[key], f"{label}.{key}")
    else:
        assert actual == prior, (label, actual, prior)


def verify_prior(profile, prior, label, strict):
    for key in ("kind", "active", "idle", "event_count", "digest", "configuration"):
        equal(profile[key], prior[key], f"{label}.{key}")
    for phase in ("setup", "events", "teardown"):
        equal(profile[phase]["signals"], prior[phase]["signals"], f"{label}.{phase}.signals")
    equal(profile["event_delta"]["advances"], prior["event_delta"]["advances"], f"{label}.advances")
    if strict:
        for key in ("setup", "events", "teardown", "event_delta", "scheduler_delta"):
            equal(profile[key], prior[key], f"{label}.{key}")


def paired_timing(case, cases, records, plain, repetitions, execute, dp):
    names = list(records)
    samples, orders = {v: [] for v in names}, []
    for rep in range(repetitions):
        offset = (CASES.index(case) + rep // 2) % len(names)
        order = names[offset:] + names[:offset]
        if rep % 2:
            order.reverse()
        orders.append(order)
        for v in order:
            trial = execute([plain[v], *cases[case]], run=True)
            dp.same_workload(trial, records[v]["profile"])
            assert trial["configuration"] == records[v]["profile"]["configuration"]
            assert trial["event_count"] == len(trial["event_ns"]) == cases[case][-1]
            assert trial["step_ns"] == sum(trial["event_ns"]) > 0
            samples[v].append(trial["event_ns"])
    means = {v: [statistics.mean(events) for events in runs] for v, runs in samples.items()}
    pairs = {}
    for a, b in itertools.permutations(names, 2):
        if not (b.startswith("hybrid/") and a.split("/")[1] == b.split("/")[1]
                and not a.startswith("hybrid/")):
            continue
        pairs[f"{b}_vs_{a}"] = {
            "baseline": a, "variant": b,
            "paired_ns_per_event_delta": dp.summarize([y - x for x, y in zip(means[a], means[b])]),
            "paired_variant_over_baseline_ratio": dp.summarize([y / x for x, y in zip(means[a], means[b])]),
        }
    return {"orders": orders, "event_ns": samples,
            "run_mean_ns_per_event": {v: dp.summarize(m) for v, m in means.items()},
            "paired_comparisons": pairs}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--case", action="append", choices=CASES)
    parser.add_argument("--reuse", "--reuse-mode", action="append", choices=POLICIES)
    parser.add_argument("--mode", action="append", choices=MODES)
    parser.add_argument("--repetitions", "--timing-repetitions", type=int, default=0,
                        help="Serial paired samples using plain O3 binaries; zero means counts only")
    parser.add_argument("--cpu", type=int, help="CPU for run subprocesses (default last allowed)")
    args = parser.parse_args()
    if args.output.exists() or args.repetitions < 0:
        parser.error("Use a fresh output file and nonnegative repetitions")
    allowed = sorted(os.sched_getaffinity(0))
    cpu = allowed[-1] if args.cpu is None else args.cpu
    if cpu not in allowed:
        parser.error(f"CPU {cpu} is outside allowed affinity {allowed}")
    cases = list(dict.fromkeys(args.case or CASES))
    policies = [p for p in POLICIES if not args.reuse or p in args.reuse]
    modes = [m for m in MODES if not args.mode or m in args.mode]
    variants = [(r, m) for r, m in itertools.product(policies, modes)]
    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-O3", "-std=c11"]
    commands = []

    def execute(cmd, run=False):
        cmd = [str(x) for x in cmd]
        if run:
            cmd = ["taskset", "-c", str(cpu), *cmd]
        commands.append(cmd)
        proc = subprocess.run(cmd, cwd=ROOT, check=False, text=True,
                              stdout=subprocess.PIPE if run else sys.stderr,
                              stderr=subprocess.PIPE if run else None)
        if proc.returncode:
            if run:
                print(proc.stderr, file=sys.stderr)
                print(proc.stdout[-1000:], file=sys.stderr)
            proc.check_returncode()
        return json.loads(proc.stdout) if run else None

    result = {
        "revision": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
        "status": subprocess.check_output(["git", "status", "--porcelain"], cwd=ROOT, text=True),
        "reference_revision": subprocess.check_output(["git", "rev-parse", REFERENCE], cwd=ROOT, text=True).strip(),
        "compiler": subprocess.check_output([*cc, "--version"], text=True).splitlines()[0],
        "rizzoc_source_sha256": compiler_hashes(), "profile_script_sha256": sha(Path(__file__)),
        "perceus": "off", "target": "native", "flags": flags,
        "counted_extra_flags": ["-DDP_PROFILE", "-DRZ_HEAP_STATS"],
        "cpu_affinity": {"allowed": allowed, "benchmark_cpu": cpu, "policy": "taskset",
                         "machine": platform.machine(), "kernel": platform.release(),
                         "cpu_model": next((l.split(":", 1)[1].strip()
                                            for l in Path("/proc/cpuinfo").read_text().splitlines()
                                            if l.startswith("model name")), None)},
        "timing_repetitions": args.repetitions, "invocation": [sys.executable, *sys.argv],
        "commands": commands, "generated": {}, "variants": {}, "cases": {},
        "count_comparisons": {}, "timing": {},
        "allocation_scope": "Runtime allocator calls and requested payload bytes. Per-kind allocations include logical realloc requests.",
        "reuse_scope": "Compiler reset/reuse counters subtract builtin Later sync counters. Unique reset and actual storage reuse are separate metrics.",
        "timing_scope": "rz_step only, uninstrumented O3 binaries. Paired statistics use run means.",
    }
    with tempfile.TemporaryDirectory(prefix="rizzo-hybrid-reuse-") as path:
        tmp = Path(path)
        archived = archive(tmp)
        reference = json.loads(gzip.decompress((archived / COUNT_PATH).read_bytes()))
        # The archived frame script's standalone main changed after the
        # reference run. Recover the exact profiler used by that run.
        profiler = SUPPORT[0]
        result["archived_frame_profiler_sha256"] = sha(archived / profiler)
        (archived / profiler).write_bytes(subprocess.check_output(
            ["git", "show", f"{reference['revision']}:{profiler}"], cwd=ROOT))
        result["frame_profiler_revision"] = reference["revision"]
        combined = load_combined(archived)
        frame, dp = combined.frame, combined.dp
        runtime = archived / "src/runtime"
        inputs, input_hashes = combined.source()
        assert tuple(combined.CASES) == CASES
        result["case_arguments"] = {c: combined.CASES[c] for c in cases}
        result["inputs"] = input_hashes
        result["combined_source_sha256"] = hashlib.sha256(inputs.encode()).hexdigest()
        result["driver_sha256"] = sha(archived / COMBINED / "app-driver.c")
        result["combined_bench_sha256"] = sha(archived / COMBINED / "bench.py")
        result["support_sha256"] = {p: sha(archived / p) for p in SUPPORT}
        result["runtime_sha256"] = {p.name: sha(p) for p in sorted(runtime.glob("*.h"))}
        result["stdlib_sha256"] = {p.name: sha(p) for p in sorted((archived / "src/stdlib").glob("*")) if p.is_file()}
        result["reference_counts_sha256"] = sha(archived / COUNT_PATH)
        result["reference_counts_revision"] = reference["revision"]
        for key in ("inputs", "combined_source_sha256", "driver_sha256", "support_sha256", "runtime_sha256"):
            equal(result[key], reference[key], key)
        equal(result["combined_bench_sha256"], reference["profiler_sha256"], "archived bench")
        # Compile with the current checkout's compiler and the same library source
        # as the archive. Assert that this is also the current checkout's stdlib.
        for name, h in result["stdlib_sha256"].items():
            equal(sha(ROOT / "src/stdlib" / name), h, f"stdlib/{name}")
        (tmp / "src").symlink_to(archived / "src", target_is_directory=True)
        (tmp / "model.rizz").write_text(inputs)
        frame.instrument_runtime(tmp / "runtime")
        result["instrumented_runtime_sha256"] = {p.name: sha(p) for p in sorted((tmp / "runtime").glob("*.h"))}
        for reuse in policies:
            generated = tmp / reuse
            counted = generated / "counted"
            counted.mkdir(parents=True)
            execute(["opam", "exec", "--", "dune", "exec", "--disable-promotion", "--build-dir", tmp / "build",
                     "rizzoc", "--", "--reuse-mode", reuse, "--perceus", "off",
                     "--overwrite-stdpath", archived / "src/stdlib", tmp / "model.rizz",
                     "-o", generated / "model"])
            sites, reset_sites = frame.instrument_generated(generated / "model.c", counted / "model.c", reuse)
            result["generated"][reuse] = {"sha256": sha(generated / "model.c"),
                "instrumented_sha256": sha(counted / "model.c"), "return_sites": sites,
                "reuse_sites": reset_sites}
        plain, counted = {}, {}
        for reuse, mode in variants:
            v = f"{reuse}/{mode}"
            mode_flags = dp.mode_flags(mode)
            configuration = dict(zip(("scheduler", "destination", "defer_blocks", "stable_tail", "channel_heads"),
                                     [int(f.split("=")[1]) for f in mode_flags], strict=True))
            equal(configuration, reference["variants"][f"eager/{mode}"]["configuration"], v)
            result["variants"][v] = {"reuse": reuse, "flags": mode_flags, "configuration": configuration}
            driver = archived / COMBINED / "app-driver.c"
            counted[v] = tmp / f"{reuse}-{mode}-counted"
            execute([*cc, *flags, *mode_flags, *result["counted_extra_flags"],
                     f"-I{tmp / 'runtime'}", f"-I{tmp / reuse / 'counted'}", driver, "-o", counted[v], "-lm"])
            if args.repetitions:
                plain[v] = tmp / f"{reuse}-{mode}-plain"
                execute([*cc, *flags, *mode_flags, f"-I{runtime}", f"-I{tmp / reuse}", driver, "-o", plain[v], "-lm"])
        for case in cases:
            records = result["cases"].setdefault(case, {})
            for reuse, mode in variants:
                v = f"{reuse}/{mode}"
                print(case, v, flush=True)
                raw = execute([counted[v], *combined.CASES[case]], run=True)
                assert raw["configuration"] == result["variants"][v]["configuration"]
                assert raw["event_count"] == combined.CASES[case][-1] and raw["step_ns"] == 0
                frame.verify(raw, mode.removesuffix("-dest"), int(mode.endswith("-dest")), reuse)
                prior = reference["cases"][case][v if reuse != "hybrid" else f"eager/{mode}"]["profile"]
                verify_prior(raw, prior, f"{case}/{v}", strict=reuse != "hybrid")
                for old in records.values():
                    dp.same_workload(raw, old["profile"])
                    assert raw["event_delta"]["advances"] == old["profile"]["event_delta"]["advances"]
                records[v] = {"profile": raw, "archived_reference_match": "all counts and digest" if reuse != "hybrid"
                              else "digest, live signals, configuration and advances"}
            result["count_comparisons"][case] = {
                f"hybrid/{mode}_vs_{reuse}/{mode}":
                    dp.diff(records[f"hybrid/{mode}"]["profile"]["event_delta"],
                            records[f"{reuse}/{mode}"]["profile"]["event_delta"])
                for mode in modes for reuse in policies if reuse != "hybrid" and "hybrid" in policies
            }
            if args.repetitions:
                result["timing"][case] = paired_timing(case, combined.CASES, records, plain,
                                                       args.repetitions, execute, dp)
        equal(compiler_hashes(), result["rizzoc_source_sha256"], "compiler inputs unchanged during run")
        with args.output.open("x") as out:
            json.dump(result, out, indent=2)
            out.write("\n")


if __name__ == "__main__":
    main()

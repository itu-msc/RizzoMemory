#!/usr/bin/env python3
"""Compare baseline and destination modes using separate counted and timing builds."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tempfile
import statistics
import platform
import sys
import math

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
RUNTIME = ROOT / "src/runtime"
CASES = {
    "mk-sparse": ["mk", 32, 4064, 128],
    "mk-dense": ["mk", 1024, 0, 128],
    "map-sparse": ["map", 32, 4064, 128],
    "map-dense": ["map", 1024, 0, 128],
    "mixed": ["mixed", 128, 0, 68],
    "list-heavy": ["heavy", 256, 0, 128],
}
# Explicit definitions make the entire factorial matrix reproducible and keep
# separate heads experiments from accidentally changing the main comparison.
def mode_flags(name):
    mode, *features = name.split("-")
    return [f"-DRZ_HEAP_SCHEDULER={mode}",
            f"-DRZ_HEAP_DESTINATION={int('dest' in features)}",
            f"-DRZ_HEAP_DEFER_BLOCKS={int('defer' in features)}",
            f"-DRZ_HEAP_STABLE_TAIL={2 if 'single' in features else 1 if 'stable' in features else 0}",
            f"-DRZ_HEAP_CHANNEL_HEADS={int('heads' in features)}"]


MODES = {name: mode_flags(name) for name in (
    "0", "0-dest", "3", "3-single", "3-dest", "3-single-dest",
    "4", "4-dest", "4-stable", "4-stable-dest", "4-defer", "4-single", "4-defer-single",
    "4-defer-dest", "4-single-dest", "4-defer-single-dest",
    "4-defer-stable", "4-defer-stable-dest", "4-heads-defer-single-dest",
)}


def run(cmd, **kwargs):
    return subprocess.run([str(x) for x in cmd], cwd=ROOT, check=True, **kwargs)


def replace_one(text, old, new):
    if text.count(old) != 1:
        raise RuntimeError(f"Expected one instrumentation site, got {text.count(old)}: {old}")
    return text.replace(old, new)


def instrument_runtime(path):
    shutil.copytree(RUNTIME, path)
    shutil.copy(HERE / "profile.h", path / "profile.h")
    (path / "allocation.h").write_text('''#pragma once
#include "profile.h"
#define rz_malloc(size) dp_alloc(size, DP_OTHER)
#define rz_free dp_free
''')
    core = (path / "core.h").read_text()
    for old, new in [
        ("rz_malloc(sizeof(rz_object_t) + num_fields * sizeof(rz_box_t))",
         "dp_alloc(sizeof(rz_object_t) + num_fields * sizeof(rz_box_t), DP_CTOR)"),
        ("rz_malloc(sizeof(rz_string_t) + len + 1)", "dp_alloc(sizeof(rz_string_t) + len + 1, DP_STRING)"),
        ("rz_malloc(size);", "dp_alloc(size, DP_PAP);"),
        ("if (obj) obj->header.refcount++;", "if (obj) { ++dp.pointer_inc; obj->header.refcount++; }"),
        ("rz_refcount_t new_count = --obj->header.refcount;", "++dp.pointer_dec;\n    rz_refcount_t new_count = --obj->header.refcount;"),
        ("/* reset-shared */", "/* reset-shared */\n    if (obj->header.refcount == 1) ++dp.object_reset_unique;\n    else ++dp.object_reset_shared;"),
        ("/* reuse-unique */", "/* reuse-unique */\n    ++dp.object_reused;"),
    ]:
        core = replace_one(core, old, new)
    (path / "core.h").write_text(core)
    rizzo = (path / "rizzo.h").read_text()
    for ty in ("rz_signal_list_t", "rz_port_output_list_t"):
        rizzo = replace_one(rizzo, f"({ty} *)malloc(", f"({ty} *)rz_malloc(")
        rizzo = replace_one(rizzo, f"({ty} *)realloc(", f"({ty} *)dp_realloc(")
    (path / "rizzo.h").write_text(rizzo)
    heap = (path / "heap.h").read_text()
    for old, new in [
        ("obj == NULL ? rz_malloc(sizeof(*sig)) : (rz_signal_t *)obj;",
         "obj == NULL ? dp_alloc(sizeof(*sig), DP_SIGNAL) : (rz_signal_t *)obj;\n    dp_signal_created(sig, obj == NULL);"),
        ("rz_free(sig);", "++dp.signal_frees;\n    rz_free(sig);"),
        ("if (obj->header.refcount != 1)", "if (obj->header.refcount == 1) ++dp.signal_reset_unique;\n    else ++dp.signal_reset_shared;\n    if (obj->header.refcount != 1)"),
        ("rz_refcount_dec_box(sig->head);\n#if RZ_HEAP_DESTINATION",
         "rz_refcount_dec_box(sig->head);\n    dp_advance_begin();\n#if RZ_HEAP_DESTINATION"),
        ("RZ_HEAP_STAT(destination_hits, +=, 1);",
         """RZ_HEAP_STAT(destination_hits, +=, 1);
        dp_stage_result(
            (dest.head.kind == RZ_BOX_PTR && dest.head.as.obj != NULL) +
            (dest.tail.kind == RZ_BOX_PTR && dest.tail.as.obj != NULL));"""),
        ("rz_signal_t *advanced = (rz_signal_t *)rz_unbox_ptr(result);",
         """rz_signal_t *advanced = (rz_signal_t *)rz_unbox_ptr(result);
    assert(advanced != NULL);
    dp_result(advanced, advanced->_base.refcount == 1,
              (advanced->head.kind == RZ_BOX_PTR && advanced->head.as.obj != NULL) +
              (advanced->tail.kind == RZ_BOX_PTR && advanced->tail.as.obj != NULL));"""),
        ("sig->tail = advanced->tail;\n    rz_refcount_dec_box(result);",
         "sig->tail = advanced->tail;\n    rz_refcount_dec_box(result);\n    assert(dp_expected_free == NULL);"),
    ]:
        heap = replace_one(heap, old, new)
    (path / "heap.h").write_text(heap)


def instrument_generated(path, output):
    """Mark actual signal allocations on terminal ctor/reuse return sites.

    The destination branch can return a filled slot rather than a boxed signal.
    Mark its logical constructor separately and never inspect the marker.
    """
    lines = path.read_text().splitlines()
    sites = []
    fun = None
    insertions = {}
    for i, line in enumerate(lines):
        match = re.fullmatch(r"rz_box_t (\w+)\(.*\) \{", line)
        if match:
            fun = match[1]
        match = re.fullmatch(r"(\s*)rz_box_t (\w+) = rz_make_ptr_sig\((rz_signal_ctor|rz_reuse_signal)\(.*\)\);", line)
        if not match:
            continue
        j = i + 1
        # Terminal cleanup of unrelated owned values may follow construction.
        while j < len(lines) and (lines[j].strip() == "#endif" or
                                  re.fullmatch(r"\s*rz_refcount_dec_box\((?!"
                                               + re.escape(match[2]) + r"\))\w+\);", lines[j])):
            j += 1
        if j == len(lines) or lines[j].strip() != f"return {match[2]};":
            continue
        indent, var, ctor = match.groups()
        site = 1 if ctor == "rz_signal_ctor" else 2
        sites.append({"function": fun, "generated_line": i + 1,
                      "kind": "RCtor Signal" if site == 1 else "RReuse Signal"})
        mark = f"dp_mark_return(rz_unbox_ptr({var}), {site});"
        insertions[i] = indent + mark
        if i >= 3 and lines[i - 1].strip() == "#else" and lines[i - 3].strip() == "#if RZ_HEAP_DESTINATION":
            helper = "rz_destination_signal" if site == 1 else "rz_destination_reuse_signal"
            assert re.fullmatch(rf"\s*rz_box_t {re.escape(var)} = {helper}\(.*\);", lines[i - 2])
            insertions[i - 2] = (indent + f"if (rz_dest && rz_dest->filled) dp_mark_stage({site});"
                                 + f" else {mark}")
            sites[-1]["destination_generated_line"] = i - 1
    assert any(s["kind"] == "RCtor Signal" for s in sites)
    assert any(s["kind"] == "RReuse Signal" for s in sites)
    helper_sites = {i + 1 for i, line in enumerate(lines)
                    if re.fullmatch(r"\s*rz_box_t \w+ = rz_destination_(?:reuse_)?signal\(.*\);", line)}
    assert helper_sites and helper_sites == {s["destination_generated_line"] for s in sites
                                             if "destination_generated_line" in s}
    output.write_text("\n".join(line + ("\n" + insertions[i] if i in insertions else "")
                                for i, line in enumerate(lines)) + "\n")
    return sites


def diff(new, old):
    return {k: diff(v, old[k]) if isinstance(v, dict) else v - old[k] for k, v in new.items()}


def verify_configuration(result, mode):
    expected = dict(zip(("scheduler", "destination", "defer_blocks", "stable_tail", "channel_heads"),
                        (int(flag.split("=")[1]) for flag in MODES[mode]), strict=True))
    assert result["configuration"] == expected, (mode, result["configuration"], expected)


def verify(result, mode):
    counts = result["events"]["profile"]["counts"]
    events = diff(counts, result["setup"]["profile"]["counts"])
    assert events["signal_creations"] == events["signal_fresh"] + events["signal_reused"]
    assert events["result_created_here_unique"] == events["result_fresh_unique"] + events["result_reused_unique"]
    assert events["result_fresh_unique"] == sum(events[k] for k in (
        "result_return_ctor_fresh_unique", "result_return_reuse_fresh_unique", "result_other_fresh_unique"))
    assert events["advances"] == events["boxed_results"] + events["stage_results"]
    assert events["stage_results"] == events["stage_return_ctor"] + events["stage_return_reuse"]
    assert events["stage_payload_pointer_transfers"] <= 2 * events["stage_results"]
    assert events["result_created_here_unique"] <= events["result_created_here"] <= events["boxed_results"]
    assert events["result_created_here_unique"] <= events["result_unique"] <= events["boxed_results"]
    assert events["result_payload_pointer_dec"] <= events["result_payload_pointer_inc"] <= 2 * events["boxed_results"]
    assert events["result_immediate_free"] == events["result_unique"]
    for key, expected in (("destination_attempts", events["advances"]), ("destination_hits", events["stage_results"])):
        n = result["events"][key] - result["setup"][key]
        assert n == (expected if mode.endswith("-dest") else 0), (key, n, expected)
        events[key] = n
    if mode.endswith("-dest"):
        assert events["stage_results"] > 0
    else:
        assert events["stage_results"] == 0
    assert result["teardown"]["signals"] == 0
    assert events["result_fresh_unique"] <= events["signal_fresh"] == events["allocations"]["signal"]["alloc"]
    for a in result["teardown"]["profile"]["counts"]["allocations"].values():
        assert a["alloc"] == a["free"] and a["alloc_bytes"] == a["free_bytes"], a
    result["event_delta"] = events
    result["scheduler_delta"] = diff(result["events"]["scheduler"], result["setup"]["scheduler"])


def same_workload(a, b):
    assert a["digest"] == b["digest"], (a["digest"], b["digest"])
    assert all(a[p]["signals"] == b[p]["signals"] for p in ("setup", "events", "teardown"))


def summarize(samples):
    ordered = sorted(samples)
    return {"median": statistics.median(ordered),
            "p95": ordered[math.ceil(0.95 * len(ordered)) - 1]}


def run_timing(case, modes, plain, repetitions, execute, references, case_index):
    # Each repetition runs all requested modes once. Reverse successive orders
    # and rotate the starting point every pair to avoid a fixed order bias.
    orders, samples = [], {mode: [] for mode in modes}
    individual = {mode: [] for mode in modes}
    for rep in range(repetitions):
        offset = (case_index + rep // 2) % len(modes)
        order = modes[offset:] + modes[:offset]
        if rep % 2:
            order = order[::-1]
        orders.append(order)
        for mode in order:
            result = execute([plain[mode], *CASES[case]], benchmark=True)
            same_workload(result, references[mode]["profile"])
            verify_configuration(result, mode)
            assert result["event_count"] == CASES[case][-1]
            samples[mode].append(result["step_ns"])
            individual[mode].append(result["event_ns"])
    event_count = CASES[case][-1]
    means = {m: [ns / event_count for ns in samples[m]] for m in modes}
    comparisons = {}
    for base in ("0", "4"):
        dest = base + "-dest"
        if base in means and dest in means:
            pairs = list(zip(means[base], means[dest]))
            comparisons[dest] = {
                "baseline_mode": base,
                "paired_ns_per_event_delta": summarize([d - b for b, d in pairs]),
                "paired_destination_over_baseline_ratio": summarize([d / b for b, d in pairs]),
            }
    return {"orders": orders, "step_ns": samples, "event_ns": individual,
            "individual_event_ns": {m: summarize([ns for run in individual[m] for ns in run]) for m in modes},
            "run_mean_ns_per_event": {m: summarize(means[m]) for m in modes},
            "paired_comparisons": comparisons}


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--mode", action="append", choices=MODES)
    parser.add_argument("--case", action="append", choices=CASES)
    parser.add_argument("--sanitize", action="store_true")
    parser.add_argument("--wasm", action="store_true", help="Count the compiled host in Emscripten/Node instead of native C")
    parser.add_argument("--timing-repetitions", "--repetitions", type=int, default=0,
                        help="Number of paired uninstrumented O3 timing runs per case (default: 0)")
    parser.add_argument("--cpu", type=int, help="CPU for benchmark subprocesses (default: last allowed CPU)")
    args = parser.parse_args()
    baseline_path = HERE / "baseline.json"
    if args.output.resolve() in (baseline_path.resolve(), (HERE / "model.rizz").resolve()):
        parser.error("Choose a new output path; preserve baseline.json and model.rizz")
    if args.wasm and (args.sanitize or args.timing_repetitions):
        parser.error("Wasm profile supports untimed counts only")
    if args.timing_repetitions < 0 or (args.sanitize and args.timing_repetitions):
        parser.error("Timing requires nonnegative repetitions and a nonsanitized O3 build")
    allowed_cpus = sorted(os.sched_getaffinity(0))
    cpu = args.cpu if args.cpu is not None else allowed_cpus[-1]
    if cpu not in allowed_cpus:
        parser.error(f"CPU {cpu} is outside allowed affinity {allowed_cpus}")
    cc = shlex.split(os.environ.get("EMCC", "emcc") if args.wasm else os.environ.get("CC", "cc"))
    flags = ["-O3", "-std=c11"]
    if args.wasm:
        flags += ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1"]
    if args.sanitize:
        flags = ["-O1", "-g", "-std=c11", "-fno-omit-frame-pointer", "-fsanitize=address,undefined",
                 "-fno-sanitize-recover=all", "-fno-pie", "-no-pie"]
    modes = list(dict.fromkeys(args.mode or ["0", "0-dest", "4", "4-dest"]))
    cases = list(dict.fromkeys(args.case or CASES))
    baseline = json.loads(baseline_path.read_text())
    commands = []
    affinity_prefix = ["taskset", "-c", str(cpu)]

    def execute(cmd, benchmark=False, **kwargs):
        command = [str(x) for x in cmd]
        if benchmark:
            command = affinity_prefix + (["node"] if args.wasm else []) + command
        commands.append(command)
        try:
            result = run(command, **({"capture_output": True, "text": True} if benchmark else kwargs))
        except subprocess.CalledProcessError as exc:
            if exc.stderr:
                print(exc.stderr, file=sys.stderr)
            raise
        return json.loads(result.stdout) if benchmark else result

    with tempfile.TemporaryDirectory(prefix="rizzo-dp-") as d:
        d = Path(d)
        (d / "src").symlink_to(ROOT / "src", target_is_directory=True)
        source = (ROOT / "src/test/scheduler_model.rizz").read_text()
        source, entries = re.subn(r"^fun entry _ = retain_scheduler_model \(.*\)$", "", source, flags=re.MULTILINE)
        assert entries == 1
        source += "\n" + (HERE / "model.rizz").read_text()
        source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy)\n"
        (d / "model.rizz").write_text(source)
        execute(["opam", "exec", "--", "dune", "exec", "--disable-promotion", "--build-dir", d / "build",
                 "rizzoc", "--", d / "model.rizz", "-o", d / "model"], stdout=subprocess.DEVNULL)
        profile = d / "counted"
        profile.mkdir()
        instrument_runtime(d / "runtime")
        sites = instrument_generated(d / "model.c", profile / "model.c")
        results = {"target": "wasm-node" if args.wasm else "native",
                   "working_tree_status": execute(["git", "status", "--porcelain"], capture_output=True, text=True).stdout,
                   "git_head": execute(["git", "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip(),
                   "compiler": execute([*cc, "--version"], capture_output=True, text=True).stdout.splitlines()[0],
                   "flags": flags, "counted_extra_flags": ["-DDP_PROFILE", "-DRZ_HEAP_STATS"],
                   "timing_repetitions": args.timing_repetitions,
                   "timing_scope": "rz_step only; paired run means and separate individual event samples",
                   "allocation_scope": "runtime allocations and logical realloc requests; excludes driver/model oracle and profiler metadata",
                   "runtime_stats_scope": "setup and events are cumulative; heap init resets destination counters before teardown",
                   "profiler_sha256": {name: hashlib.sha256((HERE / name).read_bytes()).hexdigest()
                                       for name in ("profile.py", "profile.h", "driver.c")},
                   "cpu_affinity": {"allowed": allowed_cpus, "benchmark_cpu": cpu, "policy": "taskset",
                                    "machine": platform.machine(), "kernel": platform.release(),
                                    "cpu_model": next((l.split(":", 1)[1].strip() for l in
                                                       Path("/proc/cpuinfo").read_text().splitlines()
                                                       if l.startswith("model name")), None)},
                   "invocation": [sys.executable, *sys.argv],
                   "commands": commands,
                   "baseline_sha256": hashlib.sha256(baseline_path.read_bytes()).hexdigest(),
                   "generated_sha256": hashlib.sha256((d / "model.c").read_bytes()).hexdigest(),
                   "combined_source_sha256": hashlib.sha256(source.encode()).hexdigest(),
                   "runtime_sha256": {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in sorted(RUNTIME.glob("*.h"))},
                   "generated_return_sites": sites, "mode_flags": {m: MODES[m] for m in modes},
                   "cases": {}, "timing": {}}
        plain, counted = {}, {}
        for mode in modes:
            suffix = ".cjs" if args.wasm else ""
            plain[mode] = d / f"plain-{mode}{suffix}"
            counted[mode] = d / f"counted-{mode}{suffix}"
            for binary, includes, extra in [
                (plain[mode], [d, RUNTIME], []),
                (counted[mode], [profile, d / "runtime"], results["counted_extra_flags"]),
            ]:
                execute([*cc, *flags, *MODES[mode], *extra, *(f"-I{x}" for x in includes),
                         HERE / "driver.c", "-o", binary, "-lm"])
        for case_index, case in enumerate(cases):
            command = CASES[case]
            by_mode = results["cases"].setdefault(case, {})
            for mode in modes:
                print(f"{mode} {case}", flush=True)
                raw = execute([counted[mode], *command], benchmark=True)
                ref = execute([plain[mode], *command], benchmark=True)
                assert raw["event_count"] == ref["event_count"] == command[-1]
                same_workload(raw, ref)
                verify_configuration(raw, mode)
                verify_configuration(ref, mode)
                verify(raw, mode)
                for old in by_mode.values():
                    same_workload(raw, old["profile"])
                    assert raw["event_delta"]["advances"] == old["profile"]["event_delta"]["advances"]
                old_mode = "0" if mode.startswith("0") else "4"
                baseline_profile = baseline["cases"][case][old_mode]["profile"]
                same_workload(raw, baseline_profile)
                assert raw["event_delta"]["advances"] == baseline_profile["event_delta"]["advances"]
                if mode == old_mode and not args.wasm:
                    # The preserved baseline measures the same event region,
                    # even though the new profiler also counts runtime setup lists.
                    for key, value in baseline_profile["event_delta"].items():
                        assert raw["event_delta"][key] == value, (case, mode, key, raw["event_delta"][key], value)
                by_mode[mode] = {"profile": raw, "uncounted": ref}
            if args.timing_repetitions:
                results["timing"][case] = run_timing(case, modes, plain, args.timing_repetitions,
                                                     execute, by_mode, case_index)
        args.output.write_text(json.dumps(results, indent=2) + "\n")


if __name__ == "__main__":
    main()

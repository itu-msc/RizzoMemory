#!/usr/bin/env python3
"""Compare compiler reuse policies and destination passing on the same Rizzo workloads.

Reuses experiments/destination-passing/profile.py, profile.h, model.rizz and
driver.c. Only temporary copies of the runtime and generated C are instrumented.
"""
import argparse
import hashlib
import importlib.util
import itertools
import json
import os
from pathlib import Path
import platform
import re
import shlex
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
PRIOR = HERE.parent / "destination-passing"
# Do not leave generated files alongside the preserved profiler.
sys.dont_write_bytecode = True
spec = importlib.util.spec_from_file_location("destination_profiler", PRIOR / "profile.py")
dp = importlib.util.module_from_spec(spec)
spec.loader.exec_module(dp)
ROOT, RUNTIME, CASES = dp.ROOT, dp.RUNTIME, dp.CASES
REUSE_MODES = ("eager", "drop-guided", "disabled")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def instrument_runtime(path):
    dp.instrument_runtime(path)
    # The prior profiler treats realloc as a logical free/alloc pair. Record
    # allocator calls separately so they cannot be mistaken for malloc/free.
    header = path / "profile.h"
    text = header.read_text()
    for old, new in [
        ("X(advances) X(boxed_results)",
         "X(malloc_calls) X(malloc_requested_bytes) X(free_calls) X(free_requested_bytes) "
         "X(realloc_calls) X(realloc_old_bytes) X(realloc_new_bytes) "
         "X(builtin_object_reset_unique) X(builtin_object_reset_shared) X(builtin_object_reused) "
         "X(advances) X(boxed_results)"),
        ("++dp.alloc[kind];\n    dp.alloc_bytes[kind] += bytes;\n    return p + 1;",
         "++dp.malloc_calls;\n    dp.malloc_requested_bytes += bytes;\n"
         "    ++dp.alloc[kind];\n    dp.alloc_bytes[kind] += bytes;\n    return p + 1;"),
        ("free(m);", "++dp.free_calls;\n    dp.free_requested_bytes += m->m.bytes;\n    free(m);"),
        ("m->m.bytes = bytes;", "m->m.bytes = bytes;\n    ++dp.realloc_calls;\n"
         "    dp.realloc_old_bytes += old_bytes;\n    dp.realloc_new_bytes += bytes;"),
    ]:
        text = dp.replace_one(text, old, new)
    header.write_text(text)

    # RZ_TAG_LATER_SYNC in rz_advance (heap.h) is the only builtin that
    # resets/recycles objects. rz_signal_ctor calls rz_reuse_signal with
    # NULL, which allocates fresh storage, not a recycled signal.
    heap = path / "heap.h"
    text = dp.replace_one(
        heap.read_text(), "rz_object_t *ll = rz_reset_object(later);",
        "rz_object_t *ll = rz_reset_object(later);\n"
        "        if (ll) ++dp.builtin_object_reset_unique;\n"
        "        else ++dp.builtin_object_reset_shared;")
    for branch in ("both", "left", "right"):
        site = f"rz_object_t *{branch} = rz_reuse_object(ll,"
        text = dp.replace_one(text, site, "if (ll) ++dp.builtin_object_reused;\n            " + site)
    heap.write_text(text)


def instrument_generated(source, output, reuse):
    # Adapted from destination-passing/profile.py:instrument_generated.
    # Disabled and drop-guided policy need not emit any terminal RReuse sites.
    lines = source.read_text().splitlines()
    # Check every generated call, including nonterminal constructors and
    # reset expressions, not only the terminal return sites marked below.
    reuse_sites = {helper: [i + 1 for i, line in enumerate(lines)
                            if re.search(rf"\b{helper}\s*\(", line)]
                   for helper in ("rz_reset_object", "rz_reset_signal",
                                  "rz_reuse_object", "rz_reuse_signal",
                                  "rz_destination_reuse_signal")}
    if reuse == "disabled":
        assert not any(reuse_sites.values()), reuse_sites
    sites, insertions = [], {}
    fun = None
    for i, line in enumerate(lines):
        match = re.fullmatch(r"rz_box_t (\w+)\(.*\) \{", line)
        if match:
            fun = match[1]
        match = re.fullmatch(
            r"(\s*)rz_box_t (\w+) = rz_make_ptr_sig\((rz_signal_ctor|rz_reuse_signal)\(.*\)\);", line)
        if not match:
            continue
        indent, var, ctor = match.groups()
        j = i + 1
        while j < len(lines) and (lines[j].strip() == "#endif" or
                                  re.fullmatch(r"\s*rz_refcount_dec_box\((?!"
                                               + re.escape(var) + r"\))\w+\);", lines[j])):
            j += 1
        if j == len(lines) or lines[j].strip() != f"return {var};":
            continue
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
    if reuse == "eager":
        assert any(s["kind"] == "RReuse Signal" for s in sites)
    elif reuse == "disabled":
        assert not any(s["kind"] == "RReuse Signal" for s in sites)
    helpers = {i + 1 for i, line in enumerate(lines)
               if re.fullmatch(r"\s*rz_box_t \w+ = rz_destination_(?:reuse_)?signal\(.*\);", line)}
    assert helpers and helpers == {s["destination_generated_line"] for s in sites
                                   if "destination_generated_line" in s}
    output.write_text("\n".join(line + ("\n" + insertions[i] if i in insertions else "")
                                for i, line in enumerate(lines)) + "\n")
    return sites, reuse_sites


def verify(profile, scheduler, destination, reuse):
    for phase in ("setup", "events", "teardown"):
        counts = profile[phase]["profile"]["counts"]
        alloc = counts["allocations"]
        assert counts["malloc_calls"] + counts["realloc_calls"] == sum(a["alloc"] for a in alloc.values())
        assert counts["free_calls"] + counts["realloc_calls"] == sum(a["free"] for a in alloc.values())
        assert counts["malloc_requested_bytes"] + counts["realloc_new_bytes"] == sum(a["alloc_bytes"] for a in alloc.values())
        assert counts["free_requested_bytes"] + counts["realloc_old_bytes"] == sum(a["free_bytes"] for a in alloc.values())
        # Each builtin sync consumes one reset token in exactly one branch.
        assert counts["builtin_object_reset_unique"] == counts["builtin_object_reused"]
        for key in ("object_reset_unique", "object_reset_shared", "object_reused",
                    "signal_reset_unique", "signal_reset_shared", "signal_reused"):
            builtin = counts.get("builtin_" + key, 0)
            counts["compiler_" + key] = counts[key] - builtin
            assert counts["compiler_" + key] >= 0, (phase, key, counts)
            if reuse == "disabled":
                assert counts["compiler_" + key] == 0, (phase, key, counts)
    dp.verify(profile, scheduler + ("-dest" if destination else ""))
    end = profile["teardown"]["profile"]["counts"]
    assert end["malloc_calls"] == end["free_calls"]
    assert end["malloc_requested_bytes"] + end["realloc_new_bytes"] == end["free_requested_bytes"] + end["realloc_old_bytes"]


def comparison_pairs(variants):
    """Compare reuse at fixed destination and destination at fixed reuse.
    Also compare combined policies to the eager boxed baseline.
    """
    for a, b in itertools.combinations(variants, 2):
        s1, d1, r1 = variants[a]
        s2, d2, r2 = variants[b]
        if s1 != s2:
            continue
        if d1 == d2 or r1 == r2:
            yield a, b
        elif (d1, r1) == (0, "eager"):
            yield a, b
        elif (d2, r2) == (0, "eager"):
            yield b, a


def timing(case, variant_ids, plain, repetitions, execute, references, case_index, pairs):
    orders, samples = [], {v: [] for v in variant_ids}
    for rep in range(repetitions):
        offset = (case_index + rep // 2) % len(variant_ids)
        order = variant_ids[offset:] + variant_ids[:offset]
        if rep % 2:
            order.reverse()
        orders.append(order)
        for variant in order:
            result = execute([plain[variant], *CASES[case]], benchmark=True)
            dp.same_workload(result, references[variant]["profile"])
            assert result["event_count"] == CASES[case][-1]
            assert result["step_ns"] > 0
            samples[variant].append(result["step_ns"])
    means = {v: [ns / CASES[case][-1] for ns in values] for v, values in samples.items()}
    return {
        "orders": orders, "step_ns": samples,
        "run_mean_ns_per_event": {v: dp.summarize(values) for v, values in means.items()},
        "paired_comparisons": {
            f"{b}_vs_{a}": {
                "baseline": a, "variant": b,
                "paired_ns_per_event_delta": dp.summarize([y - x for x, y in zip(means[a], means[b])]),
                "paired_variant_over_baseline_ratio": dp.summarize([y / x for x, y in zip(means[a], means[b])]),
            } for a, b in pairs
        },
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True, help="New JSON output file")
    parser.add_argument("--reuse-mode", action="append", choices=REUSE_MODES,
                        help="Repeat to select compiler policies (default: all)")
    parser.add_argument("--scheduler", action="append", choices=("0", "4"),
                        help="Repeat to select schedulers (default: both)")
    parser.add_argument("--destination", action="append", type=int, choices=(0, 1),
                        help="Repeat to select destination flags (default: both)")
    parser.add_argument("--case", action="append", choices=CASES)
    parser.add_argument("--repetitions", "--timing-repetitions", type=int, default=0,
                        help="Paired serial runs of uninstrumented O3 binaries per case (default: zero)")
    parser.add_argument("--cpu", type=int, help="CPU for benchmark subprocesses (default: last allowed CPU)")
    args = parser.parse_args()
    if args.output.exists():
        parser.error("Output already exists. Choose a new path to preserve evidence.")
    if args.repetitions < 0:
        parser.error("Repetitions must be nonnegative")
    allowed = sorted(os.sched_getaffinity(0))
    cpu = args.cpu if args.cpu is not None else allowed[-1]
    if cpu not in allowed:
        parser.error(f"CPU {cpu} is outside allowed affinity {allowed}")
    reuse_modes = [m for m in REUSE_MODES if not args.reuse_mode or m in args.reuse_mode]
    schedulers = [m for m in ("0", "4") if not args.scheduler or m in args.scheduler]
    destinations = [m for m in (0, 1) if not args.destination or m in args.destination]
    cases = list(dict.fromkeys(args.case or CASES))
    variants = {f"{s}-{r}" + ("-dest" if d else ""): (s, d, r)
                for s, d, r in itertools.product(schedulers, destinations, reuse_modes)}
    pairs = list(comparison_pairs(variants))
    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-O3", "-std=c11"]
    counted_flags = ["-DDP_PROFILE", "-DRZ_HEAP_STATS"]
    commands = []

    def execute(cmd, benchmark=False, **kwargs):
        cmd = [str(x) for x in cmd]
        if benchmark:
            cmd = ["taskset", "-c", str(cpu), *cmd]
        commands.append(cmd)
        try:
            result = dp.run(cmd, **({"capture_output": True, "text": True} if benchmark else kwargs))
        except subprocess.CalledProcessError as exc:
            if exc.stderr:
                print(exc.stderr, file=sys.stderr)
            raise
        return json.loads(result.stdout) if benchmark else result

    baseline_path = PRIOR / "baseline.json"
    baseline = json.loads(baseline_path.read_text())
    scheduler_source = ROOT / "src/test/scheduler_model.rizz"
    source = dp.replace_one(scheduler_source.read_text(),
                            "fun entry _ = retain_scheduler_model (scheduler_model, scheduler_fields, scheduler_reuse)", "")
    source += "\n" + (PRIOR / "model.rizz").read_text()
    source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy)\n"
    compiler_files = [p for folder in ("src/bin", "src/lib", "src/stdlib")
                      for p in (ROOT / folder).rglob("*") if p.is_file()]
    compiler_files.extend(p for p in (ROOT / "dune-project", ROOT / "dune", ROOT / "rizzo.opam") if p.is_file())
    results = {
        "git_head": execute(["git", "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip(),
        "git_status": execute(["git", "status", "--short"], capture_output=True, text=True).stdout,
        "compiler": execute([*cc, "--version"], capture_output=True, text=True).stdout.splitlines()[0],
        "rizzoc_source_sha256": {str(p.relative_to(ROOT)): sha(p) for p in sorted(compiler_files)},
        "runtime_sha256": {p.name: sha(p) for p in sorted(RUNTIME.glob("*.h"))},
        "profiler_source": str(PRIOR.relative_to(ROOT)),
        "profiler_sha256": {name: sha(PRIOR / name) for name in ("profile.py", "profile.h", "driver.c", "model.rizz")},
        "benchmark_sha256": sha(Path(__file__)),
        "scheduler_model_sha256": sha(scheduler_source),
        "combined_source_sha256": hashlib.sha256(source.encode()).hexdigest(),
        "prior_baseline_sha256": sha(baseline_path),
        "flags": flags, "counted_extra_flags": counted_flags,
        "timing_repetitions": args.repetitions,
        "allocation_scope": "Runtime allocator calls and requested payload bytes, excluding profiler metadata and driver oracle. "
                            "Per-kind allocations include logical realloc requests; malloc/free/realloc counters are separate.",
        "reuse_scope": "Total runtime reset/reuse counters include builtin Later sync. Compiler counters subtract "
                       "the instrumented builtin object counts. Disabled generated C has no reset/reuse calls.",
        "timing_scope": "rz_step only, uninstrumented O3 binaries; paired run means, not individual event latency",
        "runtime_stats_scope": "setup and events cumulative; heap init resets destination counters before teardown",
        "cpu_affinity": {"allowed": allowed, "benchmark_cpu": cpu, "policy": "taskset",
                         "machine": platform.machine(), "kernel": platform.release(),
                         "cpu_model": next((l.split(":", 1)[1].strip()
                                            for l in Path("/proc/cpuinfo").read_text().splitlines()
                                            if l.startswith("model name")), None)},
        "invocation": [sys.executable, *sys.argv], "commands": commands,
        "variants": {v: {"scheduler": s, "destination": d, "reuse_mode": r,
                         "flags": [f"-DRZ_HEAP_SCHEDULER={s}", f"-DRZ_HEAP_DESTINATION={d}"]}
                     for v, (s, d, r) in variants.items()},
        "case_arguments": {c: CASES[c] for c in cases},
        "generated": {}, "cases": {}, "count_comparisons": {}, "timing": {},
    }
    with tempfile.TemporaryDirectory(prefix="rizzo-frame-limited-") as path:
        tmp = Path(path)
        (tmp / "src").symlink_to(ROOT / "src", target_is_directory=True)
        model = tmp / "model.rizz"
        model.write_text(source)
        instrument_runtime(tmp / "runtime")
        results["instrumented_runtime_sha256"] = {p.name: sha(p) for p in sorted((tmp / "runtime").glob("*.h"))}
        for reuse in reuse_modes:
            generated = tmp / reuse
            generated.mkdir()
            counted = generated / "counted"
            counted.mkdir()
            # One Rizzo compilation for each reuse policy. Both scheduler and
            # destination are C preprocessor choices on that same generated C.
            execute(["opam", "exec", "--", "dune", "exec", "--disable-promotion",
                     "--build-dir", tmp / "build", "rizzoc", "--", "--reuse-mode", reuse,
                     "--overwrite-stdpath", ROOT / "src/stdlib", model, "-o", generated / "model"],
                    stdout=subprocess.DEVNULL)
            sites, reuse_sites = instrument_generated(generated / "model.c", counted / "model.c", reuse)
            results["generated"][reuse] = {"sha256": sha(generated / "model.c"),
                                           "instrumented_sha256": sha(counted / "model.c"),
                                           "return_sites": sites, "reset_reuse_sites": reuse_sites}
        plain_binaries, counted_binaries = {}, {}
        for variant, (_, _, reuse) in variants.items():
            generated = tmp / reuse
            mode_flags = results["variants"][variant]["flags"]
            counted_binaries[variant] = tmp / f"counted-{variant}"
            execute([*cc, *flags, *mode_flags, *counted_flags, f"-I{generated / 'counted'}",
                     f"-I{tmp / 'runtime'}", PRIOR / "driver.c", "-o", counted_binaries[variant], "-lm"])
            if args.repetitions:
                plain_binaries[variant] = tmp / f"plain-{variant}"
                execute([*cc, *flags, *mode_flags, f"-I{generated}", f"-I{RUNTIME}",
                         PRIOR / "driver.c", "-o", plain_binaries[variant], "-lm"])
        for case_index, case in enumerate(cases):
            by_variant = results["cases"].setdefault(case, {})
            for variant, (scheduler, destination, reuse) in variants.items():
                print(f"{case} {variant}", flush=True)
                profile = execute([counted_binaries[variant], *CASES[case]], benchmark=True)
                assert profile["event_count"] == CASES[case][-1]
                assert profile["step_ns"] == 0
                verify(profile, scheduler, destination, reuse)
                prior = baseline["cases"][case][scheduler]["profile"]
                dp.same_workload(profile, prior)
                assert profile["event_delta"]["advances"] == prior["event_delta"]["advances"]
                for old in by_variant.values():
                    dp.same_workload(profile, old["profile"])
                if reuse == "eager" and not destination:
                    for key, value in prior["event_delta"].items():
                        assert profile["event_delta"][key] == value, (case, variant, key, profile["event_delta"][key], value)
                by_variant[variant] = {"profile": profile}
            results["count_comparisons"][case] = {
                f"{b}_vs_{a}": {
                    "baseline": a, "variant": b,
                    "event_delta_difference": dp.diff(by_variant[b]["profile"]["event_delta"],
                                                      by_variant[a]["profile"]["event_delta"]),
                } for a, b in pairs
            }
            if args.repetitions:
                results["timing"][case] = timing(case, list(variants), plain_binaries, args.repetitions,
                                                execute, by_variant, case_index, pairs)
        # Detect concurrent changes to inputs during compilation or execution.
        assert results["rizzoc_source_sha256"] == {str(p.relative_to(ROOT)): sha(p) for p in sorted(compiler_files)}
        assert results["runtime_sha256"] == {p.name: sha(p) for p in sorted(RUNTIME.glob("*.h"))}
        with args.output.open("x") as out:
            json.dump(results, out, indent=2)
            out.write("\n")


if __name__ == "__main__":
    main()

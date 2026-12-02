#!/usr/bin/env python3
"""Count and optionally time actual Perceus compiler variants against the pinned baseline."""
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
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.dont_write_bytecode = True


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


base = load("pinned_perceus_profile", HERE / "profile.py")
dp = load("destination_profile", base.PRIOR / "profile.py")
REUSE = ("eager", "drop-guided")
PERCEUS = ("off", "drop", "immediate", "both")
PURE = {f"{case}-{sharing}": [case, sharing]
        for case, sharing in itertools.product(base.PURE, ("unique", "shared"))}
CASES = {**PURE, **base.REACTIVE}
TIMING_REACTIVE = {**base.REACTIVE, **{f"timing-{k}": v for k, v in dp.CASES.items()}}
SPECIAL = ("specialized_drop", "specialized_reset")
EXTRA = [f"{kind}_{name}" for kind in SPECIAL
         for name in ("attempts", "hits", "shared_fallbacks", "other_fallbacks",
                      "transferred_pointer_fields", "transferred_immediate_fields",
                      "transferred_null_fields", "transferred_immortal_fields",
                      "shared_pointer_fields", "shared_immediate_fields", "shared_null_fields")]
HELPER = re.compile(r"rz_perceus_try_drop\((\w+), UINT64_C\(0x([0-9a-f]+)\), (true|false)\)")


def instrument_runtime(path):
    base.runtime(path, ROOT / "src/runtime")
    header = path / "core.h"
    text = header.read_text()
    text = base.replace_one(text, "X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse)",
                            "X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse) "
                            + " ".join(f"X({name})" for name in EXTRA))
    # Hook actual helper control flow, not a second implementation of its guard.
    marker = "static inline bool rz_perceus_try_drop(rz_box_t owner, uint64_t mask, bool keep_storage) {"
    start = text.index(marker)
    end = text.index("\n}", start) + 2
    helper = text[start:end].replace(marker, marker + '''
#define PC_SPECIAL(name) do { if (keep_storage) ++pc.specialized_reset_##name; \\
                             else ++pc.specialized_drop_##name; } while (0)
    PC_SPECIAL(attempts);
''')
    helper = base.replace_one(helper,
        "if (obj->header.obj_type != RZ_OBJECT || obj->header.refcount != 1)\n        return false;",
        """if (obj->header.obj_type != RZ_OBJECT || obj->header.refcount != 1) {
        if (obj->header.obj_type == RZ_OBJECT && obj->header.refcount > 1) {
            PC_SPECIAL(shared_fallbacks);
            rz_object_fields_t *fields = (rz_object_fields_t*)obj;
            for (uint16_t i = 0; i < obj->header.num_fields && i < 64; ++i) {
                if (!(mask & (UINT64_C(1) << i))) continue;
                rz_box_t field = fields->fields[i];
                if (rz_is_boxed(field)) PC_SPECIAL(shared_immediate_fields);
                else if (field.as.obj) PC_SPECIAL(shared_pointer_fields);
                else PC_SPECIAL(shared_null_fields);
            }
            return false;
        }
        PC_SPECIAL(other_fallbacks);
        return false;
    }""")
    # Three remaining early exits are non-shared failures.
    for guard in ("owner.kind != RZ_BOX_PTR || owner.as.obj == NULL || mask == 0",
                  "count > 64", "(mask & ~all) != 0"):
        helper = base.replace_one(helper, f"if ({guard})\n        return false;",
                                  f"if ({guard}) {{ PC_SPECIAL(other_fallbacks); return false; }}")
    helper = base.replace_one(helper, "    if (!keep_storage)\n        obj->header.refcount = 0;",
        """    PC_SPECIAL(hits);
    rz_object_fields_t *transferred = (rz_object_fields_t*)obj;
    for (uint16_t i = 0; i < count; ++i) {
        if (!(mask & (UINT64_C(1) << i))) continue;
        rz_box_t field = transferred->fields[i];
        if (rz_is_boxed(field)) PC_SPECIAL(transferred_immediate_fields);
        else if (field.as.obj) {
            PC_SPECIAL(transferred_pointer_fields);
            if (field.as.obj->header.refcount < 0) PC_SPECIAL(transferred_immortal_fields);
        } else PC_SPECIAL(transferred_null_fields);
    }
    if (!keep_storage)
        obj->header.refcount = 0;""")
    helper = base.replace_one(helper, "    if (!keep_storage)\n        rz_free(obj);\n    return true;",
        """    if (!keep_storage) {
        ++pc.ordinary_free;
        rz_free(obj);
    }
#undef PC_SPECIAL
    return true;""")
    header.write_text(text[:start] + helper + text[end:])


def instrument_generated(source, output):
    candidates = base.generated(source, output)
    lines = source.read_text().splitlines()
    helpers = []
    fun = None
    for i, line in enumerate(lines):
        fn = re.fullmatch(r"rz_box_t (\w+)\(.*\) \{", line)
        if fn:
            fun = fn[1]
        match = HELPER.search(line)
        if not match:
            continue
        owner, mask, keep_storage = match.groups()
        mask = int(mask, 16)
        reset = keep_storage == "true"
        # The generated fallback must retain each masked increment and the
        # original drop or reset. Match those operations against projections.
        projections = {}
        j = i - 1 - int(reset)  # reset has a token declaration before if
        while j >= 0 and (p := base.PROJ.fullmatch(lines[j])) and p[2] == owner:
            projections[int(p[3])] = p[1]
            j -= 1
        expected = {child for idx, child in projections.items() if mask & (1 << idx)}
        assert len(expected) == mask.bit_count()
        k = i + (3 if reset else 1)
        fallback = []
        while (inc := base.INC.fullmatch(lines[k])):
            fallback.append(inc[1])
            k += 1
        assert len(fallback) == len(expected) and set(fallback) == expected
        if reset:
            assert re.fullmatch(r"\s*\w+ = rz_make_ptr\(rz_reset_object\(rz_unbox_ptr\("
                                + re.escape(owner) + r"\)\)\);", lines[k]), lines[k]
        else:
            assert (dec := base.DEC.fullmatch(lines[k])) and dec[1] == owner
        helpers.append({"function": fun, "line": i + 1, "kind": "reset" if reset else "drop",
                        "mask": mask, "field_indices": sorted(idx for idx in projections if mask & (1 << idx)),
                        "generated_c": lines[j + 1:k + 1]})
    return candidates, helpers


def checked_counts(counts, mode):
    for kind, operation in zip(SPECIAL, ("drop", "reset")):
        get = lambda name: counts[f"{kind}_{name}"]
        assert get("attempts") == get("hits") + get("shared_fallbacks") + get("other_fallbacks")
        assert get("transferred_immortal_fields") <= get("transferred_pointer_fields")
        assert get("hits") <= sum(get(f"transferred_{field}_fields")
                                  for field in ("pointer", "immediate", "null"))
        assert get("shared_fallbacks") <= counts[f"generated_{operation}_shared"]
        if mode in ("off", "immediate"):
            assert get("attempts") == 0
    for field in ("pointer", "immediate", "null"):
        assert sum(counts[f"{kind}_shared_{field}_fields"] for kind in SPECIAL) <= counts[f"generated_inc_{field}"]
    for op in ("inc", "dec"):
        for field in ("pointer", "immediate", "null"):
            # These are disjoint box-call categories. Raw calls are a second
            # layer, not another category of box calls.
            counts[f"runtime_non_generated_box_{op}_{field}"] = (
                counts[f"box_{op}_{field}"] - counts[f"generated_{op}_{field}"])
            assert counts[f"runtime_non_generated_box_{op}_{field}"] >= 0
        counts[f"runtime_non_generated_raw_{op}_pointer"] = (
            counts[f"raw_{op}_pointer"] - counts[f"generated_{op}_pointer"])
        assert counts[f"runtime_non_generated_raw_{op}_pointer"] >= 0
    counts["ordinary_drop_unique_including_specialized"] = (
        counts["ordinary_drop_unique"] + counts["specialized_drop_hits"])
    counts["ordinary_reset_unique_including_specialized"] = (
        counts["ordinary_reset_unique"] + counts["specialized_reset_hits"])



def verify_transfer_delta(before, after):
    """Adding drop specialization cancels exact field pairs and parent drops."""
    transfers = {field: sum(after[f"{kind}_transferred_{field}_fields"] for kind in SPECIAL)
                 for field in ("pointer", "immediate", "null")}
    drops, resets = after["specialized_drop_hits"], after["specialized_reset_hits"]
    expected = {
        "raw_inc_pointer": -transfers["pointer"],
        "raw_dec_pointer": -transfers["pointer"] - drops,
        "ordinary_drop_unique": -drops,
        "ordinary_reset_unique": -resets,
        "ordinary_reset_shared": 0,
        "ordinary_alloc": 0,
        "ordinary_free": 0,
        "ordinary_reuse": 0,
    }
    for field, n in transfers.items():
        expected[f"box_inc_{field}"] = -n
        expected[f"box_dec_{field}"] = -n - (drops if field == "pointer" else 0)
        expected[f"generated_inc_{field}"] = -n
        expected[f"generated_dec_{field}"] = -drops if field == "pointer" else 0
    for key, delta in expected.items():
        assert after[key] - before[key] == delta, (key, before[key], after[key], delta)


def verify_immediate_delta(before, after):
    """Type-directed omission changes no pointer calls or allocations."""
    for key in ("raw_inc_pointer", "raw_dec_pointer", "box_inc_pointer",
                "box_dec_pointer", "generated_inc_pointer", "generated_dec_pointer",
                "ordinary_alloc", "ordinary_free", "ordinary_reuse"):
        assert after[key] == before[key], (key, before[key], after[key])
    for op in ("inc", "dec"):
        key = f"generated_{op}_immediate"
        assert after[key] <= before[key], (key, before[key], after[key])
        assert after[f"box_{op}_immediate"] - before[f"box_{op}_immediate"] == after[key] - before[key]

def legacy_only(new, old):
    """Require exact equality for every pinned baseline field."""
    if isinstance(old, dict):
        for key, value in old.items():
            legacy_only(new[key], value)
    else:
        assert new == old, (new, old)


def check_baseline(data, old):
    # In addition to all old values, forbid extra candidate sites. New
    # counter names are expected, but sites are unchanged in off mode.
    legacy_only(data, old)
    if "profile" in old:
        assert data["profile"]["sites"] == old["profile"]["sites"]
    else:
        for phase in ("setup", "events", "teardown"):
            assert data[phase]["profile"]["counts"]["sites"] == old[phase]["profile"]["counts"]["sites"]


def summarize(values):
    return {**dp.summarize(values), "min": min(values), "max": max(values)}


def compare_timing(samples, variants, units):
    means = {v: [ns / units for ns in ns_values] for v, ns_values in samples.items()}
    pairs = {}
    for v, (reuse, mode) in variants.items():
        reference = f"{reuse}-off"
        if mode == "off" or reference not in means:
            continue
        pairs[v + "_vs_" + reference] = {
            "paired_ns_per_unit_delta": summarize([y - x for x, y in zip(means[reference], means[v])]),
            "paired_ratio": summarize([y / x for x, y in zip(means[reference], means[v])])}
    return {"ns": samples, "units_per_run": units,
            "run_mean_ns_per_unit": {v: summarize(m) for v, m in means.items()},
            "paired_comparisons": pairs}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--reuse-mode", choices=REUSE, action="append")
    parser.add_argument("--perceus", choices=PERCEUS, action="append")
    parser.add_argument("--scheduler", choices=("0", "4"), default="4")
    parser.add_argument("--destination", choices=("0", "1"), default="0")
    parser.add_argument("--case", choices=CASES, action="append")
    parser.add_argument("--repetitions", "--timing-repetitions", type=int, default=0)
    parser.add_argument("--timing-case", choices=tuple(PURE) + tuple(TIMING_REACTIVE), action="append")
    parser.add_argument("--pure-iterations", type=int, default=4096)
    parser.add_argument("--batch", type=int, default=256)
    parser.add_argument("--cpu", type=int)
    parser.add_argument("--sanitize", action="store_true")
    parser.add_argument("--compiler", type=Path, help="Use an already-built rizzoc executable instead of dune exec")
    a = parser.parse_args()
    if a.output.exists() or a.repetitions < 0 or a.pure_iterations <= 0 or a.batch <= 0:
        parser.error("New output path, nonnegative repetitions and positive iteration/batch counts required")
    if a.sanitize and a.repetitions:
        parser.error("Timing requires uninstrumented, unsanitized native binaries")
    allowed = sorted(os.sched_getaffinity(0))
    cpu = a.cpu if a.cpu is not None else allowed[-1]
    if cpu not in allowed:
        parser.error(f"CPU {cpu} not in allowed affinity {allowed}")
    variants = {f"{r}-{p}": (r, p) for r, p in itertools.product(
        a.reuse_mode or REUSE, a.perceus or PERCEUS)}
    cases = list(dict.fromkeys(a.case or CASES))
    timing_cases = list(dict.fromkeys(a.timing_case or (
        *PURE, "timing-mk-sparse", "timing-mk-dense", "timing-map-sparse",
        "timing-map-dense", "timing-mixed", "timing-list-heavy")))
    cc = shlex.split(os.environ.get("CC", "cc"))
    compiler = [str(a.compiler.resolve())] if a.compiler else [
        "opam", "exec", "--", "dune", "exec", "--disable-promotion", "rizzoc", "--"]
    flags = ["-std=c11", f"-DRZ_HEAP_SCHEDULER={a.scheduler}", f"-DRZ_HEAP_DESTINATION={a.destination}"]
    count_flags = ["-O2", "-DDP_PROFILE"]
    if a.sanitize:
        count_flags += ["-O1", "-g", "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
                        "-fno-omit-frame-pointer", "-fno-pie", "-no-pie"]
    commands = []

    def execute(args, native=False, **kw):
        cmd = [str(x) for x in args]
        if native:
            cmd = ["taskset", "-c", str(cpu), *cmd]
        commands.append(cmd)
        return base.run(cmd, **kw)

    def native(args):
        return json.loads(execute(args, native=True, capture_output=True, text=True).stdout)

    source = base.replace_one((ROOT / "src/test/scheduler_model.rizz").read_text(),
        "fun entry _ = retain_scheduler_model (scheduler_model, scheduler_fields, scheduler_reuse)", "")
    source += "\n" + (base.PRIOR / "model.rizz").read_text() + "\n" + (HERE / "model.rizz").read_text()
    source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, pc_map, pc_map_int, pc_append, pc_reverse, pc_record, pc_tuple, pc_tree, pc_borrow_then_swap)\n"
    baseline_path = HERE / "baseline.json"
    baseline = json.loads(baseline_path.read_text())
    assert hashlib.sha256(source.encode()).hexdigest() == baseline["source_sha256"]
    for file, digest in baseline["source_files_sha256"].items():
        assert base.sha(ROOT / file) == digest, file
    files = sorted(p for p in (ROOT / "src").rglob("*") if p.is_file())
    files += [ROOT / "dune-project", ROOT / "rizzoc.opam",
              HERE / "bench.py", HERE / "timing_driver.c", baseline_path]
    def hashes():
        return {str(p.relative_to(ROOT)): base.sha(p) for p in files}
    result = {
        "git_head": execute(["git", "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip(),
        "git_status": execute(["git", "status", "--short"], capture_output=True, text=True).stdout,
        "cc": execute([*cc, "--version"], capture_output=True, text=True).stdout.splitlines()[0],
        "source_sha256": baseline["source_sha256"],
        "pinned_baseline_git_head": baseline["git_head"],
        "pinned_baseline_inputs_sha256": baseline["source_files_sha256"],
        "input_sha256": hashes(), "invocation": [sys.executable, *sys.argv],
        "compiler_command": compiler, "compiler_executable_sha256": base.sha(a.compiler) if a.compiler else None,
        "flags": flags, "count_flags": count_flags, "timing_flags": ["-O3"],
        "cpu": cpu, "allowed_cpus": allowed, "kernel": platform.release(),
        "cpu_model": next((line.split(":", 1)[1].strip() for line in
                           Path("/proc/cpuinfo").read_text().splitlines() if line.startswith("model name")), None),
        "variants": {v: {"reuse": r, "perceus": p} for v, (r, p) in variants.items()},
        "case_arguments": {c: CASES[c] for c in cases},
        "commands": commands, "generated": {}, "cases": {}, "count_comparisons": {}, "timing": {},
        "baseline_exact_matches": [], "verified_transfer_comparisons": [], "verified_immediate_comparisons": [],
        "counter_definitions": {
            "box": "All generic box RC calls, classified by immediate, non-null pointer or null pointer.",
            "generated": "Explicit generic box RC calls in generated C, including specialized shared fallback code.",
            "runtime_non_generated_box": "All box calls minus explicit generated box calls; includes runtime/builtin/driver and recursive destruction.",
            "raw": "All generic object-pointer refcount calls, including generated box calls that reach the raw helper; not additive to box counts.",
            "raw_immortal": "Subset of raw pointer calls whose entry reference count is negative.",
            "runtime_non_generated_raw": "Raw pointer calls excluding those reached by explicit generated box calls. Includes recursive destruction and runtime direct raw calls.",
            "ordinary_drop/reset_unique/shared": "Generic raw decrements or reset operations on positive-refcount ordinary constructors, including child decrements, excluding successful specialized helpers.",
            "ordinary_free": "Actual frees of ordinary constructors, including specialized drop hits.",
            "ordinary_reuse": "Non-null ordinary reuse token passed to rz_reuse_object.",
            "specialized_attempts/hits": "Calls to rz_perceus_try_drop and successful unique transfers, separated by whether storage is retained.",
            "transferred_fields": "Selected field boxes on successful specialization, classified by kind; negative-refcount pointer fields are a subset.",
            "shared_fields": "Selected field boxes on shared fallback; generated fallback executes original increments and drop/reset.",
            "proj": "Pinned profiler's syntactically adjacent projection/increment markers; not a measure of dynamic increment executions for specialized sites.",
            "candidates": "Pinned profiler's contiguous projection/increment opportunity sites, not specialized helper executions.",
        },
        "timing_scope": "Uninstrumented O3, CPU pinned. Pure runs prepare batches and verify every result outside measured transform loop. Reactive driver times rz_step only. Statistics use paired run means.",
        "timing_repetitions": a.repetitions, "pure_iterations": a.pure_iterations, "pure_batch": a.batch,
    }
    digests = {}
    with tempfile.TemporaryDirectory(prefix="rizzo-perceus-bench-") as td:
        tmp = Path(td)
        model = tmp / "model.rizz"
        model.write_text(source)
        instrument_runtime(tmp / "runtime")
        result["instrumented_core_sha256"] = base.sha(tmp / "runtime/core.h")
        # Reuse the baseline C helpers by copying precisely the definitions
        # preceding main into a generated include for the timing driver.
        oracle, sep, _ = (HERE / "driver.c").read_text().partition("int main(int argc, char **argv) {")
        assert sep
        (tmp / "pure_oracles.h").write_text(oracle)
        counted, plain = {}, {}
        for variant, (reuse, perceus) in variants.items():
            folder = tmp / variant
            (folder / "counted").mkdir(parents=True)
            with (folder / "rc.txt").open("w") as ast:
                execute([*compiler, "--reuse-mode", reuse, "--perceus", perceus, "--print-ast:rc",
                         "--overwrite-stdpath", ROOT / "src/stdlib", model, "-o", folder / "model"], stdout=ast)
            candidates, helpers = instrument_generated(folder / "model.c", folder / "counted/model.c")
            assert not helpers or perceus in ("drop", "both")
            result["generated"][variant] = {"c_sha256": base.sha(folder / "model.c"),
                "counted_c_sha256": base.sha(folder / "counted/model.c"),
                "rc_sha256": base.sha(folder / "rc.txt"), "candidates": candidates, "specialized_sites": helpers}
            for driver, src in (("pure", HERE / "driver.c"), ("reactive", base.PRIOR / "driver.c")):
                binary = folder / f"counted-{driver}"
                execute([*cc, *flags, *count_flags, f"-I{folder/'counted'}", f"-I{tmp/'runtime'}",
                         src, "-o", binary, "-lm"])
                counted[variant, driver] = binary
            if a.repetitions:
                for driver, src in (("pure", HERE / "timing_driver.c"), ("reactive", base.PRIOR / "driver.c")):
                    binary = folder / f"plain-{driver}"
                    execute([*cc, *flags, "-O3", f"-I{folder}", f"-I{ROOT/'src/runtime'}", f"-I{tmp}",
                             src, "-o", binary, "-lm"])
                    plain[variant, driver] = binary
            for case in cases:
                is_pure = case in PURE
                data = native([counted[variant, "pure" if is_pure else "reactive"], *CASES[case]])
                assert digests.setdefault(case, data["digest"]) == data["digest"]
                if is_pure:
                    data["profile"] = base.normalized(data["profile"])
                    metrics = data["profile"]["counts"]
                else:
                    assert data.pop("step_ns") == 0
                    assert data["teardown"]["signals"] == 0
                    data["events_delta"] = base.normalized(base.delta(data["events"]["profile"], data["setup"]["profile"]))
                    metrics = data["events_delta"]["counts"]
                checked_counts(metrics, perceus)
                if not is_pure:
                    for phase in ("setup", "events", "teardown"):
                        snapshot = data[phase]["profile"]["counts"]
                        checked_counts(snapshot, perceus)
                if perceus == "off" and (is_pure or (a.scheduler, a.destination) == ("4", "0")):
                    check_baseline(data, baseline["cases"][case][reuse])
                    result["baseline_exact_matches"].append([case, variant])
                assert data["digest"] == baseline["cases"][case][reuse]["digest"], (case, variant)
                result["cases"].setdefault(case, {})[variant] = data
            print(f"{variant}: {len(cases)} count cases checked, {len(helpers)} static specialized sites", flush=True)
        for case, by_variant in result["cases"].items():
            scope = "profile" if case in PURE else "events_delta"
            for reuse in REUSE:
                for first, second in (("off", "drop"), ("immediate", "both"), ("off", "immediate")):
                    a_id, b_id = f"{reuse}-{first}", f"{reuse}-{second}"
                    if a_id not in by_variant or b_id not in by_variant:
                        continue
                    before, after = (by_variant[x][scope]["counts"] for x in (a_id, b_id))
                    if second == "immediate":
                        verify_immediate_delta(before, after)
                        result["verified_immediate_comparisons"].append([case, a_id, b_id])
                    else:
                        verify_transfer_delta(before, after)
                        result["verified_transfer_comparisons"].append([case, a_id, b_id])
            for variant, (reuse, mode) in variants.items():
                reference = f"{reuse}-off"
                if mode == "off" or reference not in by_variant:
                    continue
                difference = base.delta(by_variant[variant][scope]["counts"], by_variant[reference][scope]["counts"])
                result["count_comparisons"].setdefault(case, {})[f"{variant}_vs_{reference}"] = difference
                # The shared pure controls retain all ordinary child increments
                # and drops when specialization alone is enabled.
                if case.endswith("-shared") and mode == "drop":
                    for field in ("raw_inc_pointer", "raw_dec_pointer", "box_inc_pointer", "box_dec_pointer",
                                  "box_inc_immediate", "box_dec_immediate", "ordinary_alloc", "ordinary_free",
                                  "ordinary_reuse", "ordinary_reset_unique", "ordinary_reset_shared"):
                        assert difference[field] == 0, (case, variant, field, difference[field])
        if a.repetitions:
            for i, case in enumerate(timing_cases):
                pure = case in PURE
                args = PURE[case] if pure else TIMING_REACTIVE[case]
                units = (a.pure_iterations * (16 if args[0] in ("record", "tuple", "borrow-swap") else 1)
                         if pure else args[-1])
                if pure:
                    args = [*args, units, a.batch]
                samples = {v: [] for v in variants}
                timing_digests, orders = {}, []
                for rep in range(a.repetitions):
                    order = list(variants)
                    offset = (i + rep // 2) % len(order)
                    order = order[offset:] + order[:offset]
                    if rep % 2:
                        order.reverse()
                    orders.append(order)
                    for variant in order:
                        data = native([plain[variant, "pure" if pure else "reactive"], *args])
                        assert timing_digests.setdefault("digest", data["digest"]) == data["digest"]
                        if pure:
                            assert data["iterations"] == units
                            assert data["digest"] == baseline["cases"][case][variants[variant][0]]["digest"]
                            ns = data["transform_ns"]
                        else:
                            assert data["event_count"] == units and data["teardown"]["signals"] == 0
                            if case in digests:
                                assert data["digest"] == digests[case]
                            ns = data["step_ns"]
                        assert ns > 0
                        samples[variant].append(ns)
                result["timing"][case] = {"arguments": args, "orders": orders,
                    "digest": timing_digests["digest"], **compare_timing(samples, variants, units)}
                print(f"{case}: {a.repetitions} timing repetitions checked", flush=True)
        assert result["input_sha256"] == hashes(), "Input files changed during benchmark"
        if a.compiler:
            assert result["compiler_executable_sha256"] == base.sha(a.compiler), "Compiler executable changed"
        with a.output.open("x") as out:
            json.dump(result, out, indent=2)
            out.write("\n")


if __name__ == "__main__":
    main()

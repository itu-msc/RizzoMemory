#!/usr/bin/env python3
"""Count actual constructor writes; optionally time uninstrumented compiler variants."""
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
PRIOR = HERE.parent / "perceus"
sys.dont_write_bytecode = True


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


prior = load("prior_perceus_bench", PRIOR / "bench.py")
base, dp = prior.base, prior.dp
REUSE = ("eager", "drop-guided", "disabled")
MODES = ("drop", "drop-stores", "both", "both-stores")
PURE = {f"{case}-{sharing}": [case, sharing] for case, sharing in itertools.product(
    ("map", "map-int", "append", "reverse", "path", "bst", "from-signal", "to-signal"),
    ("unique", "shared"))}
CASES = {**PURE, **base.REACTIVE}
TIMING = {**{k: v for k, v in PURE.items() if not k.startswith(("from-signal", "to-signal"))},
          **base.REACTIVE, **{f"timing-{k}": v for k, v in dp.CASES.items()}}
PAYLOAD = ("ctor_payload_writes", "reuse_payload_writes", "masked_payload_writes")
METADATA = ("ctor_metadata_writes", "reuse_metadata_writes", "masked_metadata_writes")
ALLOC = ("runtime_alloc_calls", "runtime_free_calls", "runtime_alloc_bytes")
MASKED = ("masked_attempts", "masked_hits", "masked_null_fallbacks", "masked_layout_fallbacks", "masked_payload_skipped")


def instrument_runtime(path):
    prior.instrument_runtime(path)
    header = path / "core.h"
    text = header.read_text()
    text = base.replace_one(text, "static struct pc_counts pc;",
                            "static struct pc_counts pc;\n" + (HERE / "store_profile.h").read_text())
    # Count field assignments at the loop bodies and logical header-member
    # assignments at their statements. These are not hardware store counts.
    def instrument_function(marker, category):
        nonlocal text
        start = text.index(marker)
        end = text.index("\n}", start) + 2
        fn = text[start:end]
        fn, count = re.subn(r"(?m)^(\s*)(obj(?:->_base\.header|->header)\.(?:tag|num_fields|refcount|obj_type) = .*;)$",
                            rf"\1STORE_INC({category}_metadata_writes);\n\1\2", fn)
        assert count == (4 if category == "ctor" else 3), (marker, count)
        if category == "masked":
            fn = base.replace_one(fn, "{\n    if (obj == NULL", "{\n    STORE_INC(masked_attempts);\n    if (obj == NULL")
            fn = base.replace_one(fn, "|| obj->header.tag != tag || mask == 0)\n        return rz_reuse_object(obj, tag, num_fields, args);",
                """|| obj->header.tag != tag || mask == 0) {
        if (!obj) STORE_INC(masked_null_fallbacks);
        else STORE_INC(masked_layout_fallbacks);
        return rz_reuse_object(obj, tag, num_fields, args);
    }""")
            fn = base.replace_one(fn, "if ((mask & ~all) != 0)\n        return rz_reuse_object(obj, tag, num_fields, args);",
                """if ((mask & ~all) != 0) {
        STORE_INC(masked_layout_fallbacks);
        return rz_reuse_object(obj, tag, num_fields, args);
    }
    STORE_INC(masked_hits);
    ++pc.ordinary_reuse;""")
            fn = base.replace_one(fn, """if ((mask & (UINT64_C(1) << i)) == 0)
            objf->fields[i] = args[i];""",
                """if ((mask & (UINT64_C(1) << i)) == 0) {
            STORE_INC(masked_payload_writes);
            objf->fields[i] = args[i];
        } else {
            STORE_INC(masked_payload_skipped);
            rz_box_t a = objf->fields[i], b = args[i];
            if (a.kind != b.kind ||
                (a.kind == RZ_BOX_PTR ? a.as.obj != b.as.obj :
                 a.kind == RZ_BOX_INT ? a.as.i64 != b.as.i64 :
                 a.as.str != b.as.str)) {
                fprintf(stderr,"Masked reuse witness mismatch at field %d\\n",i);
                abort();
            }
        }""")
        else:
            field_write = "obj->fields[i] = field;" if category == "ctor" else "objf->fields[i] = args[i];"
            fn = base.replace_one(fn, field_write, f"STORE_INC({category}_payload_writes);\n        {field_write}")
        text = text[:start] + fn + text[end:]

    instrument_function("rz_object_t *rz_ctor(", "ctor")
    instrument_function("static rz_object_t* rz_reuse_object(", "reuse")
    instrument_function("static inline rz_object_t* rz_reuse_object_preserving(", "masked")
    text = base.replace_one(text, "static void pc_clear(void) {",
                            "static void pc_clear(void) {\n    memset(&stores,0,sizeof(stores));\n"
                            "    memset(actual_sites,0,sizeof(actual_sites));")
    text = base.replace_one(text, "static void dp_print(void) {", "static void actual_print(void);\nstatic void dp_print(void) {")
    text = base.replace_one(text, 'printf("}}}");', 'printf("}},\\"stores\\":"); actual_print(); printf("}");')
    header.write_text(text + "\n" + (HERE / "store_profile_hooks.h").read_text())


def instrument_generated(source, output):
    candidates, drop_sites = prior.instrument_generated(source, output)
    lines = output.read_text().splitlines()
    sites = []
    function = None
    pat = re.compile(r"\brz_reuse_object(_preserving)?\(")
    for i, line in enumerate(lines):
        fn = re.fullmatch(r"rz_box_t (\w+)\(.*\) \{", line)
        if fn:
            function = fn[1]
        for match in list(pat.finditer(line)):
            assert len(sites) < 4096
            masked = bool(match[1])
            id = len(sites)
            sites.append({"id": id, "function": function, "masked": masked,
                          "instrumented_line": i+1, "generated_c": line})
            wrapper = "store_masked_site_call" if masked else "store_site_call"
            lines[i] = lines[i].replace(match[0], f"{wrapper}({id}, ", 1)
    output.write_text("\n".join(lines) + "\n")
    return {"candidates": candidates, "specialized_drop_sites": drop_sites, "reuse_sites": sites}


def metrics(profile, mode):
    norm = base.normalized(profile)
    prior.checked_counts(norm["counts"], mode)
    norm["stores"] = profile["stores"]
    stores = norm["stores"]
    assert stores["masked_attempts"] == sum(stores[k] for k in MASKED[1:4])
    assert stores["masked_hits"] <= stores["masked_payload_skipped"]
    assert sum(s["masked_hits"] for s in stores["sites"].values()) == stores["masked_hits"]
    assert stores["masked_metadata_writes"] == 3 * stores["masked_hits"]
    assert stores["ctor_metadata_writes"] == 4 * norm["counts"]["ordinary_alloc"]
    assert stores["reuse_metadata_writes"] + stores["masked_metadata_writes"] == 3 * norm["counts"]["ordinary_reuse"]
    if not mode.endswith("-stores"):
        assert all(stores[k] == 0 for k in MASKED)
    return norm


def compare(before, after):
    # No RC or allocation changes are allowed. Compare all runtime and
    # generated RC categories, projection and candidate-site observations.
    assert before["counts"] == after["counts"], {
        k: (v, after["counts"][k]) for k, v in before["counts"].items() if v != after["counts"][k]}
    assert before["sites"] == after["sites"]
    assert before["candidates"] == after["candidates"]
    a, b = before["stores"], after["stores"]
    for k in (*ALLOC, "ctor_payload_writes", "ctor_metadata_writes"):
        assert a[k] == b[k], (k, a[k], b[k])
    assert a["sites"].keys() == b["sites"].keys()
    for id, before_site in a["sites"].items():
        after_site = b["sites"][id]
        assert before_site["calls"] == after_site["calls"]
        for k in (*ALLOC, "ctor_payload_writes", "ctor_metadata_writes"):
            assert before_site[k] == after_site[k], (id, k)
        assert sum(after_site[k] - before_site[k] for k in PAYLOAD) == -after_site["masked_payload_skipped"]
        assert sum(after_site[k] - before_site[k] for k in METADATA) == 0
    payload = sum(b[k]-a[k] for k in PAYLOAD)
    metadata = sum(b[k]-a[k] for k in METADATA)
    assert payload == -b["masked_payload_skipped"], (payload, b)
    assert metadata == 0, (metadata, b)
    return {"payload_writes_before": sum(a[k] for k in PAYLOAD),
            "payload_writes_after": sum(b[k] for k in PAYLOAD),
            "payload_write_delta": payload, "metadata_write_delta": metadata,
            "masked_attempts": b["masked_attempts"], "masked_hits": b["masked_hits"],
            "masked_null_fallbacks": b["masked_null_fallbacks"],
            "masked_layout_fallbacks": b["masked_layout_fallbacks"]}


def verify_pinned(data, pinned):
    """Use the pinned 16bcd28 profiler's RC/alloc counts and independent digest.

    Its observation-only generator did not call pc_proj or pc_candidate.
    Those extra observations are compared across live variants instead.
    """
    assert data["digest"] == pinned["digest"]
    def profile(new, old):
        for k, value in old["counts"].items():
            if k in new["counts"] and not k.startswith("proj_"):
                assert new["counts"][k] == value, (k, new["counts"][k], value)
        assert new["stores"]["runtime_alloc_calls"] == old["counts"]["runtime_malloc"]
        assert new["stores"]["runtime_free_calls"] == old["counts"]["runtime_free"]
    if "profile" in pinned:
        profile(data["profile"], pinned["profile"])
    else:
        for phase in ("setup", "events", "teardown"):
            assert data[phase]["signals"] == pinned[phase]["signals"]
            profile(data[phase]["profile"], pinned[phase]["profile"])


def timing_summary(samples, units):
    means = {v: [ns/units for ns in ns_values] for v, ns_values in samples.items()}
    pairs = {}
    for v, values in means.items():
        ref = v.removesuffix("-stores")
        if ref == v or ref not in means:
            continue
        pairs[f"{v}_vs_{ref}"] = {
            "paired_ns_per_unit_delta": prior.summarize([y-x for x, y in zip(means[ref], values)]),
            "paired_ratio": prior.summarize([y/x for x, y in zip(means[ref], values)])}
    return {"ns": samples, "units_per_run": units,
            "run_mean_ns_per_unit": {v: prior.summarize(m) for v, m in means.items()},
            "paired_comparisons": pairs}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--compiler", type=Path, default=ROOT / "_build/default/src/bin/main.exe")
    parser.add_argument("--reuse-mode", choices=REUSE, action="append")
    parser.add_argument("--perceus", choices=MODES, action="append")
    parser.add_argument("--case", choices=CASES, action="append")
    parser.add_argument("--repetitions", "--timing-repetitions", type=int, default=0)
    parser.add_argument("--timing-case", choices=TIMING, action="append")
    parser.add_argument("--pure-iterations", type=int, default=4096)
    parser.add_argument("--batch", type=int, default=256)
    parser.add_argument("--cpu", type=int)
    parser.add_argument("--sanitize", action="store_true")
    a = parser.parse_args()
    if a.output.exists() or a.repetitions < 0 or a.pure_iterations <= 0 or a.batch <= 0:
        parser.error("New output, nonnegative repetitions and positive iterations/batch required")
    if a.sanitize and a.repetitions:
        parser.error("Timing requires unsanitized binaries")
    allowed = sorted(os.sched_getaffinity(0))
    cpu = a.cpu if a.cpu is not None else allowed[-1]
    if cpu not in allowed:
        parser.error(f"CPU {cpu} not in allowed affinity {allowed}")
    variants = {f"{r}-{p}": (r, p) for r, p in itertools.product(a.reuse_mode or REUSE, a.perceus or MODES)}
    cases = list(dict.fromkeys(a.case or CASES))
    compiler = a.compiler.resolve()
    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-std=c11", "-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=0"]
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
    source += "\n" + (base.PRIOR / "model.rizz").read_text() + "\n" + (PRIOR / "model.rizz").read_text()
    source += "\n" + (HERE / "model.rizz").read_text()
    source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, pc_map, pc_map_int, pc_append, pc_reverse, store_update, store_leftmost, store_from_signal, store_signal, scheduler_reuse)\n"

    pinned_path = HERE / "baseline.json"
    pinned = json.loads(pinned_path.read_text())
    assert pinned["baseline"] == "16bcd28cefac5f9456a43ad4cb9b48baab0654bf"
    assert hashlib.sha256(source.encode()).hexdigest() == pinned["model_sha256"]
    for file, digest in pinned["experiment_sha256"].items():
        assert base.sha(HERE / file) == digest, file
    files = sorted(p for p in (ROOT / "src").rglob("*") if p.is_file())
    files += [pinned_path, HERE / "profile.py", HERE / "hooks.h"]
    files += [HERE / p for p in ("bench.py", "timing_driver.c", "store_profile.h", "store_profile_hooks.h", "model.rizz", "driver.c")]
    files += [PRIOR / p for p in ("bench.py", "profile.py", "profile.h", "hooks.h", "model.rizz", "driver.c")]
    files += [base.PRIOR / p for p in ("model.rizz", "driver.c", "profile.py")]
    def hashes():
        return {str(p.relative_to(ROOT)): base.sha(p) for p in files}

    result = {"git_head": execute(["git", "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip(),
        "git_status": execute(["git", "status", "--short"], capture_output=True, text=True).stdout,
        "source_sha256": hashlib.sha256(source.encode()).hexdigest(), "input_sha256": hashes(),
        "pinned_baseline": pinned["baseline"], "pinned_baseline_sha256": base.sha(pinned_path),
        "pinned_rc_allocation_digest_matches": [], "generated_pair_matches": [],
        "compiler_executable_sha256": base.sha(compiler),
        "cc": execute([*cc, "--version"], capture_output=True, text=True).stdout.splitlines()[0],
        "flags": flags, "count_flags": count_flags, "timing_flags": ["-O3"], "cpu": cpu, "allowed_cpus": allowed,
        "kernel": platform.release(), "cpu_model": next((line.split(":", 1)[1].strip() for line in
                           Path("/proc/cpuinfo").read_text().splitlines() if line.startswith("model name")), None),
        "invocation": [sys.executable, *sys.argv], "commands": commands,
        "variants": {v: {"reuse": r, "perceus": p} for v, (r, p) in variants.items()},
        "case_arguments": {c: CASES[c] for c in cases}, "generated": {}, "cases": {}, "count_comparisons": {},
        "timing_repetitions": a.repetitions, "pure_iterations": a.pure_iterations, "pure_batch": a.batch, "timing": {},
        "counter_scope": "Actual executed C assignments to ordinary constructor field slots and header members, not machine stores. Metadata counts header members, not bytes. Allocation counters count rz_malloc and nonnull rz_free calls after core instrumentation. Pure counts exclude setup/check/teardown; reactive comparisons also cover cumulative phases."}
    digests = {}
    with tempfile.TemporaryDirectory(prefix="rizzo-perceus-store-bench-") as td:
        tmp = Path(td)
        model = tmp / "model.rizz"
        model.write_text(source)
        instrument_runtime(tmp / "runtime")
        result["instrumented_core_sha256"] = base.sha(tmp / "runtime/core.h")
        for src, out in ((PRIOR / "driver.c", "pure_oracles.h"), (HERE / "driver.c", "store_oracles.h")):
            oracle, sep, _ = src.read_text().partition("int main(int argc, char **argv) {")
            assert sep
            (tmp / out).write_text(oracle)
        plain = {}
        for variant, (reuse, mode) in variants.items():
            folder = tmp / variant
            (folder / "counted").mkdir(parents=True)
            with (folder / "rc.txt").open("w") as ast:
                execute([compiler, "--reuse-mode", reuse, "--perceus", mode, "--print-ast:rc",
                         "--overwrite-stdpath", ROOT / "src/stdlib", model, "-o", folder / "model"], stdout=ast)
            c_source = (folder / "model.c").read_text()
            pinned_variant = variant.removesuffix("-stores")
            if variant == pinned_variant and variant in pinned["variants"]:
                assert base.sha(folder / "model.c") == pinned["variants"][variant]["generated_c_sha256"], variant
            if mode.endswith("-stores") and (tmp / pinned_variant / "model.c").exists():
                normalized = re.sub(
                    r"rz_reuse_object_preserving\((rz_unbox_ptr\(\w+\), \d+, \d+, )UINT64_C\(0x[0-9a-f]+\), ",
                    r"rz_reuse_object(\1", c_source)
                assert normalized == (tmp / pinned_variant / "model.c").read_text(), variant
                result["generated_pair_matches"].append([pinned_variant, variant])
            site_data = instrument_generated(folder / "model.c", folder / "counted/model.c")
            if not mode.endswith("-stores") or reuse == "disabled":
                assert not any(s["masked"] for s in site_data["reuse_sites"])
            result["generated"][variant] = {"c_sha256": base.sha(folder / "model.c"),
                "counted_c_sha256": base.sha(folder / "counted/model.c"),
                "rc_sha256": base.sha(folder / "rc.txt"), **site_data}
            counted = {}
            for kind, src in (("pure", HERE / "driver.c"), ("reactive", base.PRIOR / "driver.c")):
                binary = folder / f"counted-{kind}"
                execute([*cc, *flags, *count_flags, f"-I{folder/'counted'}", f"-I{tmp/'runtime'}", f"-I{tmp}",
                         src, "-o", binary, "-lm"])
                counted[kind] = binary
            if a.repetitions:
                for kind, src in (("pure", HERE / "timing_driver.c"), ("reactive", base.PRIOR / "driver.c")):
                    binary = folder / f"plain-{kind}"
                    execute([*cc, *flags, "-O3", f"-I{folder}", f"-I{ROOT/'src/runtime'}", f"-I{tmp}", src, "-o", binary, "-lm"])
                    plain[variant, kind] = binary
            for case in cases:
                pure = case in PURE
                data = native([counted["pure" if pure else "reactive"], *CASES[case]])
                assert digests.setdefault(case, data["digest"]) == data["digest"], (case, variant)
                if pure:
                    data["profile"] = metrics(data["profile"], mode)
                else:
                    assert data.pop("step_ns") == 0
                    assert data["teardown"]["signals"] == 0
                    event_delta = base.delta(data["events"]["profile"], data["setup"]["profile"])
                    data["events_delta"] = metrics(event_delta, mode)
                    for phase in ("setup", "events", "teardown"):
                        data[phase]["profile"] = metrics(data[phase]["profile"], mode)
                if case in pinned["cases"] and pinned_variant in pinned["cases"][case]:
                    verify_pinned(data, pinned["cases"][case][pinned_variant]["data"])
                    result["pinned_rc_allocation_digest_matches"].append([case, variant])
                result["cases"].setdefault(case, {})[variant] = data
            print(f"{variant}: {len(cases)} count cases checked", flush=True)
        for case, by_variant in result["cases"].items():
            for v, after in by_variant.items():
                ref = v.removesuffix("-stores")
                if ref == v or ref not in by_variant:
                    continue
                before = by_variant[ref]
                if case in PURE:
                    comparisons = {"transform": compare(before["profile"], after["profile"])}
                else:
                    comparisons = {phase: compare(before[phase]["profile"], after[phase]["profile"])
                                   for phase in ("setup", "events", "teardown")}
                    comparisons["events_delta"] = compare(before["events_delta"], after["events_delta"])
                    assert all(before[p]["signals"] == after[p]["signals"] for p in ("setup", "events", "teardown"))
                result["count_comparisons"].setdefault(case, {})[f"{v}_vs_{ref}"] = comparisons
        if a.repetitions:
            timing_cases = list(dict.fromkeys(a.timing_case or (
                *(k for k in TIMING if k in PURE), *(k for k in TIMING if k.startswith("timing-")))))
            for i, case in enumerate(timing_cases):
                pure = case in PURE
                args = TIMING[case]
                units = a.pure_iterations if pure else args[-1]
                if pure:
                    args = [*args, units, a.batch]
                samples = {v: [] for v in variants}
                digest, orders = None, []
                for rep in range(a.repetitions):
                    order = list(variants)
                    offset = (i+rep) % len(order)
                    order = order[offset:] + order[:offset]
                    if (rep // len(order)) % 2:
                        order.reverse()
                    orders.append(order)
                    for v in order:
                        data = native([plain[v, "pure" if pure else "reactive"], *args])
                        digest = data["digest"] if digest is None else digest
                        assert data["digest"] == digest
                        if case in digests:
                            assert digest == digests[case]
                        if pure:
                            assert data["iterations"] == units
                            ns = data["transform_ns"]
                        else:
                            assert data["event_count"] == units and data["teardown"]["signals"] == 0
                            ns = data["step_ns"]
                        assert ns > 0
                        samples[v].append(ns)
                result["timing"][case] = {"arguments": args, "digest": digest, "orders": orders,
                                           **timing_summary(samples, units)}
                print(f"{case}: {a.repetitions} timing repetitions checked", flush=True)
        assert result["input_sha256"] == hashes(), "Input files changed during benchmark"
        assert result["compiler_executable_sha256"] == base.sha(compiler), "Compiler changed during benchmark"
        with a.output.open("x") as out:
            json.dump(result, out, indent=2)
            out.write("\n")


if __name__ == "__main__":
    main()

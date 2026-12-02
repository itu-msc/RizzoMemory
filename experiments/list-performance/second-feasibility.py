#!/usr/bin/env python3
"""Build manual variants of the archived linked fixtures; timing is opt-in."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
ARCHIVE = HERE / "baseline/linked-code.tar.gz"
POLICIES = ("eager", "drop-guided", "hybrid")
FIXTURES = ("perceus", "perceus-stores")
MODES = ("off", "drop", "both-stores", "A", "B", "C")
FUNCTIONS = ("list_append", "list_reverse_acc", "list_map", "list_fold")
CASES = ("append", "reverse", "map-int", "map")
FLAGS = ("-std=c11", "-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=0")


def run(*cmd):
    return subprocess.check_output([str(x) for x in cmd], cwd=ROOT, text=True)


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def patch(source, variant):
    """Match only the exact consecutive checked projections and full mask guard."""
    for name in FUNCTIONS:
        match = re.search(r"(?ms)^rz_box_t rizz_" + name + r"\([^\n]*\) \{\n.*?^\}", source)
        assert match, name
        fn = match[0]
        projection = re.search(
            r"        rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\((\w+)\), 0\);\n"
            r"        rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\(\2\), 1\);\n", fn)
        assert projection, name
        x, owner, y = projection.groups()
        keep = name != "list_fold"
        remainder = fn[projection.end():]
        if keep:
            token = re.match(r"        rz_box_t (\w+);\n", remainder)[1]
            declaration = f"        rz_box_t {token};\n"
            success = f"            {token} = {owner};\n"
            ordinary = f"            {token} = rz_make_ptr(rz_reset_object(rz_unbox_ptr({owner})));\n"
            shared = f"            {token} = rz_make_ptr(NULL);\n"
            original = (declaration + f"        if (rz_perceus_try_drop({owner}, UINT64_C(0x3), true)) {{\n"
                        + success + "        } else {\n")
        else:
            declaration = ""
            success = "            rz_full_owner->header.refcount = 0;\n            rz_free(rz_full_owner);\n"
            ordinary = f"            rz_refcount_dec_box({owner});\n"
            shared = ""
            original = f"        if (!rz_perceus_try_drop({owner}, UINT64_C(0x3), false)) {{\n"
        incs = f"            rz_refcount_inc_box({x});\n            rz_refcount_inc_box({y});\n"
        original += incs + ordinary + "        }\n"
        assert remainder.startswith(original), (name, remainder[:len(original)])
        guard = (f"{owner}.kind == RZ_BOX_PTR && rz_full_owner != NULL && "
                 "rz_full_owner->header.obj_type == RZ_OBJECT")
        exact = guard + " && rz_full_owner->header.num_fields == 2"
        shared_body = incs + "            --rz_full_owner->header.refcount;\n" + shared
        if variant == "A":
            body = ("        if (rz_full_owner->header.refcount == 1) {\n"
                    + success + "        } else {\n" + shared_body + "        }\n")
        elif variant == "B":
            # Test the shared count first after the pointer checks. Unknown
            # layouts keep the existing generic transfer and fallback.
            shared_guard = (f"{owner}.kind == RZ_BOX_PTR && rz_full_owner != NULL && "
                            "rz_full_owner->header.refcount > 1 && "
                            "rz_full_owner->header.obj_type == RZ_OBJECT && rz_full_owner->header.num_fields == 2")
            body = (f"        if ({shared_guard}) {{\n"
                    + shared_body + "        } else {\n"
                    + "".join("    " + line for line in original[len(declaration):].splitlines(True))
                    + "        }\n")
        elif variant == "C":
            # Exact ordinary positive-count owners take the fused transfer.
            # Unknown layouts use only the ordinary acquire/consume fallback,
            # never another generalized mask check.
            transfer = ("            if (rz_full_owner->header.refcount == 1) {\n"
                        + "".join("    " + line for line in success.splitlines(True))
                        + "            } else {\n"
                        + "".join("    " + line for line in shared_body.splitlines(True))
                        + "            }\n")
            body = (f"        if ({exact} && rz_full_owner->header.refcount > 0) {{\n"
                    + transfer + "        } else {\n" + incs + ordinary + "        }\n")
        else:
            raise ValueError(variant)
        replacement = (declaration + f"        rz_object_t *rz_full_owner = rz_unbox_ptr({owner});\n" + body)
        patched = fn[:projection.end()] + replacement + remainder[len(original):]
        source = source[:match.start()] + patched + source[match.end():]
    return source


def without_clock(driver):
    source = driver.read_text()
    source, count = re.subn(r"(?ms)^static uint64_t now_ns\(void\) \{.*?^\}\n", "", source)
    assert count == 1
    source, count = re.subn(r"(?m)^        uint64_t start = now_ns\(\);\n", "", source)
    assert count == 1
    source, count = re.subn(r"(?m)^        elapsed_ns \+= now_ns\(\)\s*-\s*start;\n", "", source)
    assert count == 1
    return source


def build(folder, driver, exe, *flags):
    run("gcc", *FLAGS, *flags, "-I" + str(folder),
        "-I" + str(folder.parent), "-I" + str(ROOT / "src/runtime"),
        driver, "-o", exe, "-lm")


def symbols(exe):
    result = {}
    for line in run("nm", "-S", "--size-sort", exe).splitlines():
        parts = line.split()
        if len(parts) != 4:
            continue
        name = parts[3]
        if name in {"rizz_" + x for x in FUNCTIONS} or name.startswith(
            ("rz_perceus_try_drop", "rz_reset_object", "rz_object_get_field", "rz_refcount_dec")):
            result[name] = int(parts[1], 16)
    return result


def prepare(a, temp):
    d = temp / "input"
    d.mkdir()
    with tarfile.open(ARCHIVE) as f:
        f.extractall(d, filter="data")
    output = temp / "evidence"
    output.mkdir()
    result = {"baseline_commit": "739a2c4", "archive_sha256": sha(ARCHIVE),
              "cc": run("gcc", "--version").splitlines()[0], "flags": ["-O3", *FLAGS],
              "runtime_hashes": {str(p.relative_to(ROOT)): sha(p) for p in sorted(
                  (ROOT / "src/runtime").rglob("*")) if p.is_file()}, "builds": {}}
    bins = {}
    pure = ROOT / "experiments/perceus/driver.c"
    for fixture in a.fixtures:
        parent = output / fixture
        parent.mkdir()
        driver = ROOT / "experiments" / fixture / "timing_driver.c"
        (parent / "pure_oracles.h").write_text(pure.read_text().split("int main(", 1)[0])
        if fixture == "perceus-stores":
            (parent / "store_oracles.h").write_text(
                (driver.parent / "driver.c").read_text().split("int main(", 1)[0])
        (parent / "oracle_driver.c").write_text(without_clock(driver))
        shutil.copy(driver, parent / "timing_driver.c")
        for policy in a.policies:
            for mode in a.modes:
                key = f"{fixture}/{policy}/{mode}"
                base_mode = mode if mode in MODES[:3] else "both-stores"
                orig = d / ("perceus" if fixture == "perceus" else "") / f"{policy}-{base_mode}" / "model.c"
                source = orig.read_text()
                folder = parent / f"{policy}-{mode}"
                folder.mkdir()
                model = folder / "model.c"
                model.write_text(source if mode in MODES[:3] else patch(source, mode))
                exe = folder / "timing"
                build(folder, driver, exe, "-O3")
                bins[key] = exe
                assembly = folder / "timing.asm"
                assembly.write_text(run("objdump", "-dwC", "-Mintel", exe))
                sizes = folder / "symbols.txt"
                sizes.write_text(run("nm", "-S", "--size-sort", exe))
                row = {"original_sha256": sha(orig), "source_sha256": sha(model),
                       "driver_sha256": sha(driver), "binary_sha256": sha(exe),
                       "assembly_sha256": sha(assembly), "symbols_sha256": sha(sizes),
                       "symbols": symbols(exe), "oracles": {}}
                if not a.timing:
                    oracle = folder / "oracle"
                    build(folder, parent / "oracle_driver.c", oracle, "-O3")
                    controls = ("tree", "record", "tuple", "borrow-swap") if fixture == "perceus" else ("path", "bst")
                    for case in CASES + controls:
                        for sharing in ("unique", "shared"):
                            value = json.loads(run(oracle, case, sharing, 3, 2))
                            assert value["transform_ns"] == 0
                            row["oracles"][f"{case}/{sharing}"] = value["digest"]
                    oracle.unlink()
                    probe = folder / "probe"
                    build(folder, HERE / "second-feasibility-oracles.c", probe, "-O2",
                          "-DRZ_SECOND_PROVEN=" + str(int(mode == "A")),
                          "-DRZ_SECOND_OFF=" + str(int(mode == "off")))
                    row["probe"] = run(probe).strip()
                    probe.unlink()
                    if a.sanitize:
                        build(folder, HERE / "second-feasibility-oracles.c", probe, "-O1", "-g",
                              "-fsanitize=address,undefined", "-fno-omit-frame-pointer", "-no-pie",
                              "-DRZ_SECOND_PROVEN=" + str(int(mode == "A")),
                          "-DRZ_SECOND_OFF=" + str(int(mode == "off")))
                        row["sanitized_probe"] = run(probe).strip()
                        probe.unlink()
                result["builds"][key] = row
                print(key, "built" if a.timing else "oracles passed", flush=True)
    return output, result, bins


def time_pairs(a, bins):
    results = {}
    for fixture in a.fixtures:
        for policy in a.policies:
            for case in a.cases:
                for sharing in a.sharing:
                    samples = {m: [] for m in a.modes}
                    orders, digest = [], None
                    for i in range(a.pairs):
                        offset = (i // 2) % len(a.modes)
                        order = list(a.modes[offset:] + a.modes[:offset])
                        if i % 2:
                            order.reverse()
                        orders.append(order)
                        for mode in order:
                            exe = bins[f"{fixture}/{policy}/{mode}"]
                            row = json.loads(run("taskset", "-c", a.cpu, exe, case, sharing,
                                                 a.iterations, a.batch))
                            if digest is None:
                                digest = row["digest"]
                            assert row["digest"] == digest and row["iterations"] == a.iterations
                            assert row["transform_ns"] > 0
                            samples[mode].append(row["transform_ns"])
                    ratios = {f"{m}/{b}": [x / y for x, y in zip(samples[m], samples[b])]
                              for b in ("off", "drop", "both-stores") if b in samples
                              for m in samples if m != b}
                    results[f"{fixture}/{policy}/{case}/{sharing}"] = {
                        "digest": digest, "orders": orders, "samples_ns": samples,
                        "ratios": ratios, "median_ratios": {k: statistics.median(v) for k, v in ratios.items()}}
    return results


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--fixtures", nargs="+", choices=FIXTURES, default=list(FIXTURES))
    p.add_argument("--policies", nargs="+", choices=POLICIES, default=list(POLICIES))
    p.add_argument("--modes", nargs="+", choices=MODES, default=list(MODES))
    p.add_argument("--cases", nargs="+", choices=CASES, default=list(CASES))
    p.add_argument("--sharing", nargs="+", choices=("unique", "shared"), default=["unique", "shared"])
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--evidence", type=Path, help="Archive generated C, linked assembly, oracle inputs and hashes")
    p.add_argument("--sanitize", action="store_true")
    p.add_argument("--timing", action="store_true", help="Explicit opt-in to serial paired performance timing")
    p.add_argument("--cpu", type=int)
    p.add_argument("--pairs", type=int, default=12)
    p.add_argument("--iterations", type=int, default=2048)
    p.add_argument("--batch", type=int, default=256)
    a = p.parse_args()
    if a.timing and (a.cpu not in os.sched_getaffinity(0) or a.pairs <= 0 or a.pairs % 2
                     or a.iterations <= 0 or a.batch <= 0):
        p.error("Timing needs an available --cpu, positive even --pairs and positive iterations/batch.")
    with tempfile.TemporaryDirectory(prefix="rizzo-list-second-") as td:
        evidence, result, bins = prepare(a, Path(td))
        if a.timing:
            result["timing"] = {"cpu": a.cpu, "pairs": a.pairs, "iterations": a.iterations,
                                "batch": a.batch, "cases": time_pairs(a, bins)}
        else:
            expected = {}
            for key, row in result["builds"].items():
                fixture, _, _ = key.split("/")
                for case, digest in row["oracles"].items():
                    assert expected.setdefault((fixture, case), digest) == digest, (key, case)
        a.output.write_text(json.dumps(result, indent=2) + "\n")
        if a.evidence:
            shutil.copy(a.output, evidence / "manifest.json")
            shutil.copy(HERE / "second-feasibility-oracles.c", evidence / "probe.c")
            shutil.copy(Path(__file__), evidence / "runner.py")
            for exe in bins.values():
                exe.unlink()
            with tarfile.open(a.evidence, "w:gz") as archive:
                archive.add(evidence, arcname="evidence")


if __name__ == "__main__":
    main()

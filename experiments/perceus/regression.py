#!/usr/bin/env python3
"""Compile source-level ownership cases with the current compiler and run native oracles.

Default: the full 4 x 3 x 2 x 2 x 2 matrix, with ASan/UBSan and leak detection.
Run with python3 experiments/perceus/regression.py [--jobs 3].
The script does not modify the compiler, runtime, or profiling inputs.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
from itertools import product
import os
from pathlib import Path
import re
import shlex
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PERCEUS = ("off", "drop", "immediate", "both")
REUSE = ("eager", "drop-guided", "disabled")
HELPER = re.compile(r"rz_perceus_try_drop\(\w+, UINT64_C\(0x([0-9a-f]+)\), (true|false)\)")


def run(args, **kwargs):
    return subprocess.run(list(map(str, args)), cwd=ROOT, check=True, text=True,
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT, **kwargs).stdout


def body(c, name):
    found = re.search(rf"(?m)^rz_box_t rizz_{name}\([^\n]+\) \{{\n(.*?)^\}}$", c, re.S | re.M)
    assert found, f"missing generated function {name}"
    return found[1]


def verify_c(c, perceus, reuse):
    drop = perceus in ("drop", "both")
    immediate = perceus in ("immediate", "both")
    keep = "true" if reuse != "disabled" else "false"
    if not drop:
        assert not HELPER.search(c)
    else:
        # Precise positive sites, including true drop and reset, distinct alias
        # slots, repeated output and projection, mixed pointer/immediate mask,
        # and guarded fallback for both directions of cross-layout reuse.
        positives = {
            "reg_swap": (3, keep),
            "list_reverse_acc": (3, keep),
            "reg_mixed": (2 if immediate else 3, keep),
            "reg_repeat_output": (1, keep),
            "reg_repeat_projection": (1, keep),
            "reg_partial": (1, "false"),
            "reg_partial_reset": (1, keep),
            "reg_from_signal": (1, "false"),
            "reg_to_signal": (31, keep),
            "reg_from_signal_layout": (1, keep),
        }
        for name, expected in positives.items():
            section = body(c, name)
            actual = [(int(mask, 16), storage) for mask, storage in HELPER.findall(section)]
            assert actual == [expected], (name, expected, actual)
            assert ("rz_reset_object(" if expected[1] == "true" else "rz_refcount_dec_box(") in section
            # Every guarded attempt retains a fallback increment, even on the
            # signal sites. Their actual rejection is checked by tracked_drop.
            assert "rz_refcount_inc_box(" in section, name
        repeated = body(c, "reg_repeat_projection")
        assert repeated.index("rz_refcount_inc_box(") < repeated.index("rz_perceus_try_drop"), repeated
        repeated = body(c, "reg_repeat_output")
        assert repeated.count("rz_refcount_inc_box(") == 3, repeated
        partial = body(c, "reg_partial_reset")
        assert partial.index("rz_perceus_try_drop(") < partial.index("rz_apply1("), partial

    for name in ("reg_borrowed", "reg_equal", "reg_from_global", "reg_pap",
                 "reg_int", "reg_unit", "reg_channel", "reg_poly", "reg_string", "reg_bool"):
        assert not HELPER.search(body(c, name)), name
    for name in ("reg_int", "reg_unit", "reg_channel"):
        section = body(c, name)
        assert ("rz_refcount_inc_box(rizz_x)" in section) == (not immediate), name
    for name in ("reg_poly", "reg_string", "reg_bool"):
        assert "rz_refcount_inc_box(rizz_x)" in body(c, name), name
    assert "rz_refcount_inc_box(rizz_reg_global)" in body(c, "reg_from_global")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jobs", type=int, default=min(3, os.cpu_count() or 1))
    parser.add_argument("--reuse", choices=REUSE, action="append")
    parser.add_argument("--perceus", choices=PERCEUS, action="append")
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-std=c11", "-g", "-O0", "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
             "-fno-omit-frame-pointer", "-DRZ_HEAP_STATS"]
    if os.name == "posix":
        flags += ["-fno-pie", "-no-pie"]
    env = os.environ.copy()
    env["ASAN_OPTIONS"] = "halt_on_error=1:detect_leaks=1"
    env["UBSAN_OPTIONS"] = "halt_on_error=1:print_stacktrace=1"

    print(run([*cc, "--version"]).splitlines()[0], flush=True)
    print("Build compiler: opam exec -- dune build src/bin/main.exe", flush=True)
    run(["opam", "exec", "--", "dune", "build", "src/bin/main.exe"])
    compiler = ROOT / "_build/default/src/bin/main.exe"

    with tempfile.TemporaryDirectory(prefix="rizzo-perceus-regression-") as td:
        tmp = Path(td)
        configs = list(product(args.perceus or PERCEUS, args.reuse or REUSE))
        for perceus, reuse in configs:
            directory = tmp / f"{perceus}-{reuse}"
            directory.mkdir()
            run([compiler, "--perceus", perceus, "--reuse-mode", reuse,
                 "--overwrite-stdpath", ROOT / "src/stdlib",
                 HERE / "regression.rizz", "-o", directory / "regression-generated"])
            verify_c((directory / "regression-generated.c").read_text(), perceus, reuse)
            print(f"PASS generated C {perceus}/{reuse}", flush=True)

        def native(config):
            perceus, reuse, scheduler, destination, debug = config
            directory = tmp / f"{perceus}-{reuse}"
            label = f"{perceus}/{reuse}/scheduler={scheduler}/destination={destination}/fields={5+debug}"
            binary = directory / f"native-{scheduler}-{destination}-{debug}"
            defines = [f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={destination}",
                       f"-DREG_DROP={int(perceus in ('drop', 'both'))}",
                       f"-DREG_REUSE={int(reuse != 'disabled')}"]
            if debug:
                defines += ["-D__RZ_DEBUG_INFO"]
            try:
                run([*cc, *flags, *defines, f"-I{ROOT / 'src/runtime'}", f"-I{directory}",
                     HERE / "regression.c", "-o", binary, "-lm"], env=env)
                stdout = run([binary], env=env)
                assert "PASS: helper" in stdout, stdout
                print(f"{label}: {stdout.splitlines()[-1]}", flush=True)
            except subprocess.CalledProcessError as exc:
                raise RuntimeError(f"{label}: exit {exc.returncode}\n{exc.stdout}") from exc

        cases = [(p, r, s, d, debug) for p, r in configs
                 for s, d, debug in product((0, 4), (0, 1), (0, 1))]
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            list(pool.map(native, cases))
        print(f"PASS: {len(configs)} generated C checks; {len(cases)} ASan/UBSan native configurations.", flush=True)


if __name__ == "__main__":
    main()

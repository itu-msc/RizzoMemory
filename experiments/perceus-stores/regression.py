#!/usr/bin/env python3
"""Check compiler-produced store masks and sanitizer-tested native oracles.

Source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh (or an equivalent opam
environment) before running. The default matrix has 96 native configurations.
Only ordinary field assignment counters are added to a disposable runtime copy.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
from itertools import product
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PERCEUS = ("drop", "drop-stores", "both", "both-stores")
REUSE = ("eager", "drop-guided", "disabled")
MASK = re.compile(r"rz_reuse_object_preserving\(rz_unbox_ptr\(\w+\), \d+, \d+, UINT64_C\(0x([0-9a-f]+)\)")


def run(args, **kwargs):
    result = subprocess.run(list(map(str, args)), cwd=ROOT, text=True,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, **kwargs)
    if result.returncode:
        raise RuntimeError(f"{shlex.join(map(str, args))}: exit {result.returncode}\n{result.stdout}")
    return result.stdout


def body(c, name):
    found = re.search(rf"(?m)^rz_box_t rizz_{name}\([^\n]+\) \{{\n(.*?)^\}}$", c, re.S | re.M)
    assert found, f"missing generated function {name}"
    return found[1]


def verify_c(c, perceus, reuse):
    expected = {
        "list_append": [1],
        "list_reverse_acc": [1],
        "reg_wide": [15],
        "reg_equal_new": [2],
        "reg_tree": [5, 30],
        "reg_signal_child": [1],
        "reg_from_signal_once": [1],
    } if perceus.endswith("-stores") and reuse != "disabled" else {}
    functions = (*expected, "reg_swap", "reg_branch", "reg_token_branch", "reg_from_signal",
                 "reg_to_signal", "reg_equal", "reg_pap", "reg_from_global",
                 "list_append", "list_reverse_acc", "reg_wide", "reg_equal_new",
                 "reg_tree", "reg_signal_child", "reg_from_signal_once")
    for name in set(functions):
        section = body(c, name)
        actual = [int(x, 16) for x in MASK.findall(section)]
        assert actual == expected.get(name, []), (name, expected.get(name, []), actual)
    assert len(MASK.findall(c)) == sum(map(len, expected.values()))
    if expected:
        for name in ("list_append", "reg_wide", "reg_equal_new"):
            section = body(c, name)
            assert section.index("rz_perceus_try_drop(") < section.index("rz_call(") < section.index("rz_reuse_object_preserving("), name
        section = body(c, "reg_signal_child")
        assert section.index("rz_perceus_try_drop(") < section.index("rz_apply1(") < section.index("rz_reuse_object_preserving(")
    if reuse in ("eager", "hybrid"):
        section = body(c, "reg_token_branch")
        assert section.index("rz_perceus_try_drop(") < section.index("rz_eq(") < section.index("switch", section.index("rz_eq("))
        assert section.count("rz_reuse_object(") == 2
    return expected


def verify_synthetic_ir(tmp):
    # Source-level programs cannot name internal reset tokens. Exercise the
    # backend directly on synthetic RC IR to check escape rejection. These
    # malformed escape cases are emission-only tests, never executed as C.
    ir = tmp / "ir.ml"
    ir.write_text("""open Rizzoc__.Refcount_private.Refcount_core
let reused = Ctor {tag=0; fields=[Var "child"]}
let consume after = FnLet ("out",RReuse ("token",reused),after)
let reuse = consume (FnRet (Var "out"))
let site rest = FnLet ("child", RProj (0,"p"), FnInc ("child", FnLet ("token", RReset "p",rest)))
let fn rest = Fun (["p"],site rest)
let functions = [
    "entry",Fun (["unit"],FnRet (Const (Rizzoc__.Ast.CInt 0)));
    "probe",Fun (["a"],FnRet (Var "a"));
    "success",fn reuse;
    "escape_before",fn (FnLet ("alias", RCall ("probe",[Var "token"]), reuse));
    "escape_after",fn (consume (FnRet (Var "token")));
    "child_use",fn (FnLet ("alias", RCall ("probe",[Var "child"]), reuse));
    "child_rebind",fn (FnLet ("child", RConst (Rizzoc__.Ast.CInt 7), reuse));
    "token_rebind",fn (FnLet ("token", RConst (Rizzoc__.Ast.CInt 7), reuse));
]
let () = Rizzoc__.Backend_c.emit_c_code ~perceus_drop:true ~perceus_stores:true (RefProg { functions; globals=[] }) Sys.argv.(1)
""")
    lib = ROOT / "_build/default/src/lib"
    run(["opam", "exec", "--", "dune", "build", "src/lib/rizzoc.cma"])
    exe = tmp / "ir.exe"
    run(["opam", "exec", "--", "ocamlfind", "ocamlc", "-linkpkg", "-package", "fmt,unix",
         "-I", lib / ".rizzoc.objs/byte", lib / "rizzoc.cma", ir, "-o", exe])
    c = tmp / "ir.c"
    run([exe, c])
    text = c.read_text()
    assert MASK.findall(body(text, "success")) == ["1"]
    for name in ("escape_before", "escape_after", "child_use", "child_rebind", "token_rebind"):
        section = body(text, name)
        assert not MASK.search(section), name
        assert "rz_reuse_object(" in section, name
    print("PASS synthetic RC emission: positive, token escape before/after reuse, intervening child use, child/token rebinding", flush=True)


def instrument_runtime(tmp):
    runtime = tmp / "runtime"
    shutil.copytree(ROOT / "src/runtime", runtime)
    core = runtime / "core.h"
    source = core.read_text()
    decl = "rz_object_t *rz_ctor(int16_t tag"
    assert source.count(decl) == 1
    source = source.replace(decl, "static uint64_t regression_field_writes;\n\n" + decl)
    # Match the actual assignments, not the masks or predicted store count.
    # The braces preserve a single-statement conditional around a skipped store.
    for target, n in (("obj->fields[i] = field;", 1), ("objf->fields[i] = args[i];", 2)):
        assert source.count(target) == n, target
        source = source.replace(target, "{ ++regression_field_writes; " + target + " }")
    core.write_text(source)
    return runtime


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jobs", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--perceus", choices=PERCEUS, action="append")
    parser.add_argument("--reuse", choices=(*REUSE, "hybrid"), action="append")
    parser.add_argument("--scheduler", choices=(0, 4), type=int, action="append")
    parser.add_argument("--destination", choices=(0, 1), type=int, action="append")
    parser.add_argument("--debug", choices=(0, 1), type=int, action="append")
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")

    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-std=c11", "-g", "-O0", "-fsanitize=address,undefined",
             "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-DRZ_HEAP_STATS"]
    if os.name == "posix":
        flags += ["-fno-pie", "-no-pie"]
    env = os.environ.copy()
    env["ASAN_OPTIONS"] = "halt_on_error=1:detect_leaks=1"
    env["UBSAN_OPTIONS"] = "halt_on_error=1:print_stacktrace=1"
    print(run([*cc, "--version"]).splitlines()[0], flush=True)
    print("Build compiler: opam exec -- dune build src/bin/main.exe", flush=True)
    run(["opam", "exec", "--", "dune", "build", "src/bin/main.exe"])
    compiler = ROOT / "_build/default/src/bin/main.exe"

    with tempfile.TemporaryDirectory(prefix="rizzo-store-regression-") as td:
        tmp = Path(td)
        verify_synthetic_ir(tmp)
        runtime = instrument_runtime(tmp)
        configs = list(product(args.perceus or PERCEUS, args.reuse or REUSE))
        for perceus, reuse in configs:
            directory = tmp / f"{perceus}-{reuse}"
            directory.mkdir()
            run([compiler, "--perceus", perceus, "--reuse-mode", reuse,
                 "--overwrite-stdpath", ROOT / "src/stdlib",
                 HERE / "regression.rizz", "-o", directory / "regression-generated"])
            expected = verify_c((directory / "regression-generated.c").read_text(), perceus, reuse)
            print(f"PASS generated C {perceus}/{reuse}: {expected}", flush=True)

        def native(config):
            perceus, reuse, scheduler, destination, debug = config
            directory = tmp / f"{perceus}-{reuse}"
            label = f"{perceus}/{reuse}/scheduler={scheduler}/destination={destination}/fields={5+debug}"
            binary = directory / f"native-{scheduler}-{destination}-{debug}"
            defines = [f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={destination}",
                       f"-DREG_STORES={int(perceus.endswith('-stores'))}",
                       f"-DREG_REUSE={int(reuse != 'disabled')}", f"-DREG_EAGER={int(reuse in ('eager', 'hybrid'))}"]
            if debug:
                defines += ["-D__RZ_DEBUG_INFO"]
            try:
                run([*cc, *flags, *defines, f"-I{runtime}", f"-I{directory}",
                     HERE / "regression.c", "-o", binary, "-lm"], env=env)
                stdout = run([binary], env=env)
                assert "PASS: preserving reuse oracles" in stdout, stdout
                counters = [line for line in stdout.splitlines() if " calls=" in line]
                return label, counters
            except (RuntimeError, AssertionError) as exc:
                raise RuntimeError(f"{label}: {exc}") from exc

        cases = [(p, r, s, d, debug) for p, r in configs
                 for s, d, debug in product(args.scheduler or (0, 4),
                                           args.destination or (0, 1), args.debug or (0, 1))]
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            previous = {}
            for config, (label, counters) in zip(cases, pool.map(native, cases)):
                key = config[:2]
                if key not in previous:
                    previous[key] = counters
                    print(f"PASS native {label}", flush=True)
                    for line in counters:
                        print(f"    {line}", flush=True)
                else:
                    # Counts must also agree across scheduler, destination and
                    # debug-layout configurations.
                    assert counters == previous[key], label
                    print(f"PASS native {label} (identical counts)", flush=True)
        print(f"PASS: {len(configs)} generated C checks; {len(cases)} ASan/UBSan native configurations.", flush=True)


if __name__ == "__main__":
    main()

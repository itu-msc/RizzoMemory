#!/usr/bin/env python3
"""Check generated helper selection and native ASan/UBSan behavior. No timing."""
import argparse
import hashlib
import itertools
import os
from pathlib import Path
import re
import shlex
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
EXPECTED = {
    "reg_affine": 2, "reg_chain": 2, "reg_wide": 8,
    "reg_wide_call": 2, "reg_constant": 1, "reg_id_int": 1,
}
RAW = re.compile(r"^static int64_t (rz_raw_\w+)\(([^\n]*)\) \{\n(.*?)^\}\n", re.M | re.S)
RAW_DECL = re.compile(r"^static int64_t rz_raw_\w+\([^\n]*\);\n", re.M)
BOXED = re.compile(r"^rz_box_t (\w+)\(size_t _, rz_box_t\* args\) \{\n(.*?)^\}\n", re.M | re.S)
EXPECTED_EFFECT = b"\x1b[16;2H\x1b[4;18H\n"
SAN_FLAGS = ("-std=gnu11", "-O1", "-g", "-fsanitize=address,undefined",
             "-fno-sanitize-recover=all", "-fno-omit-frame-pointer", "-no-pie")


def run(args, log, *, env=None):
    args = list(map(str, args))
    result = subprocess.run(args, cwd=ROOT, env=env, capture_output=True)
    log.with_suffix(".command.txt").write_text(shlex.join(args) + "\n")
    log.with_suffix(".stdout").write_bytes(result.stdout)
    log.with_suffix(".stderr").write_bytes(result.stderr)
    if result.returncode:
        raise RuntimeError(f"exit {result.returncode}: {shlex.join(args)}; logs: {log.parent}")
    return result.stdout, result.stderr


def check(ok, what):
    if not ok:
        raise AssertionError(what)


def stripped(s):
    """Delete only the new helper declarations, definitions and guarded entries."""
    s = RAW.sub("", RAW_DECL.sub("", s))
    s = re.sub(r"^    if \(_ == \d+ && [^\n]+\) \{\n"
               r"        return rz_make_int\(rz_raw_\w+\([^\n]*\)\);\n"
               r"    \}\n", "", s, flags=re.M)
    return "\n".join(line for line in s.splitlines() if line.strip())


def shapes(source, mode):
    matches = list(RAW.finditer(source))
    helpers = {m[1]: (m[2], m[3]) for m in matches}
    expected = {"rz_raw_rizz_" + k: v for k, v in EXPECTED.items()} if mode == "int" else {}
    check(len(matches) == len(helpers), "duplicate raw definitions")
    # Exact set also rejects lifted lambdas, all-owned wrappers, shadowed
    # locals, mixed/poly signatures and every unsupported operation/control.
    check(set(helpers) == set(expected), f"{mode} helper set: {sorted(helpers)}")
    boxed = dict(BOXED.findall(source))
    for name, arity in expected.items():
        params, body = helpers[name]
        args = params.split(", ")
        check(len(args) == arity and all(re.fullmatch(r"int64_t \w+", a) for a in args),
              f"{name} parameter types/arity")
        check("rz_box_t" not in body and "rz_call(" not in body and "rz_refcount_" not in body,
              f"{name} has boxed operations")
        check(re.search(r"^    return \w+;", body, re.M), f"{name} raw return")
        boxed_body = boxed[name.removeprefix("rz_raw_")]
        guard = " && ".join([f"_ == {arity}"] +
                            [f"rz_box_kind(args[{i}]) == RZ_BOX_INT" for i in range(arity)])
        unbox = ", ".join(f"rz_unbox_int(args[{i}])" for i in range(arity))
        check(f"if ({guard}) {{\n        return rz_make_int({name}({unbox}));\n    }}" in boxed_body,
              f"{name} boxed guard, argument order or return")
        check("= args[0];" in boxed_body, f"{name} missing boxed fallback")
    if mode == "int":
        chain = helpers["rz_raw_rizz_reg_chain"][1]
        wide = helpers["rz_raw_rizz_reg_wide_call"][1]
        check(chain.count("rz_raw_rizz_reg_affine(") == 2, "two saturated affine calls")
        call = re.search(r"rz_raw_rizz_reg_wide\(([^)]*)\)", wide)
        check(call is not None and len(call[1].split(", ")) == 8, "saturated wide call")
    else:
        check("rz_raw_" not in source, "off mode emits raw references")
    return sorted(helpers)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path, default=ROOT/"_build/default/src/bin/main.exe",
                        help="already-built current rizzoc")
    parser.add_argument("--logs", type=Path, required=True, help="new output directory")
    args = parser.parse_args()
    compiler = args.compiler.resolve()
    logs = args.logs.resolve()
    logs.mkdir(parents=True, exist_ok=False)
    cc = shlex.split(os.environ.get("CC", "gcc"))
    env = dict(os.environ, ASAN_OPTIONS="detect_leaks=1:halt_on_error=1",
               UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
    # Record exact toolchain and generated source alongside command/output logs.
    run([*cc, "--version"], logs/"cc")
    (logs/"compiler.sha256").write_text(hashlib.sha256(compiler.read_bytes()).hexdigest()+"\n")
    outputs = []
    for perceus in ("off", "immediate"):
        sources = {}
        for mode in ("off", "int"):
            folder = logs/f"{perceus}-{mode}"
            folder.mkdir()
            run([compiler, "--overwrite-stdpath", ROOT/"src/stdlib", "--reuse-mode", "eager",
                 "--perceus", perceus, "--typed-backend", mode, HERE/"regression.rizz",
                 "-o", folder/"model"], folder/"compiler")
            source = (folder/"model.c").read_text()
            helpers = shapes(source, mode)
            (folder/"helpers.txt").write_text("\n".join(helpers)+("\n" if helpers else ""))
            sources[mode] = source
            for scheduler, dest in itertools.product((0, 4), (0, 1)):
                case = folder/f"scheduler{scheduler}-dest{dest}"
                case.mkdir()
                run([*cc, *SAN_FLAGS, f"-DRZ_HEAP_SCHEDULER={scheduler}",
                     f"-DRZ_HEAP_DESTINATION={dest}", f"-I{ROOT/'src/runtime'}", f"-I{folder}",
                     HERE/"regression.c", "-o", case/"oracle", "-lm"], case/"build")
                stdout, stderr = run([case/"oracle"], case/"oracle", env=env)
                check(not stderr, f"unexpected sanitizer stderr: {case}")
                check(stdout.startswith(EXPECTED_EFFECT)
                      and re.fullmatch(rb"regression ok [0-9a-f]{16}\n", stdout[len(EXPECTED_EFFECT):]),
                      f"effect order or result output: {case}")
                check(not outputs or stdout == outputs[0], f"cross-mode mismatch: {case}")
                outputs.append(stdout)
                print(f"PASS {perceus}/{mode}/scheduler{scheduler}/dest{dest}: "
                      + stdout[len(EXPECTED_EFFECT):].decode().strip(), flush=True)
        check(stripped(sources["int"]) == stripped(sources["off"]),
              f"{perceus}: boxed C changed beyond guarded helper entry")
        print(f"PASS {perceus}: exact helper set, arities, guards and unchanged boxed C", flush=True)
    print(f"PASS {len(outputs)} ASan/UBSan variants, identical effects and semantic digest")


if __name__ == "__main__":
    main()

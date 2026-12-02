#!/usr/bin/env python3
"""Check RC decisions and native behavior of all four reuse modes.

Source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh (or another equivalent
opam environment) before running. The default matrix has 32 native builds.
Only actual generated C and the unmodified runtime are executed.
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
MODES = ("eager", "drop-guided", "hybrid", "disabled")
ANSI = re.compile(r"\x1b\[[0-9;]*m")


def run(args, **kwargs):
    args = list(map(str, args))
    result = subprocess.run(args, cwd=ROOT, text=True, stdout=subprocess.PIPE,
                            stderr=subprocess.STDOUT, **kwargs)
    if result.returncode:
        raise RuntimeError(f"{shlex.join(args)}: exit {result.returncode}\n{result.stdout}")
    return result.stdout


def function(rc, name):
    found = re.search(rf"^fun {name}\([^\n]*\) =\n(.*?)(?:\n\n|\Z)", rc, re.M | re.S)
    assert found, name
    return found[1]


def require(pattern, body):
    found = re.search(pattern, body)
    assert found, (pattern, body)
    return found


def decisions(rc, mode):
    eager = mode in ("eager", "hybrid")
    enabled = mode != "disabled"

    def counts(name, resets, reuses):
        section = function(rc, name)
        assert section.count(" = reset ") == resets, (mode, name, section)
        assert section.count(" = reuse ") == reuses, (mode, name, section)
        return section

    # Capture: the increment feeds the reset, while Ctor2 owns the other
    # reference. The reset cannot succeed. Check operand and token identity.
    section = counts("map_match", int(mode == "eager"), int(mode == "eager"))
    if mode == "eager":
        capture = require(r"inc s;\s+let (\w+) = Ctor2\(s\) in\s+let (\w+) = reset s in", section)
        require(rf"reuse {capture[2]} in Signal\(", section)
    else:
        require(r"let \w+ = Ctor2\(s\) in\s+inc f;", section)
        assert "inc s;" not in section
    counts("map_no_match", 0, 0)

    # Stop can reuse a unique predecessor on the stopping arm; the
    # continuing arm's tail captures the predecessor.
    section = counts("stop", 2 if mode == "eager" else int(enabled),
                     2 if mode == "eager" else int(enabled))
    if enabled:
        hit = require(r"let (\w+) = reset (\w+) in[\s\S]*?reuse \1 in Signal\(\w+, never\)", section)
        if mode != "eager":
            assert f"inc {hit[2]};" not in section

    # Zero fields do not prove a static singleton. The heap Nil has a
    # useful eager reset, and unknown Bool arguments must remain unknown.
    section = counts("list_map", (1 + int(eager)) if enabled else 0,
                     (1 + int(eager)) if enabled else 0)
    nil = section.split("| #1", 1)[0]
    if eager:
        require(r"let (\w+) = reset lst in\s+let \w+ = reuse \1 in Ctor0\(\) in", nil)
    else:
        require(r"dec lst;[\s\S]*?let \w+ = Ctor0\(\) in", nil)
    counts("list_append", int(enabled), int(enabled))
    counts("reg_bool", 2 * int(eager), 2 * int(eager))

    # Unlike a parameter or indirect call, a saturated known eq builtin
    # produces static Bool storage. Preserve the real FnDec on each arm.
    section = counts("reg_known_bool", 2 * int(mode == "eager"), 2 * int(mode == "eager"))
    flag = require(r"let (\w+) = eq\(a, b\) in", section)[1]
    for arm in (0, 1):
        if mode == "eager":
            require(rf"\| #{arm} let (\w+) = reset {flag} in\s+let \w+ = reuse \1 in Ctor0\(\) in", section)
        else:
            require(rf"\| #{arm} dec {flag};\s+let \w+ = Ctor0\(\) in", section)

    counts("reg_pair", 2 * int(eager), 2 * int(eager))
    counts("reg_tree", 3 if eager else int(enabled), 3 if eager else int(enabled))
    section = counts("reg_token_branch", int(eager), 2 * int(eager))
    if eager:
        token = require(r"let (\w+) = reset p in\s+let flag = eq\(", section)[1]
        assert section.count(f"reuse {token} in Ctor0(") == 2
        assert f"dec {token};" not in section
    else:
        require(r"dec p;\s+let flag = eq\(", section)
    counts("reg_outside", int(mode in ("hybrid", "drop-guided")),
           int(mode in ("hybrid", "drop-guided")))
    section = counts("reg_global_pair", int(mode == "eager"), int(mode == "eager"))
    assert "dec reg_global;" not in section
    if mode == "eager":
        token = require(r"inc reg_global;\s+let (\w+) = reset reg_global in", section)[1]
        require(rf"reuse {token} in Ctor0\(", section)
    else:
        assert "inc reg_global;" not in section

    for name in ("reg_signal_child", "reg_to_signal", "reg_from_signal"):
        section = counts(name, int(enabled), int(enabled))
        if enabled:
            token = require(r"let (\w+) = reset p in", section)[1]
            require(rf"reuse {token} in (?:Ctor0|Signal)\(", section)
        if name == "reg_signal_child":
            require(r"(?:reset p in|dec p;)[\s\S]*?let initial = observe ", section)

    # Incomplete eager token group: statically inspect it, but never
    # execute eager's unsupported filter branch. Hybrid must drop the
    # original owner and use ordinary allocations in that group.
    section = counts("list_filter", 3 if mode == "eager" else 2 if mode == "hybrid" else 0,
                     3 if mode == "eager" else 2 if mode == "hybrid" else 0)
    if mode == "eager":
        token = require(r"\| #1 let [\s\S]*?let (\w+) = reset lst in\s+inc f;", section)[1]
        require(rf"reuse {token} in Ctor1\(", section)
        require(rf"\| #1 dec {token};", section)
    elif mode == "hybrid":
        assert " = reset lst in" not in section.split("| #1", 1)[1]
        require(r"dec lst;\s+inc f;", section)
        require(r"let \w+ = Ctor1\(", section)
        # Predicate is an indirect call, so its zero-field pair stays.
        flag = require(r"let (\w+) = f \w+ in", section)[1]
        require(rf"let (\w+) = reset {flag} in\s+let \w+ = reuse \1 in Ctor0\(\) in", section)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jobs", type=int, default=min(4, os.cpu_count() or 1))
    parser.add_argument("--reuse", choices=MODES, action="append")
    parser.add_argument("--scheduler", type=int, choices=(0, 4), action="append")
    parser.add_argument("--destination", type=int, choices=(0, 1), action="append")
    parser.add_argument("--debug", type=int, choices=(0, 1), action="append")
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")

    compiler = ROOT / "_build/default/src/bin/main.exe"
    run(["opam", "exec", "--", "dune", "build", "src/bin/main.exe"])
    cc = shlex.split(os.environ.get("CC", "cc"))
    print(run([*cc, "--version"]).splitlines()[0], flush=True)
    flags = ["-std=c11", "-g", "-O0", "-fsanitize=address,undefined",
             "-fno-sanitize-recover=all", "-fno-omit-frame-pointer",
             "-DRZ_HEAP_STATS"]
    if os.name == "posix":
        flags += ["-fno-pie", "-no-pie"]
    env = os.environ.copy()
    env.update(ASAN_OPTIONS="halt_on_error=1:detect_leaks=1",
               UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
    modes = args.reuse or MODES

    with tempfile.TemporaryDirectory(prefix="rizzo-hybrid-regression-") as td:
        tmp = Path(td)
        ownership = None
        for mode in modes:
            directory = tmp / mode
            directory.mkdir()
            rc = run([compiler, "--reuse-mode", mode, "--perceus", "off",
                      "--overwrite-stdpath", ROOT / "src/stdlib", "--print-ast:rc",
                      HERE / "regression.rizz", "-o", directory / "regression-generated"])
            rc = ANSI.sub("", rc)
            decisions(rc, mode)
            # The RC printer places the parameter convention on the line
            # before each function declaration. All modes must agree.
            signatures = re.findall(r"^([^\n]*: (?:Owned|Borrowed))\n(fun [^\n]+)", rc, re.M)
            assert signatures
            if ownership is None:
                ownership = signatures
            else:
                assert signatures == ownership, mode
            print(f"PASS exact RC decisions and ownership: {mode}", flush=True)

        def native(config):
            mode, scheduler, destination, debug = config
            directory = tmp / mode
            label = f"{mode}/scheduler={scheduler}/destination={destination}/fields={5+debug}"
            binary = directory / f"native-{scheduler}-{destination}-{debug}"
            defines = [f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={destination}",
                       f"-DREG_REUSE={int(mode != 'disabled')}",
                       f"-DREG_ZERO_REUSE={int(mode in ('eager', 'hybrid'))}",
                       f"-DREG_FILTER={int(mode != 'eager')}"]
            if debug:
                defines += ["-D__RZ_DEBUG_INFO"]
            try:
                run([*cc, *flags, *defines, f"-I{ROOT / 'src/runtime'}", f"-I{directory}",
                     HERE / "regression.c", "-o", binary, "-lm"], env=env)
                output = run([binary], env=env)
                assert "PASS native hybrid reuse oracles" in output, output
            except (RuntimeError, AssertionError) as exc:
                raise RuntimeError(f"{label}: {exc}") from exc
            return label

        configs = list(product(modes, args.scheduler or (0, 4),
                               args.destination or (0, 1), args.debug or (0, 1)))
        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            for label in pool.map(native, configs):
                print(f"PASS native {label}", flush=True)
        print(f"PASS: {len(modes)} exact RC checks; {len(configs)} ASan/UBSan native configurations.")
        if "eager" in modes:
            print("Eager list_filter: static check only; no native execution of its incomplete token group.")


if __name__ == "__main__":
    main()

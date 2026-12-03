#!/usr/bin/env python3
"""Compare force-included HO policy to explicit flags on generated C."""
import argparse
import hashlib
import itertools
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
HEADER = HERE / "ho-auto.h"
DEST = "RZ_HEAP_DESTINATION"
SCHED = "RZ_HEAP_SCHEDULER"
HO = "RZ_HEAP_DESTINATION_HO"
MARKER = "RZ_DESTINATION_HO_ADAPTERS"
FLAGS = ["-Werror=undef", "-I", str(ROOT / "src/runtime")]
FIXTURES = {
    "adapter": ROOT / "experiments/destination-higher-order/regression.rizz",
    "direct": HERE / "no-adapters.rizz",
}


def digest(data):
    return hashlib.sha256(data).hexdigest()


def run(command, *, env=None):
    command = [str(a) for a in command]
    proc = subprocess.run(command, cwd=ROOT, env=env, capture_output=True)
    if proc.returncode:
        raise RuntimeError(
            f"{shlex.join(command)}: exit {proc.returncode}\n"
            f"{proc.stdout.decode(errors='replace')}{proc.stderr.decode(errors='replace')}"
        )
    return proc.stdout, proc.stderr.decode()


def macro_flags(dest, sched, ho):
    return [f"-D{name}={value}" for name, value in zip(
        (DEST, SCHED, HO), (dest, sched, ho)) if value is not None]


def force_flags(dest, sched, ho):
    return ["-include", str(HEADER), *macro_flags(dest, sched, ho)]


def inspect(cc, source, flags):
    command = [cc, *FLAGS, *flags, str(source)]
    preprocessed, pp_stderr = run([*command, "-E", "-P"])
    macros, macro_stderr = run([*command, "-E", "-dM"])
    values = {}
    for line in macros.decode().splitlines():
        parts = line.split(maxsplit=2)
        if len(parts) == 3 and parts[1] in (DEST, SCHED, HO, MARKER):
            values[parts[1]] = parts[2]
    return preprocessed, values, [pp_stderr, macro_stderr]


def require(condition, details):
    if not condition:
        raise AssertionError(details)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compiler", type=Path,
                        default=ROOT / "_build/default/src/bin/main.exe")
    parser.add_argument("--cc", default="gcc")
    parser.add_argument("--emcc", help="Enable Emscripten checks (e.g. emcc)")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    native = shutil.which(args.cc)
    require(native is not None, f"C compiler not found: {args.cc}")
    compilers = {"native": native}
    if args.emcc:
        compilers["wasm"] = shutil.which(args.emcc)
        require(compilers["wasm"] is not None, f"emcc not found: {args.emcc}")
    compiler = args.compiler.resolve()
    report = {
        "revision": run(["git", "rev-parse", "HEAD"])[0].decode().strip(),
        "compiler_sha256": digest(compiler.read_bytes()),
        "header_sha256": digest(HEADER.read_bytes()),
        "toolchains": {key: run([cc, "--version"])[0].decode().splitlines()[0]
                       for key, cc in compilers.items()},
        "fixtures": {},
        "cases": [],
        "warnings": [],
        "wasm_links": [],
    }
    with tempfile.TemporaryDirectory(prefix="rizzo-ho-auto-") as tmp:
        tmp = Path(tmp)
        # rizzoc emits C and invokes gcc on PATH, with no HO-specific CLI
        # option. Inject C flags into that invocation, not into the OCaml
        # backend. Each invocation writes real generated C and links it.
        wrapper = tmp / "gcc"
        env = dict(os.environ, PATH=f"{tmp}{os.pathsep}{os.environ['PATH']}")

        def warning(label, stderr):
            if stderr:
                report["warnings"].append({"case": label, "stderr": stderr})

        def generate(fixture, output, flags, label):
            wrapper.write_text("#!/bin/sh\nexec " +
                               shlex.join([native, "-Werror=undef", *flags]) +
                               ' "$@"\n')
            wrapper.chmod(0o755)
            _, stderr = run([compiler, "--reuse-mode", "eager", "--perceus", "off",
                             "--typed-backend", "off", "--list-performance", "off",
                             fixture, "-o", output], env=env)
            warning(label, stderr)
            return output.with_suffix(".c").read_bytes()

        for name, fixture in FIXTURES.items():
            output = tmp / name
            source = output.with_suffix(".c")
            raw = generate(fixture, output, [], f"{name}/stock-link")
            has_adapters = name == "adapter"
            require((b"#define RZ_DESTINATION_HO_ADAPTERS 1" in raw) == has_adapters,
                    f"{name}: unexpected adapter marker in generated C")
            require((b"static bool rz_destination_is_adapter(" in raw) == has_adapters,
                    f"{name}: unexpected adapter predicate in generated C")
            report["fixtures"][name] = {
                "source": str(fixture.relative_to(ROOT)),
                "source_sha256": digest(fixture.read_bytes()),
                "generated_c_sha256": digest(raw),
                "adapter_metadata": has_adapters,
            }
            cache = {}

            def baseline(tool, dest, sched, ho):
                key = (tool, dest, sched, ho)
                if key not in cache:
                    cache[key] = inspect(compilers[tool], source,
                                         macro_flags(dest, sched, ho))
                return cache[key]

            # Include omitted arguments and all explicitly supported modes.
            # Destination=2 exercises nonzero semantics, not only ==1.
            for dest, sched, ho in itertools.product(
                    (None, 0, 1, 2), (None, 0, 1, 2, 3, 4), (None, 0, 1)):
                effective = ho if ho is not None else int(bool(dest) and sched == 4)
                active = bool(dest) and effective == 1 and has_adapters
                label = f"{name}/dest={dest}/sched={sched}/ho={ho}"
                flags = force_flags(dest, sched, ho)
                generated = generate(fixture, output, flags, label + "/native-link")
                require(raw == generated, f"{label}: policy changed generated C")
                # Generate and link the explicit reference with the same rizzoc.
                # Explicit input HO already equals its effective value.
                reference_generated = generate(fixture, output, macro_flags(
                    dest, sched, effective), label + "/explicit-native-link")
                require(raw == reference_generated,
                        f"{label}: explicit flag changed generated C")
                expected = {DEST: str(dest or 0), SCHED: str(sched or 0),
                            HO: str(effective)}
                if active:
                    expected[MARKER] = "1"
                case = {"fixture": name, "destination": dest, "scheduler": sched,
                        "ho": ho, "effective_ho": effective, "active": active,
                        "native_link": True, "explicit_native_link": True,
                        "generated_c_sha256": digest(generated), "tools": {}}
                for tool, cc in compilers.items():
                    pp, macros, warnings = inspect(cc, source, flags)
                    ref, ref_macros, ref_warnings = baseline(tool, dest, sched, effective)
                    require(pp == ref, f"{label}/{tool}: explicit preprocessing differs")
                    require(macros == ref_macros == expected,
                            (label, tool, macros, ref_macros, expected))
                    require((b"rz_advance_root_destination(" in pp) == active,
                            f"{label}/{tool}: unexpected root forwarding function")
                    require((b"rz_destination_is_adapter(" in pp) == active,
                            f"{label}/{tool}: unexpected adapter predicate")
                    for phase, observed, reference in zip(
                            ("preprocess", "macros"), warnings, ref_warnings):
                        require(observed == reference,
                                f"{label}/{tool}/{phase}: new diagnostics: {observed}")
                        warning(f"{label}/{tool}/{phase}/existing", observed)
                    # Inactive paths have no additional preprocessed runtime
                    # work relative to stock, with no HO flag or header at all.
                    if not active:
                        disabled, _, _ = baseline(tool, dest, sched, None)
                        require(pp == disabled, f"{label}/{tool}: disabled path differs")
                    case["tools"][tool] = {
                        "sha256": digest(pp), "macros": macros,
                        "matches_explicit": True,
                        "matches_stock_when_inactive": not active,
                    }
                report["cases"].append(case)

            # Actual Wasm links for default/disabled, auto-ready-blocks and
            # explicit scan enable. Both policy and explicit effective flags.
            if "wasm" in compilers:
                for dest, sched, ho in [(None, None, None), (1, 4, None),
                                         (1, 4, 0), (1, 0, 1)]:
                    effective = ho if ho is not None else int(bool(dest) and sched == 4)
                    for mode, flags in [
                        ("policy", force_flags(dest, sched, ho)),
                        ("explicit", macro_flags(dest, sched, effective)),
                    ]:
                        wasm_output = tmp / "fixture.js"
                        _, stderr = run([compilers["wasm"], *FLAGS, *flags,
                                         source, "-o", wasm_output, "-lm"])
                        require(wasm_output.with_suffix(".wasm").is_file(),
                                "emcc succeeded without producing Wasm")
                        warning(f"{name}/wasm-link/{dest}/{sched}/{ho}/{mode}", stderr)
                        report["wasm_links"].append({
                            "fixture": name, "destination": dest, "scheduler": sched,
                            "ho": ho, "mode": mode, "linked": True,
                        })
            print(f"{name}: passed all policy cases", flush=True)
    args.output.write_text(json.dumps(report, indent=2) + "\n")
    print(f"Passed {len(report['cases'])} cases on {', '.join(compilers)}; "
          f"{2 * len(report['cases'])} native policy/reference links, "
          f"{len(report['wasm_links'])} Wasm links, "
          f"{len(report['warnings'])} diagnostic records.")


if __name__ == "__main__":
    main()

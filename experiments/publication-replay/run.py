#!/usr/bin/env python3
"""Rebuild representative research workloads from the current checkout."""
import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
PROFILE = ROOT / "experiments/research-candidate/profile-run.sh"

# All four profiles have the same explicit HO setting. Raw scan is a
# different comparison, not the scheduler-only control.
MODES = {
    "scan-ho": ("scan", 0, 0, 0, 0),
    "ready-ho": ("ready", 4, 1, 2, 0),
    "dense-ready": ("dense", 4, 1, 2, 1),
    "dense-scan": ("dense", 0, 0, 0, 1),
}
CONTROL_CASES = {
    "map-sparse": ("reactive", "map", "32", "4064", "64"),
    "map-dense": ("reactive", "map", "1024", "0", "64"),
    "list-heavy": ("reactive", "heavy", "1024", "0", "64"),
    "mixed": ("reactive", "mixed", "64", "0", "64"),
    "list-unique": ("pure", "unique"),
    "list-shared": ("pure", "shared"),
}


def run(cmd, cwd=ROOT, env=None, **kwargs):
    cmd = list(map(str, cmd))
    print("+", " ".join(cmd), file=sys.stderr)
    return subprocess.run(cmd, cwd=cwd, env=env, check=True, **kwargs)


def save(path, data):
    with path.open("x") as stream:
        json.dump(data, stream, indent=2)
        stream.write("\n")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def profile_env(mode, baseline=False):
    profile, scheduler, defer, stable, dense = MODES[mode]
    env = os.environ.copy()
    # Do not inherit conflicting compiler and experiment settings.
    env.update({
        "RZ_HEAP_SCHEDULER": str(scheduler),
        "RZ_HEAP_DESTINATION": "1",
        "RZ_HEAP_DEFER_BLOCKS": str(defer),
        "RZ_HEAP_STABLE_TAIL": str(stable),
        "RZ_HEAP_CHANNEL_HEADS": "0",
        "RZ_HEAP_DESTINATION_HO": "1",
        "RZ_HEAP_DELAY_FUSION": str(dense),
        "RZ_HEAP_TAIL_REPLACEMENT": str(dense),
        "RIZZO_REUSE_MODE": "eager" if baseline else "hybrid",
        "RIZZO_PERCEUS": "off",
        "RIZZO_LIST_PERFORMANCE": "off" if baseline else "both",
        "RIZZO_TYPED_BACKEND": "off",
        "RIZZO_SCALAR_CONTINUATIONS": "int" if dense else "off",
    })
    for key in list(env):
        if key.startswith(("SHEET_", "RZ_CANDIDATE_")) or key in (
            "RIZZOC", "RIZZO_SCHEDULER", "EMCC_CFLAGS", "DUNE_BUILD_DIR"
        ):
            env.pop(key)
    return profile, env


def wrapped(mode, cmd, cwd=ROOT, baseline=False, extra=None, **kwargs):
    profile, env = profile_env(mode, baseline)
    env.update(extra or {})
    return run([PROFILE, profile, *cmd], cwd, env, **kwargs)


def summary(values):
    values = sorted(values)
    return {"median": statistics.median(values), "p95": values[math.ceil(0.95 * len(values)) - 1]}


def data(cmd, cwd=ROOT, env=None, stdin=None):
    return json.loads(run(cmd, cwd, env, stdin=stdin, stdout=subprocess.PIPE).stdout)


def verify_macros(mode, path, cwd, includes, flags=(), baseline=False, compiler="gcc"):
    output = wrapped(mode, [compiler, "-std=gnu11", "-dM", "-E", *includes, *flags, path],
                     cwd, baseline=baseline, stdout=subprocess.PIPE, text=True).stdout
    macros = dict(re.findall(r"^#define (\w+) (.+)$", output, re.M))
    _, env = profile_env(mode, baseline)
    expected = {key: value for key, value in env.items() if key.startswith("RZ_HEAP_")
                and key in {"RZ_HEAP_SCHEDULER", "RZ_HEAP_DESTINATION", "RZ_HEAP_DEFER_BLOCKS",
                            "RZ_HEAP_STABLE_TAIL", "RZ_HEAP_CHANNEL_HEADS", "RZ_HEAP_DESTINATION_HO",
                            "RZ_HEAP_DELAY_FUSION", "RZ_HEAP_TAIL_REPLACEMENT"}}
    for key, value in expected.items():
        if macros.get(key) != value:
            raise RuntimeError(f"{mode}: expected {key}={value}, got {macros.get(key)}")
    return {key: value for key, value in macros.items()
            if key in expected or key in ("RZ_DELAY_FUSION_METADATA", "RZ_TAIL_REPLACEMENT_METADATA")}


def build_compiler(out):
    # rizzoc locates the runtime and stdlib relative to its executable.
    toolchain = out / "toolchain"
    toolchain.mkdir()
    (toolchain / "src").symlink_to(ROOT / "src", target_is_directory=True)
    build = toolchain / "build"
    run(["opam", "exec", "--", "dune", "build", "--build-dir", build, "src/bin/main.exe"])
    return build / "default/src/bin/main.exe"


def build_sheet(out, compiler, mode, browser):
    folder = out / mode
    folder.mkdir()
    (folder / "src").symlink_to(ROOT / "src", target_is_directory=True)
    web = folder / "web"
    shutil.copytree(ROOT / "web", web, ignore=shutil.ignore_patterns(
        "node_modules", ".build", "generated", "dist", "test-results", "playwright-report"))
    if browser:
        (web / "node_modules").symlink_to(ROOT / "web/node_modules", target_is_directory=True)
    for script in ("sheet-replay.mjs", "sheet-browser.mjs"):
        shutil.copyfile(HERE / script, web / "bench" / script)
    extra = {"RIZZOC": str(compiler)}
    if browser:
        wrapped(mode, ["npm", "run", "build"], web, extra=extra)
    else:
        wrapped(mode, ["bash", "web/build-spreadsheet.sh"], folder, extra=extra)
    _, scheduler, defer, stable, dense = MODES[mode]
    save(folder / "mode.json", [scheduler, 1 | (defer << 1) | (stable << 2)])
    include = ["-I", "src/runtime", "-I", "web/.build", "-I", "web"]
    macros = {cc: verify_macros(mode, "web/spreadsheet-host.c", folder, include,
                               ["-DSHEET_SCHEDULER_BUILD"], compiler=cc)
              for cc in ("gcc", "emcc")}
    if dense:
        for cc, defines in macros.items():
            for key in ("RZ_DELAY_FUSION_METADATA", "RZ_TAIL_REPLACEMENT_METADATA"):
                if defines.get(key) != "1":
                    raise RuntimeError(f"{mode}/{cc}: missing {key}")
    save(folder / "macros.json", macros)
    binaries = {}
    for kind in ("production", "counted"):
        path = folder / kind
        flags = ["-DSHEET_SCHEDULER_BUILD"] + (["-DSHEET_INSTRUMENT"] if kind == "counted" else [])
        wrapped(mode, ["gcc", "-O2", "-std=gnu11", *include, *flags,
                       HERE / "sheet-native.c", "-o", path, "-lm"], folder)
        binaries[kind] = path
    artifacts = [*binaries.values(), *sorted((web / "src/generated").glob("spreadsheet.*")),
                 *sorted((web / "src/generated").glob("spreadsheet-counted.*")),
                 web / ".build/spreadsheet.c", web / ".build/spreadsheet-counted.c"]
    save(folder / "artifacts.json", {str(path.relative_to(folder)): sha(path) for path in artifacts})
    return binaries


def sheet(out, compiler, args):
    modes = list(MODES)
    binaries = {mode: build_sheet(out, compiler, mode, args.browser) for mode in modes}
    fixtures = out / "fixtures"
    fixtures.mkdir()
    run(["node", HERE / "sheet-fixtures.mjs", ROOT / "web", fixtures])
    save(out / "fixtures.json", {path.name: sha(path) for path in sorted(fixtures.glob("*.bin"))})
    native = {}
    for fixture in sorted(fixtures.glob("*.bin")):
        native[fixture.name] = {}
        for mode, kinds in binaries.items():
            native[fixture.name][mode] = {}
            for kind, path in kinds.items():
                with fixture.open("rb") as stream:
                    result = data([path, "verify"], stdin=stream)
                assert result["disposed"]
                assert [result["scheduler"], result["flags"]] == json.loads((out / mode / "mode.json").read_text())
                native[fixture.name][mode][kind] = result
    save(out / "native-verification.json", native)

    env = os.environ.copy()
    env.update({"SHEET_MODES": ",".join(["js", *modes]), "SHEET_VERIFICATION": str(out / "verification.json"),
                "SHEET_ROWS": "128,1280", "SHEET_SCENARIOS": "dense,sparse,switch,churn,diamond"})
    node_replay = out / modes[0] / "web/bench/sheet-replay.mjs"
    with (out / "verification.json").open("x") as stream:
        run(["node", node_replay, "verify-node"], env=env, stdout=stream)
    if args.browser:
        for mode in modes:
            with (out / mode / "browser-verification.json").open("x") as stream:
                run(["node", out / mode / "web/bench/sheet-replay.mjs", "verify-browser"], env=env, stdout=stream)
    if not args.measure:
        return
    # Two serial orders; retain distributions separately.
    for label, order in (("forward", modes), ("reverse", modes[::-1])):
        samples = {}
        for i, fixture in enumerate(sorted(fixtures.glob("*.bin"))):
            rotated = order[i % len(order):] + order[:i % len(order)]
            samples[fixture.name] = {"order": rotated, "results": {}}
            for mode in rotated:
                with fixture.open("rb") as stream:
                    result = data([binaries[mode]["production"], str(args.samples)], stdin=stream)
                assert result["disposed"]
                result["summaryMs"] = summary([sample["coreNs"] / 1e6 for sample in result["samples"]])
                samples[fixture.name]["results"][mode] = result
        save(out / f"native-{label}.json", samples)
        env["SHEET_MODES"] = ",".join(["js", *order] if label == "forward" else [*order, "js"])
        with (out / f"node-{label}.json").open("x") as stream:
            run(["node", node_replay, "time-node", args.samples, "0"], env=env, stdout=stream)
        if args.browser:
            for mode in order:
                with (out / mode / f"browser-{label}.json").open("x") as stream:
                    run(["node", out / mode / "web/bench/sheet-browser.mjs", "browser", args.samples, mode],
                        env=env, stdout=stream)


def controls(out, compiler, args):
    folder = out / "controls"
    folder.mkdir()
    # Keep the current checked scheduler fixture and exact historical pure/map
    # definitions. Replace the single entry to retain all callable host roots.
    source, n = re.subn(r"^fun entry _ = retain_scheduler_model \(.*\)$", "",
                        (ROOT / "src/test/scheduler_model.rizz").read_text(), flags=re.M)
    assert n == 1
    source += "\n" + (HERE / "reactive.rizz").read_text() + "\n" + (HERE / "pure.rizz").read_text()
    source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, eval_reverse)\n"
    model = folder / "model.rizz"
    model.write_text(source)
    # The compiler-policy control holds ready runtime switches constant.
    variants = [(mode, mode, False) for mode in MODES] + [("ready-eager-off", "ready-ho", True)]
    results = {case: {} for case in CONTROL_CASES}
    for name, mode, baseline in variants:
        target = folder / name
        target.mkdir()
        wrapped(mode, [compiler, "--overwrite-stdpath", ROOT / "src/stdlib",
                       model, "-o", target / "model"], baseline=baseline)
        include = ["-I", ROOT / "src/runtime", "-I", target]
        save(target / "macros.json", verify_macros(mode, target / "model.c", ROOT, include, baseline=baseline))
        for driver in ("reactive", "pure"):
            for phase in ("verify", "time") if args.measure else ("verify",):
                flags = ["-DREPLAY_VERIFY_ONLY"] if phase == "verify" else []
                wrapped(mode, ["gcc", "-std=gnu11", "-O2", *flags, *include,
                               HERE / f"{driver}.c", "-o", target / f"{driver}-{phase}", "-lm"], baseline=baseline)
        for case, (driver, *arguments) in CONTROL_CASES.items():
            checked = data([target / f"{driver}-verify", *arguments])
            reference = results[case].get("scan-ho")
            if reference is not None:
                assert checked["digest"] == reference["verify"]["digest"], (name, case)
            results[case][name] = {"verify": checked}
    if args.measure:
        # One verified finite replay per configuration per order. This is a
        # representative control, not the historical multi-rotation timing.
        for label, order in (("forward", variants), ("reverse", variants[::-1])):
            for case, (driver, *arguments) in CONTROL_CASES.items():
                for name, _, _ in order:
                    timed = data([folder / name / f"{driver}-time", *arguments])
                    assert timed["digest"] == results[case][name]["verify"]["digest"]
                    timed["summaryNs"] = summary(timed["call_ns" if driver == "pure" else "event_ns"])
                    results[case][name][label] = timed
    save(folder / "results.json", results)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="new output directory outside the repository")
    parser.add_argument("--section", choices=["all", "sheet", "controls"], default="all")
    parser.add_argument("--browser", action="store_true", help="also build and check the production grid")
    parser.add_argument("--measure", action="store_true", help="collect elapsed samples after verification")
    parser.add_argument("--samples", type=int, default=21, choices=range(1, 102), metavar="1..101")
    args = parser.parse_args()
    out = args.output.resolve()
    if out == ROOT or ROOT in out.parents or out.exists():
        parser.error("output must be a new directory outside the checkout")
    if args.browser and args.section == "controls":
        parser.error("--browser requires sheet or all")
    sheet_needed = args.section != "controls"
    required = ["opam", "gcc"] + (["node", os.environ.get("EMCC", "emcc")] if sheet_needed else [])
    if args.browser:
        required += ["npm"]
        if not (ROOT / "web/node_modules/.bin/vite").is_file():
            parser.error("first run npm --prefix web ci")
    for command in required:
        if not shutil.which(command):
            parser.error(f"required executable unavailable: {command}")
    out.mkdir()
    commands = [["opam", "--version"], ["opam", "exec", "--", "ocamlc", "-version"],
                ["opam", "exec", "--", "dune", "--version"], ["gcc", "--version"]]
    if sheet_needed:
        commands += [["node", "--version"], [os.environ.get("EMCC", "emcc"), "--version"]]
    files = run(["git", "ls-files", "-z", "--", "src", "web", "dune-project", "rizzoc.opam",
                 "experiments/research-candidate/profile-run.sh",
                 "experiments/research-candidate/profile-cc.sh", "experiments/ho-auto-policy/ho-auto.h"],
                stdout=subprocess.PIPE).stdout.decode().split("\0")
    save(out / "environment.json", {
        "revision": run(["git", "rev-parse", "HEAD"], stdout=subprocess.PIPE, text=True).stdout.strip(),
        "versions": {command[0] + " " + " ".join(command[1:]): run(command, stdout=subprocess.PIPE, text=True).stdout.strip()
                     for command in commands},
        "inputs": {name: sha(ROOT / name) for name in files if name and (ROOT / name).is_file()},
        "replay": {path.name: sha(path) for path in sorted(HERE.iterdir()) if path.is_file()},
        "modes": {mode: {k: v for k, v in profile_env(mode)[1].items()
                         if k.startswith(("RZ_HEAP_", "RIZZO_"))} for mode in MODES},
    })
    compiler = build_compiler(out)
    save(out / "compiler.json", {"path": str(compiler), "sha256": sha(compiler)})
    if sheet_needed:
        sheet(out, compiler, args)
    if args.section != "sheet":
        controls(out, compiler, args)
    print(f"Reports: {out}")


if __name__ == "__main__":
    main()

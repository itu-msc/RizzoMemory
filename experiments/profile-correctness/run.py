#!/usr/bin/env python3
"""Compare exact fixture semantics and teardown on pinned compiler/runtime variants."""
import argparse
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
CANDIDATE = HERE.parent / "research-candidate"
HO_HEADER = HERE.parent / "ho-auto-policy" / "ho-auto.h"
sys.path.insert(0, str(CANDIDATE))
import runner as candidate

PUBLISHED = "c299016"
CANDIDATE_PIN = "966f97f"
PIN_COMMITS = {
    PUBLISHED: "c29901622b79af3fc0fc033aefde8a5b49fd8168",
    CANDIDATE_PIN: "966f97f9eb490d6582877c2b299e084f88e9c874",
}
PREFIX = b"@resource "
RUNTIME_NAMES = ("SCHEDULER", "DESTINATION", "DEFER_BLOCKS", "STABLE_TAIL",
                 "CHANNEL_HEADS", "DESTINATION_HO")
CONFIG_NAMES = ("scheduler", "destination", "defer_blocks", "stable_tail",
                "channel_heads", "ho")
LEAN_READY = (4, 1, 1, 2, 0, 1)
LEAN = ("hybrid", "off", "both", "off")


def profile(runtime=LEAN_READY, compiler=LEAN, auto=True):
    # Auto HO matches the existing profile-run wrapper. Explicit switches override it.
    flags = [f"-DRZ_HEAP_{key}={value}"
             for key, value in zip(RUNTIME_NAMES, runtime)
             if key != "DESTINATION_HO" or not auto]
    flags += ["-include", str(HO_HEADER)]
    opts = [arg for key, value in zip(("reuse-mode", "perceus", "list-performance",
                                      "typed-backend"), compiler)
            for arg in ("--" + key, value)]
    return CANDIDATE_PIN, opts, flags, dict(zip(CONFIG_NAMES, runtime))


VARIANTS = {
    "published-scan": (PUBLISHED, [], [], {"scheduler": 0}),
    "published-ready": (PUBLISHED, [], ["-DRZ_HEAP_SCHEDULER=4"], {"scheduler": 4}),
    "candidate-default": (CANDIDATE_PIN, [], [], dict(zip(CONFIG_NAMES, (0, 0, 0, 0, 0, 0)))),
    "lean-ready": profile(),
    "ho0": profile((4, 1, 1, 2, 0, 0), auto=False),
    "destination0": profile((4, 0, 1, 2, 0, 0)),
    "list-off": profile(compiler=("hybrid", "off", "off", "off")),
    "transfer-only": profile(compiler=("hybrid", "off", "transfer", "off")),
    "callback-only": profile(compiler=("hybrid", "off", "callback", "off")),
    "eager": profile(compiler=("eager", "off", "both", "off")),
    "deferral-off": profile((4, 1, 0, 2, 0, 1)),
    "singleton-off": profile((4, 1, 1, 0, 0, 1)),
    "scan": profile((0, 1, 0, 0, 0, 0)),
    "delta": profile((3, 1, 0, 2, 0, 0)),
    "all-on": profile(compiler=("hybrid", "both-stores", "both", "int")),
}
DEFAULT_VARIANTS = [v for v in VARIANTS if v != "all-on"]
SANITIZE_VARIANTS = {"published-scan", "candidate-default", "lean-ready", "all-on"}


class CheckFailure(Exception):
    pass


def require(ok, message):
    if not ok:
        raise CheckFailure(message)


def decode(data):
    return data.decode("utf-8", errors="backslashreplace")


def split_stdout(stdout, counted):
    semantic = []
    resources = []
    for line in stdout.splitlines(keepends=True):
        if line.startswith(PREFIX):
            require(counted, "plain stdout contains a resource record")
            require(line.endswith(b"\n"), "unterminated resource record")
            resources.append(json.loads(line[len(PREFIX):]))
        else:
            semantic.append(line)
    return b"".join(semantic), resources


def check_resources(resources, config):
    require(len(resources) >= 2, "missing corpus_end resource records")
    released, final = resources[-2:]
    require(released["name"] == "released" and final["name"] == "teardown",
            "missing final release/teardown records")
    for snap in resources:
        require(snap["configuration"] == config, "unexpected runtime configuration")
    require(released["signals"] == final["signals"] == 0, "nonempty signal heap")
    require(released["live_edges"] == final["live_edges"] == 0, "nonzero live edges")
    require(released["edge_links"] == released["edge_unlinks"], "edge balance mismatch")
    if "live_wait_heads" in released:
        require(released["live_wait_heads"] == final["live_wait_heads"] == 0,
                "nonzero live wait heads")
    c = final["profile"]["counts"]
    require(c["live_requested_bytes"] == 0, "nonzero live requested bytes")
    require(c["malloc_calls"] == c["free_calls"], "allocation count mismatch")
    require(c["malloc_requested_bytes"] + c["realloc_new_bytes"] ==
            c["free_requested_bytes"] + c["realloc_old_bytes"], "requested byte balance mismatch")
    require(c["pap_alloc"] == c["pap_free"], "PAP allocation balance mismatch")


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archives", type=Path, required=True, help="directory with pinned, prebuilt archives")
    p.add_argument("--work", type=Path, required=True, help="new disposable build directory")
    p.add_argument("--output", type=Path, required=True, help="new JSON evidence file")
    p.add_argument("--fixtures", type=Path, default=HERE / "fixtures")
    p.add_argument("--case", action="append", help="fixture stem; repeat to select several")
    p.add_argument("--variant", action="append", choices=VARIANTS)
    p.add_argument("--target", action="append", choices=("native", "wasm", "sanitize"))
    p.add_argument("--all-on", action="store_true", help="include all-on alongside default variants")
    p.add_argument("--timeout", type=int, default=180, help="per command timeout, seconds")
    a = p.parse_args()
    archives, work, output = (x.resolve() for x in (a.archives, a.work, a.output))
    if work.exists() or output.exists():
        p.error("--work and --output must not exist")
    if not output.parent.is_dir():
        p.error("--output parent must exist")
    if a.timeout <= 0:
        p.error("--timeout must be positive")
    fixtures = a.fixtures.resolve()
    cases = list(dict.fromkeys(a.case or sorted(f.stem for f in fixtures.glob("*.rizz"))))
    if not cases:
        p.error("no fixtures selected")
    for case in cases:
        if not re.fullmatch(r"[A-Za-z0-9_-]+", case):
            p.error(f"invalid fixture name: {case}")
        for suffix in (".rizz", ".c", ".expected"):
            if not (fixtures / (case + suffix)).is_file():
                p.error(f"missing fixture file: {case}{suffix}")

    variants = list(dict.fromkeys(a.variant or DEFAULT_VARIANTS))
    if a.all_on and "all-on" not in variants:
        variants.append("all-on")
    targets = list(dict.fromkeys(a.target or ("native", "wasm", "sanitize")))
    work.mkdir(parents=True)
    env = {k: v for k, v in os.environ.items() if not k.startswith(("RIZZO_", "RZ_HEAP_"))}
    # Sanitizer execution must fail on the first diagnostic.
    sanitizer_env = {"ASAN_OPTIONS": "detect_leaks=1:halt_on_error=1",
                     "UBSAN_OPTIONS": "halt_on_error=1:print_stacktrace=1"}
    result = {
        "status": "running", "archives": str(archives), "work": str(work),
        "fixtures_dir": str(fixtures), "cases": cases, "variants": {}, "targets": targets,
        "inputs": {str(path): candidate.sha(path) for path in
                   (Path(__file__), HERE / "corpus.h", CANDIDATE / "runner.py",
                    CANDIDATE / "metrics.h", HO_HEADER)},
        "references": {}, "fixtures": {}, "generated": {}, "binaries": {},
        "commands": [], "rows": [], "skipped": [],
    }
    stage = "setup"

    def run(cmd, cwd=work, extra_env=None):
        cmd = list(map(str, cmd))
        record = {"stage": stage, "cwd": str(cwd), "argv": cmd}
        if extra_env:
            record["environment_overrides"] = extra_env
        result["commands"].append(record)
        try:
            proc = subprocess.run(cmd, cwd=cwd, env={**env, **(extra_env or {})},
                                  stdin=subprocess.DEVNULL, capture_output=True, timeout=a.timeout)
        except subprocess.TimeoutExpired as exc:
            record.update(timeout=True, stdout=decode(exc.stdout or b""),
                          stderr=decode(exc.stderr or b""))
            raise CheckFailure(f"{stage}: command timeout")
        except OSError as exc:
            record["error"] = str(exc)
            raise CheckFailure(f"{stage}: could not launch {cmd[0]}: {exc}")
        record.update(returncode=proc.returncode, stdout=decode(proc.stdout), stderr=decode(proc.stderr))
        require(proc.returncode == 0, f"{stage}: {Path(cmd[0]).name} exited {proc.returncode}")
        return proc.stdout

    try:
        source = work / "fixtures"
        source.mkdir()
        for case in cases:
            result["fixtures"][case] = {}
            for suffix in (".rizz", ".c", ".expected"):
                name = case + suffix
                shutil.copyfile(fixtures / name, source / name)
                result["fixtures"][case][name] = candidate.sha(source / name)
        shutil.copyfile(HERE / "corpus.h", work / "corpus.h")
        manifest = archives / "build-reference.json"
        if manifest.is_file():
            result["archive_manifest_sha256"] = candidate.sha(manifest)
        pins = dict.fromkeys(VARIANTS[v][0] for v in variants)
        for pin in pins:
            archive = archives / pin
            compiler = archive / "_build/default/src/bin/main.exe"
            runtime = archive / "src/runtime"
            require(compiler.is_file(), f"missing pinned compiler: {compiler}")
            require(runtime.is_dir(), f"missing pinned runtime: {runtime}")
            if pin == PUBLISHED and "published-ready" in variants:
                heap = (runtime / "heap.h").read_text()
                if "RZ_HEAP_SCHEDULER == 4" not in heap or not (runtime / "heap_blocks.h").is_file():
                    variants.remove("published-ready")
                    result["skipped"].append({"variant": "published-ready", "reason": "ready scheduler not available"})
            ref = work / pin
            ref.mkdir()
            shutil.copytree(runtime, ref / "runtime-plain")
            candidate.instrument_runtime(runtime, ref / "runtime-profile")
            reference = {"pin": PIN_COMMITS[pin], "compiler": str(compiler),
                         "compiler_sha256": candidate.sha(compiler), "runtime": candidate.hashes(runtime),
                         "stdlib": candidate.hashes(archive / "src/stdlib"),
                         "compiler_source": {d: candidate.hashes(archive / "src" / d) for d in ("bin", "lib")},
                         "profile_runtime": candidate.hashes(ref / "runtime-profile")}
            result["references"][pin] = reference
            if manifest.is_file():
                pinned = json.loads(manifest.read_text())["references"][pin]
                require(reference["compiler_sha256"] == pinned["compiler_sha256"],
                        f"{pin}: compiler hash differs from archive manifest")
                reference["pin"] = pinned["commit"]
        tools_by_target = {
            "native": shlex.split(os.getenv("CC", "cc")),
            "sanitize": shlex.split(os.getenv("CC", "cc")),
            "wasm": shlex.split(os.getenv("EMCC", "emcc")),
        }
        for cc in dict.fromkeys(tuple(tools_by_target[t]) for t in targets):
            run([*cc, "--version"])
        if "wasm" in targets:
            run(["node", "--version"])
        # Generate once per fixture and compiler policy. Runtime choices do not affect code generation.
        models = {}
        for v in variants:
            pin, opts, flags, config = VARIANTS[v]
            archive = archives / pin
            ref = work / pin
            result["variants"][v] = {"pin": pin, "compiler_flags": opts,
                                     "runtime_flags": flags, "configuration": config}
            for case in cases:
                key = (pin, tuple(opts), case)
                if key not in models:
                    stage = f"generate {case} {v}"
                    model = ref / "models" / v / case
                    model.mkdir(parents=True)
                    run([archive / "_build/default/src/bin/main.exe", *opts,
                         "--overwrite-stdpath", archive / "src/stdlib",
                         source / (case + ".rizz"), "-o", model / "model"], archive)
                    (model / "profile").mkdir()
                    meta = candidate.generated(model / "model.c", model / "profile/model.c")
                    result["generated"][str(model)] = {
                        **meta, "plain_sha256": candidate.sha(model / "model.c"),
                        "profile_sha256": candidate.sha(model / "profile/model.c"),
                        "compiler_output_sha256": candidate.sha(model / "model")}
                    models[key] = model
                model = models[key]
                expected = (source / (case + ".expected")).read_bytes()
                for target in targets:
                    if target == "sanitize" and not a.variant and v not in SANITIZE_VARIANTS:
                        result["skipped"].append({"target": target, "case": case, "variant": v,
                                                  "reason": "representative sanitizer matrix"})
                        continue
                    row = {"case": case, "variant": v, "target": target,
                           "generated": str(model), "runs": {}, "status": "running"}
                    result["rows"].append(row)
                    for counted in (False, True):
                        kind = "profile" if counted else "plain"
                        label = f"{case} {v} {target} {kind}"
                        binary = work / f"{target}-{v}-{case}-{kind}"
                        if target == "wasm":
                            binary = binary.with_suffix(".cjs")
                        mode_flags = ["-O2", "-std=gnu11"]
                        if target == "wasm":
                            mode_flags += ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sALLOW_MEMORY_GROWTH=1"]
                        if target == "sanitize":
                            mode_flags = ["-O1", "-std=gnu11", "-g", "-fno-omit-frame-pointer",
                                          "-fsanitize=address,undefined", "-fno-sanitize-recover=all", "-no-pie"]
                        stage = f"compile {label}"
                        run([*tools_by_target[target], *mode_flags, *flags,
                             *(["-DDP_PROFILE", "-DRZ_HEAP_STATS"] if counted else []),
                             "-I", ref / ("runtime-profile" if counted else "runtime-plain"),
                             "-I", model / "profile" if counted else model,
                             "-I", work, source / (case + ".c"), "-o", binary, "-lm"])
                        result["binaries"][str(binary)] = candidate.sha(binary)
                        if target == "wasm":
                            result["binaries"][str(binary.with_suffix(".wasm"))] = candidate.sha(binary.with_suffix(".wasm"))
                        stage = f"execute {label}"
                        stdout = run([*(["node"] if target == "wasm" else []), binary],
                                     extra_env=sanitizer_env if target == "sanitize" else None)
                        stage = f"check {label}"
                        semantic, resources = split_stdout(stdout, counted)
                        row["runs"][kind] = {"semantic_stdout": decode(semantic),
                                             "resources": resources, "binary": str(binary),
                                             "matches_expected": semantic == expected}
                        require(semantic == expected, f"{label}: semantic stdout differs from expected")
                        if counted:
                            check_resources(resources, config)
                            require(row["runs"]["plain"]["semantic_stdout"] == decode(semantic),
                                    f"{label}: instrumented and plain stdout differ")
                    row["status"] = "pass"
                    print(f"PASS {case} {v} {target}", flush=True)
        result["status"] = "pass"
        return 0
    except (CheckFailure, AssertionError, OSError, ValueError, KeyError) as exc:
        result["status"] = "failed"
        result["failure"] = {"stage": stage, "message": str(exc)}
        print(f"STOP {stage}: {exc}", file=sys.stderr)
        return 1
    finally:
        output.write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    sys.exit(main())

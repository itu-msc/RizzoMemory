#!/usr/bin/env python3
"""Run the real native entrypoint with finite console input and compare exact stdout."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess

HERE = Path(__file__).resolve().parent
WRAPPER = HERE.parent.parent / "research-candidate" / "profile-run.sh"
HO_HEADER = HERE.parent.parent / "ho-auto-policy" / "ho-auto.h"
PINS = {
    "c299016": "c29901622b79af3fc0fc033aefde8a5b49fd8168",
    "966f97f": "966f97f9eb490d6582877c2b299e084f88e9c874",
}

# profile, reuse, perceus, list, typed, additional runtime environment
VARIANTS = {
    "published": (None, (), {}),
    "candidate-default": (None, (), {}),
    "lean-ready": ("ready", ("hybrid", "off", "both", "off"), {}),
    "list-off": ("ready", ("hybrid", "off", "off", "off"), {}),
    "ho0": ("ready", ("hybrid", "off", "both", "off"), {"RZ_HEAP_DESTINATION_HO": "0"}),
    "eager": ("ready", ("eager", "off", "both", "off"), {}),
    "scan": ("scan", ("hybrid", "off", "both", "off"), {}),
    "delta": ("delta", ("hybrid", "off", "both", "off"), {}),
    "all-on": ("ready", ("hybrid", "both-stores", "both", "int"), {}),
}


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def oracle(input_bytes):
    # Calculate independently of the Rizzo compiler or its outputs.
    prefix = "north.south"
    items = "[north.south;east.west;]"

    def decorate(label, suffix):
        return f"{prefix}:{label}{suffix}{items}"

    rows = []
    for label in ["initial", *input_bytes.decode("ascii").splitlines()]:
        mapped = "[" + decorate(label, "?") + ";" + decorate("fixed", "?") + ";]"
        rows.append("|".join((label, prefix, items, f"7:{label}:9:{label}",
                              decorate("init", "!"), decorate(label, "!"), mapped)))
    return ("\n".join(rows) + "\n").encode("ascii")


def pin_reference(archive, manifest, pin):
    ref = manifest["references"][pin]
    compiler = archive / "_build/default/src/bin/main.exe"
    if ref["commit"] != PINS[pin] or sha(compiler) != ref["compiler_sha256"]:
        raise ValueError(f"{pin}: compiler identity differs from pinned manifest")
    result = {"commit": ref["commit"], "compiler": str(compiler),
              "compiler_sha256": sha(compiler)}
    for component in ("runtime", "stdlib"):
        files = {record["path"]: sha(archive / record["path"])
                 for record in ref[f"{component}_digest"]["files"]}
        for record in ref[f"{component}_digest"]["files"]:
            if files[record["path"]] != record["sha256"]:
                raise ValueError(f"{pin}: {record['path']} differs from pinned manifest")
        result[component] = files
    return result


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archives", type=Path, required=True)
    p.add_argument("--work", type=Path, required=True)
    p.add_argument("--output", type=Path, required=True)
    a = p.parse_args()
    archives, work, output = (path.resolve() for path in (a.archives, a.work, a.output))
    if work.exists() or output.exists():
        p.error("--work and --output must not exist")
    work.mkdir(parents=True)
    env = {k: v for k, v in os.environ.items()
           if not k.startswith(("RIZZO_", "RZ_HEAP_", "RZ_CANDIDATE_"))}
    source = HERE / "globals.rizz"
    stdin = HERE / "stdin.txt"
    expected = HERE / "stdout.expected"
    manifest_path = archives / "build-reference.json"
    result = {"status": "running", "archives": str(archives), "work": str(work),
              "inputs": {}, "references": {}, "rows": [],
              "environment": "RIZZO_*, RZ_HEAP_*, RZ_CANDIDATE_* removed from inherited environment"}
    paths = (Path(__file__), source, stdin, expected, WRAPPER,
             WRAPPER.with_name("profile-cc.sh"), HO_HEADER, manifest_path)
    try:
        result["inputs"] = {str(path): sha(path) for path in paths}
        input_bytes, expected_bytes = stdin.read_bytes(), expected.read_bytes()
        if oracle(input_bytes) != expected_bytes:
            raise ValueError("stored expected stdout differs from independent oracle")
        manifest = json.loads(manifest_path.read_text())
        for pin in PINS:
            result["references"][pin] = pin_reference(archives / pin, manifest, pin)
        gcc = shutil.which("gcc", path=env.get("PATH"))
        if not gcc:
            raise ValueError("gcc not found")
        result["gcc"] = {"path": gcc, "sha256": sha(Path(gcc)),
                         "version": subprocess.check_output([gcc, "--version"], env=env, text=True)}
        for name, (profile, options, overrides) in VARIANTS.items():
            pin = "c299016" if name == "published" else "966f97f"
            archive = archives / pin
            binary = work / name
            flags = [arg for k, v in zip(("reuse-mode", "perceus", "list-performance",
                                          "typed-backend"), options) for arg in ("--" + k, v)]
            cmd = [archive / "_build/default/src/bin/main.exe", *flags,
                   "--overwrite-stdpath", archive / "src/stdlib", source, "-o", binary]
            if profile:
                cmd = [WRAPPER, profile, *cmd]
            row = {"variant": name, "pin": pin, "status": "running", "commands": []}
            result["rows"].append(row)

            def run(argv, cwd, extra_env=None, input_data=None):
                argv = list(map(str, argv))
                record = {"argv": argv, "cwd": str(cwd), "environment_overrides": extra_env or {},
                          "stdin": str(stdin) if input_data is not None else "EOF"}
                row["commands"].append(record)
                proc = subprocess.run(argv, cwd=cwd, env={**env, **(extra_env or {})},
                                      input=input_data if input_data is not None else b"",
                                      capture_output=True, timeout=120)
                record.update(returncode=proc.returncode,
                              stdout=proc.stdout.decode("utf-8", errors="backslashreplace"),
                              stderr=proc.stderr.decode("utf-8", errors="backslashreplace"))
                return proc

            compiled = run(cmd, archive, overrides)
            if compiled.returncode != 0:
                row["status"] = "compile-failed"
            else:
                row["generated_c_sha256"] = sha(binary.with_suffix(".c"))
                row["binary_sha256"] = sha(binary)
                proc = run([binary], work, input_data=input_bytes)
                row["stdout_sha256"] = hashlib.sha256(proc.stdout).hexdigest()
                row["matches_expected"] = proc.stdout == expected_bytes
                row["status"] = ("pass" if proc.returncode == 0 and not proc.stderr
                                 and row["matches_expected"] else "execution-mismatch")
            print(f"{row['status']}: {name}", flush=True)
            if row["status"] != "pass":
                result["status"] = "failed"
                return 1
        result["status"] = "pass"
        return 0
    except (OSError, ValueError, KeyError, subprocess.SubprocessError) as exc:
        result.update(status="failed", error=str(exc))
        print(f"STOP: {exc}", flush=True)
        return 1
    finally:
        output.write_text(json.dumps(result, indent=2) + "\n")


if __name__ == "__main__":
    raise SystemExit(main())

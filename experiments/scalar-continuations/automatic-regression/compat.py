#!/usr/bin/env python3
"""Check compiler output identity, valid flag precedence and typed evidence."""
import argparse
import gzip
import itertools
import json
import os
import re
from pathlib import Path
import shutil
import subprocess
import tempfile
import run

OLD_PIN = "5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b"


def canonical_body(source, name):
    # Adding clones can renumber interned literals. Compare their actual values.
    literals = dict(re.findall(r'(?m)^static char\* (rz_string_lit\d+) = (.*);$', source))
    return re.sub(r"\brz_string_lit\d+\b", lambda m: literals[m[0]], run.body(source, name))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, required=True)
    p.add_argument("--old-compiler", type=Path, required=True)
    p.add_argument("--evidence", type=Path, required=True)
    args = p.parse_args()
    evidence = args.evidence.resolve()
    assert evidence.is_dir()
    assert run.digest(args.compiler) == run.PIN
    assert run.digest(args.old_compiler) == OLD_PIN
    report = {"compiler_sha256": run.PIN, "old_compiler_sha256": OLD_PIN,
              "runner_sha256": run.digest(Path(__file__)), "commands": [],
              "comparisons": [], "precedence": [], "sources": {}}
    clean = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_")}
    try:
        with tempfile.TemporaryDirectory(prefix="rizzo-scalar-compat-") as directory:
            tmp = Path(directory)
            archive_cmd = ["git", "archive", run.REV, "src/runtime", "src/stdlib",
                           "web/spreadsheet.rizz", "examples", "experiments/perceus/regression.rizz"]
            archive = subprocess.check_output(archive_cmd, cwd=run.ROOT)
            report["archive"] = {"argv": archive_cmd, "sha256": run.sha(archive)}
            subprocess.run(["tar", "-x", "-C", tmp], input=archive, check=True)
            fixtures = [tmp / name for name in ("web/spreadsheet.rizz", "examples/simple.rizz",
                        "examples/reuse.rizz", "experiments/perceus/regression.rizz")]
            fixture = tmp / "model.rizz"
            shutil.copy2(run.ORIGINAL / "model.rizz", fixture)
            fixtures.append(fixture)
            report["sources"] = {str(f.relative_to(tmp)): run.digest(f) for f in fixtures}
            pins = {}
            for label, exe in (("old", args.old_compiler), ("new", args.compiler)):
                pin = tmp / "_build/default/src/bin" / (label + ".exe")
                pin.parent.mkdir(parents=True, exist_ok=True)
                shutil.copy2(exe, pin)
                pins[label] = pin

            def compile_c(label, path, flags, extra_env=None, dump=None):
                out = tmp / "out"
                argv = [str(pins[label]), "--overwrite-stdpath", str(tmp / "src/stdlib"),
                        "--list-performance", "both", *flags]
                if dump:
                    argv += [dump]
                argv += [str(path), "-o", str(out)]
                proc = subprocess.run(argv, cwd=run.ROOT, env=clean | (extra_env or {}),
                                      capture_output=True, text=True)
                report["commands"].append(dict(argv=argv, cwd=str(run.ROOT),
                    rizzo_env=extra_env or {}, exit=proc.returncode,
                    stdout=proc.stdout, stderr=proc.stderr))
                assert proc.returncode == 0 and not proc.stderr, (argv, proc.stdout, proc.stderr)
                return out.with_suffix(".c").read_bytes(), proc.stdout

            for path in fixtures:
                combinations = itertools.product(("eager", "drop-guided", "hybrid", "disabled"),
                    ("off", "drop", "immediate", "both", "drop-stores", "both-stores"), ("off", "int")) \
                    if path == fixture else itertools.product(("hybrid",), ("off",), ("off", "int"))
                for reuse, perceus, typed in combinations:
                    flags = ["--reuse-mode", reuse, "--perceus", perceus, "--typed-backend", typed]
                    old, _ = compile_c("old", path, flags)
                    new, _ = compile_c("new", path, flags + ["--scalar-continuations", "off"])
                    entry = dict(source=str(path.relative_to(tmp)), reuse=reuse, perceus=perceus, typed=typed,
                                 old_sha256=run.sha(old), new_sha256=run.sha(new), identical=old == new)
                    report["comparisons"].append(entry)
                    assert old == new, entry
            print(f"PASS {len(report['comparisons'])} old/new byte-identical C comparisons", flush=True)
            for typed in ("off", "int"):
                flags = ["--reuse-mode", "hybrid", "--perceus", "off", "--typed-backend", typed]
                baseline = {}
                for mode in ("off", "int"):
                    c, _ = compile_c("new", fixture, flags + ["--scalar-continuations", mode])
                    baseline[mode] = c
                    assert run.shapes(c.decode(), mode, typed)
                assert baseline["off"] != baseline["int"]
                for cli, env in itertools.product((None, "off", "int"), repeat=2):
                    mode = cli or env or "off"
                    c, _ = compile_c("new", fixture,
                        flags + (["--scalar-continuations", cli] if cli else []),
                        {"RIZZO_SCALAR_CONTINUATIONS": env} if env else {})
                    entry = dict(typed=typed, cli=cli, env=env, expected_mode=mode,
                                 sha256=run.sha(c), identical=c == baseline[mode])
                    report["precedence"].append(entry)
                    assert c == baseline[mode], entry
                for name in ("rizz_map", "rizz_sc_setup", "rizz_sc_apply", "rizz_sc_label", "rizz_sc_effect"):
                    assert canonical_body(baseline["off"].decode(), name) == canonical_body(baseline["int"].decode(), name), name
                    report.setdefault("unchanged_bodies", []).append(dict(typed=typed, function=name))
            print(f"PASS {len(report['precedence'])} valid flag precedence cases and unchanged generic bodies", flush=True)
            flags = ["--reuse-mode", "hybrid", "--perceus", "off", "--typed-backend", "off",
                     "--scalar-continuations", "int"]
            _, typed_dump = compile_c("new", fixture, flags, dump="--print-ast:typed")
            _, rc_dump = compile_c("new", fixture, flags, dump="--print-ast:rc")
            for name, dump in (("typed", typed_dump), ("rc", rc_dump)):
                (evidence / f"{name}.txt.gz").write_bytes(gzip.compress(dump.encode(), mtime=0))
            assert "map_SCALAR_CONTINUATION" in rc_dump
            report["status"] = "PASS"
    finally:
        (evidence / "compat.json.gz").write_bytes(gzip.compress(json.dumps(report, indent=2).encode(), mtime=0))


if __name__ == "__main__":
    main()

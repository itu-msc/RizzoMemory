#!/usr/bin/env python3
"""Check complete suite results and actual forwarded flags without rerunning tests."""
import re
import shlex
import sys
import tarfile
from pathlib import Path

here = Path(__file__).resolve().parent
out = Path(sys.argv[1]) if len(sys.argv) > 1 else here / "run"
previous = here.parent / "native-verification"
expected_suite = (here / "suite-ids.txt").read_text().splitlines()

for profile in ("ready", "dense"):
    def read(suffix):
        return (out / f"{profile}.{suffix}").read_text()

    for stage in ("build", "preflight", "tests"):
        assert read(f"{stage}.exit").strip() == "0", (profile, stage)
    suite = read("tests.log")
    cases = re.findall(r"^  \[OK\].*$", suite, re.M)
    assert cases == expected_suite and len(cases) == 194, profile
    assert re.search(r"^Test Successful in .*\. 194 tests run\.$", suite, re.M)
    assert not re.search(r"^  \[(?:FAIL|SKIP)\]", suite, re.M)
    with tarfile.open(out / f"{profile}.alcotest.tar.gz") as archive:
        outputs = [f for f in archive.getmembers() if f.isfile() and f.name.endswith(".output")]
    assert len(outputs) == 194, profile
    assert read("inputs.sha256") == (previous / "07cd286.inputs.sha256").read_text()

    opt = "1" if profile == "dense" else "0"
    scalar = "int" if profile == "dense" else "off"
    env = dict(s.split("=", 1) for s in read("env").splitlines() if "=" in s)
    frontend = {
        "RIZZO_REUSE_MODE": "hybrid",
        "RIZZO_PERCEUS": "off",
        "RIZZO_LIST_PERFORMANCE": "both",
        "RIZZO_TYPED_BACKEND": "off",
        "RIZZO_SCALAR_CONTINUATIONS": scalar,
    }
    switches = {
        "RZ_HEAP_SCHEDULER": "4",
        "RZ_HEAP_DESTINATION": "1",
        "RZ_HEAP_DEFER_BLOCKS": "1",
        "RZ_HEAP_STABLE_TAIL": "2",
        "RZ_HEAP_CHANNEL_HEADS": "0",
        "RZ_HEAP_DELAY_FUSION": opt,
        "RZ_HEAP_TAIL_REPLACEMENT": opt,
    }
    for key, value in (frontend | switches).items():
        assert env.get(key) == value, (profile, key, env.get(key))
    assert "RZ_HEAP_DESTINATION_HO" not in env, profile
    macro_set = set(read("gcc.macros").splitlines())
    assert macro_set == {f"#define {k} {v}" for k, v in (switches | {"RZ_HEAP_DESTINATION_HO": "1"}).items()}
    assert env["wrapper target"] == f'{env["cwd"]}/experiments/research-candidate/profile-cc.sh'
    commands = [shlex.split(line) for line in read("gcc.log").splitlines()]
    expected_prefix = [
        env["PROFILE_SUITE_REAL_GCC"], "-include", env["RZ_CANDIDATE_HO_HEADER"],
        *[f"-D{k}={v}" for k, v in switches.items()],
    ]
    assert all(cmd[:len(expected_prefix)] == expected_prefix for cmd in commands), profile
    assert commands[0][len(expected_prefix):] == ["-dM", "-E", "-x", "c", "/dev/null"]
    assert len(commands) == 31, profile
    assert all(any(arg.endswith(".c") for arg in cmd) and "-o" in cmd for cmd in commands[1:])
    assert all(not any(arg.startswith("-DRZ_HEAP_") for arg in cmd[len(expected_prefix):]) for cmd in commands)
    print(f"{profile}: 194/194 OK, 194 per-case outputs, 30 GCC test compiles + 1 macro probe, wrapper environment and all forwarded flags verified")
    print(f"{profile}: source hashes match prior pinned integrated 07cd286; HO macro resolves to 1")
assert (out / "ready.profile-inputs.sha256").read_text() == (out / "dense.profile-inputs.sha256").read_text()
print("Both suite identities match the prior complete 194-case suite. Windows-only test is a Linux no-op, not Windows validation.")

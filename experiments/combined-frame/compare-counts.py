#!/usr/bin/env python3
"""Verify count evidence across targets and sanitized builds."""
import gzip
import hashlib
import json
import subprocess
import sys
from pathlib import Path


def load(path):
    p = Path(path)
    with (gzip.open(p, "rt") if p.suffix == ".gz" else p.open()) as f:
        j = json.load(f)
    assert not j["status"], (p, j["status"])
    sources = {**j["inputs"], **j["support_sha256"],
               "experiments/combined-frame/app-driver.c": j["driver_sha256"],
               "experiments/combined-frame/bench.py": j["profiler_sha256"]}
    sources.update({f"src/runtime/{name}": h for name, h in j["runtime_sha256"].items()})
    for name, h in sources.items():
        assert hashlib.sha256(subprocess.check_output(["git", "show", j["revision"] + ":" + name])).hexdigest() == h, (p, name)
    return j


native, wasm, sanitized = map(load, sys.argv[1:])
for other in (wasm, sanitized):
    assert native["combined_source_sha256"] == other["combined_source_sha256"]
    for reuse, generated in other["generated"].items():
        assert generated["sha256"] == native["generated"][reuse]["sha256"]
    n = 0
    for case, modes in other["cases"].items():
        for mode, rec in modes.items():
            a = native["cases"][case][mode]["profile"]
            b = rec["profile"]
            assert a["digest"] == b["digest"] and a["configuration"] == b["configuration"]
            if other is sanitized:
                assert a["event_delta"] == b["event_delta"] and a["scheduler_delta"] == b["scheduler_delta"], (case, mode)
            else:
                for key in ("malloc_calls", "pointer_inc", "pointer_dec", "stage_results", "advances"):
                    assert a["event_delta"][key] == b["event_delta"][key], (case, mode, key)
                assert a["scheduler_delta"]["block_moves"] == b["scheduler_delta"]["block_moves"]
            n += 1
    print(f"{n} {'native/sanitized' if other is sanitized else 'native/Wasm'} comparable case/variant pairs passed")

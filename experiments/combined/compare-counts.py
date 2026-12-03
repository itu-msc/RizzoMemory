#!/usr/bin/env python3
"""Compare native, sanitized native and Wasm counted results, excluding target-specific bytes."""
import gzip
import hashlib
import json
from pathlib import Path
import subprocess
import sys


def load(path):
    path = Path(path)
    with (gzip.open(path, "rt") if path.suffix == ".gz" else path.open()) as f:
        result = json.load(f)
    for name, expected in result["profiler_sha256"].items():
        content = subprocess.check_output([
            "git", "show", f"{result['git_head']}:experiments/destination-passing/{name}"
        ])
        assert hashlib.sha256(content).hexdigest() == expected, (path, name)
    return result


native, sanitized, wasm = map(load, sys.argv[1:])
assert native["mode_flags"] == sanitized["mode_flags"]
assert native["cases"].keys() == sanitized["cases"].keys() == wasm["cases"].keys()
assert native["generated_sha256"] == sanitized["generated_sha256"] == wasm["generated_sha256"]
native_pairs = wasm_pairs = 0
for case, modes in native["cases"].items():
    for mode, record in modes.items():
        a = record["profile"]
        b = sanitized["cases"][case][mode]["profile"]
        assert a["digest"] == b["digest"], (case, mode)
        assert a["configuration"] == b["configuration"]
        assert a["event_delta"] == b["event_delta"], (case, mode)
        assert a["scheduler_delta"] == b["scheduler_delta"], (case, mode)
        native_pairs += 1
        if mode in wasm["mode_flags"]:
            c = wasm["cases"][case][mode]["profile"]
            assert a["configuration"] == c["configuration"]
            assert a["digest"] == c["digest"]
            for key in ("stage_results", "advances", "signal_fresh"):
                assert a["event_delta"][key] == c["event_delta"][key]
            assert a["scheduler_delta"]["block_moves"] == c["scheduler_delta"]["block_moves"]
            for key, allocation in a["event_delta"]["allocations"].items():
                assert allocation["alloc"] == c["event_delta"]["allocations"][key]["alloc"]
            wasm_pairs += 1
print(f"{native_pairs} native/sanitized pairs match all event counters.")
print(f"{wasm_pairs} native/Wasm pairs match digests, configuration, stage hits, moves and allocation call counts.")

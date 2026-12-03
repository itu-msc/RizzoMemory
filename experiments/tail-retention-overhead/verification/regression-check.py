#!/usr/bin/env python3
"""Compare each row to the historical independent oracle and report the active B rows."""
import gzip
import hashlib
import importlib.util
import json
from pathlib import Path
import sys
sys.dont_write_bytecode = True
here = Path(__file__).resolve().parent
prior = here.parents[1] / "tail-replacement/regression/evidence"
new = Path(sys.argv[1]) if len(sys.argv) > 1 else here / "regression-evidence"
scratch = Path("/tmp/rizzo-tail-overhead.agnsXw")
load = lambda p: json.loads(gzip.decompress((p / "report.json.gz").read_bytes()))
old, report = load(prior), load(new)
assert old["status"] == report["status"] == "PASS"
for k in ("compiler_sha256", "heap_sha256", "oracle_sha256", "input_hashes", "test_hashes", "environment", "toolchain"):
    assert report[k] == old[k], k
assert (prior / "oracle.txt").read_bytes() == (new / "oracle.txt").read_bytes()
assert len(report["commands"]) == len(old["commands"]) == 133
assert all(c["exit"] == 0 and not c["stderr"] for c in report["commands"])
assert len(report["rows"]) == len(old["rows"]) == 64
for a, b in zip(old["rows"], report["rows"]):
    assert {k:v for k,v in a.items() if k != "artifacts"} == {k:v for k,v in b.items() if k != "artifacts"}
assert report["patched_heap_sha256"] == hashlib.sha256((scratch / "ready-f1-b/src/runtime/heap.h").read_bytes()).hexdigest()
for v, p in zip(report["source_variants"], old["source_variants"]):
    assert v["generated_sha256"] == p["generated_sha256"]
    assert list(v["replacement_mappings"].items()) == [tuple(pair) for pair in p["replacement_mappings"]]
# Confirm the generic generator emits the byte-identical workbook B table.
spec = importlib.util.spec_from_file_location("regression_b", here / "regression.py")
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)
workbook = scratch / "ready-f1-t1/web/.build/spreadsheet.c"
patched, _, _ = module.combined(workbook.read_text())
assert patched.encode() == (scratch / "ready-f1-b/web/.build/spreadsheet.c").read_bytes()
active = [r for r in report["rows"] if r["mode"] == "int" and r["destination"] and r["fusion"] and r["tail"]]
assert len(active) == 4 and all(r["replacement_hits"] == 38 for r in active)
enabled = [r for r in report["rows"] if r["replacement_hits"]]
assert len(enabled) == 8 and sum(r["replacement_hits"] for r in enabled) == 304
print("PASS 64 row-by-row comparisons; 32 native ASan/UBSan/leak, 32 Node Wasm; 4 B-active rows, 38 hits each; 8 tail-enabled rows, 304 hits total; 56 zero-hit rows; 133 clean commands.")
print("The generic combined generator reproduces the feasibility workbook B generated C byte for byte.")

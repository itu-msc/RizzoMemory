#!/usr/bin/env python3
"""Recheck semantic and logical resource records from the finite corpus."""
import argparse
import gzip
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
p = argparse.ArgumentParser(description=__doc__)
p.add_argument("evidence", type=Path, nargs="?", default=HERE/"results/full-results.json.gz")
a = p.parse_args()
with gzip.open(a.evidence, "rt") as f:
    data = json.load(f)
assert data["status"] == "pass"
rows = {(r["target"], r["case"], r["variant"]): r for r in data["rows"]}
cases = ("output_basic", "output_composed", "output_ho", "pure-int",
         "pure-string", "pure-structures", "reactive-history", "reactive-switch")
variants = ("published-scan", "published-ready", "candidate-default", "lean-ready",
            "ho0", "destination0", "list-off", "transfer-only", "callback-only",
            "eager", "deferral-off", "singleton-off", "scan", "delta", "all-on")
sanitizers = ("published-scan", "candidate-default", "lean-ready", "all-on")
expected_rows = {(target, case, variant)
                 for target in ("native", "wasm") for case in cases for variant in variants}
expected_rows |= {("sanitize", case, variant) for case in cases for variant in sanitizers}
if len(rows) != len(data["rows"]):
    p.error("duplicate matrix rows")
if set(rows) != expected_rows:
    p.error(f"incomplete or extra matrix rows: missing={sorted(expected_rows - set(rows))}, "
            f"extra={sorted(set(rows) - expected_rows)}")
if (sorted(data["cases"]) != sorted(cases) or set(data["variants"]) != set(variants) or
        sorted(data["targets"]) != ["native", "sanitize", "wasm"]):
    p.error("matrix metadata does not match the full corpus")
for (_, case, _), row in rows.items():
    expected = (HERE/"fixtures"/(case+".expected")).read_text()
    assert row["status"] == "pass"
    assert set(row["runs"]) == {"plain", "profile"}
    assert all(run["semantic_stdout"] == expected and run["matches_expected"] for run in row["runs"].values())
    for snap in row["runs"]["profile"]["resources"]:
        c = snap["profile"]["counts"]
        assert c["rc_mutations"] == c["pointer_inc"] + c["pointer_dec"] + c["parent_zero_writes"]
    released, final = row["runs"]["profile"]["resources"][-2:]
    c = final["profile"]["counts"]
    assert released["signals"] == final["signals"] == released["live_edges"] == final["live_edges"] == 0
    assert released["edge_links"] == released["edge_unlinks"]
    assert c["live_requested_bytes"] == 0 and c["malloc_calls"] == c["free_calls"] and c["pap_alloc"] == c["pap_free"]
    assert c["malloc_requested_bytes"] + c["realloc_new_bytes"] == c["free_requested_bytes"] + c["realloc_old_bytes"]
logical = ("malloc_calls", "free_calls", "realloc_calls", "rc_mutations", "pap_alloc", "pap_free",
           "pointer_inc", "pointer_dec", "box_inc_calls", "box_dec_calls", "parent_zero_writes",
           "direct_shared_dec", "pap_inc", "pap_dec", "advances",
           "callback1_hits", "callback1_fallbacks", "callback2_hits", "callback2_fallbacks", "ho_forward")
compared = 0
for (target, case, variant), row in rows.items():
    if target != "native":
        continue
    native = row["runs"]["profile"]["resources"]
    wasm = rows["wasm", case, variant]["runs"]["profile"]["resources"]
    assert len(native) == len(wasm)
    for x, y in zip(native, wasm):
        assert x["name"] == y["name"] and x["configuration"] == y["configuration"]
        assert x["signals"] == y["signals"] and x["live_edges"] == y["live_edges"]
        assert all(x["profile"]["counts"][k] == y["profile"]["counts"][k] for k in logical), (case, variant)
    compared += 1
def final(target,case,variant):
    return rows[target,case,variant]["runs"]["profile"]["resources"][-1]["profile"]["counts"]
for case in data["cases"]:
    assert final("native",case,"published-scan") == final("native",case,"candidate-default"), case
print(f"{len(rows)} rows match independent output and resource balance; {compared} native/Wasm logical counter pairs match at every checkpoint.")
print("Published-scan and candidate-default complete native count records agree for every fixture.")
print("Full-run native totals (8 independent fixtures; no timing):")
print("variant,malloc_calls,rc_mutations,pap_alloc,ho_forward,callback1_hits,callback2_hits")
for variant in data["variants"]:
    keys = ("malloc_calls","rc_mutations","pap_alloc","ho_forward","callback1_hits","callback2_hits")
    print(variant+","+",".join(str(sum(final("native",case,variant)[k] for case in data["cases"])) for k in keys))

#!/usr/bin/env python3
"""Check expected HO activity and extract comparable requested-storage counts."""
import json
from pathlib import Path

HERE = Path(__file__).resolve().parent
data = json.loads((HERE/"verification.json").read_text())["rows"]
manifest = json.loads((HERE/"manifest.json").read_text())
result = {}
for label, row in data.items():
    c,v,p,mode = label.split("/")
    if mode != "counted":
        continue
    event = row["events"]
    current = event["profile"]["counts"]
    setup = row.get("setup", {}).get("profile", {}).get("counts", {})
    expected_ho = {"list-small":4096,"list-quarter":32768,"mixed-half":16384}.get(c,0)
    expected_ho *= row["configuration"]["ho"]
    actual = current["ho_hits"] - setup.get("ho_hits",0)
    assert actual == expected_ho, (label,actual,expected_ho)
    assert current["ho_forward"] - setup.get("ho_forward",0) == expected_ho, label
    assert current["peak_requested_bytes"] >= current["live_requested_bytes"], label
    assert row["teardown"]["profile"]["counts"]["live_requested_bytes"] == 0, label
    group = "app" if c in ("list-heavy","web-frp") else "scheduler" if c=="churn" else "ho"
    files = manifest["binaries"]
    binary = f"{p}/{v}-{group}-plain"
    size = files[binary]["bytes"] if p=="native" else files[binary+".wasm"]["bytes"]
    row_out = dict(
        malloc_calls=current["malloc_calls"]-setup.get("malloc_calls",0),
        realloc_calls=current["realloc_calls"]-setup.get("realloc_calls",0),
        requested_bytes=current["malloc_requested_bytes"]-setup.get("malloc_requested_bytes",0) +
                        current["realloc_new_bytes"]-setup.get("realloc_new_bytes",0),
        peak_requested_bytes=current["peak_requested_bytes"],
        index_peak_bytes=event["index_peak_bytes"],
        index_bytes_at_snapshot=event["index_bytes"],
        index_peak_live_bytes=event["index_peak_live_bytes"],
        index_peak_reserved_bytes=event["index_peak_reserved_bytes"],
        advances=current["advances"]-setup.get("advances",0),
        destination_hits=event["destination_hits"]-row.get("setup",{}).get("destination_hits",0),
        ho_hits=actual,
        production_binary_bytes=size,
    )
    if p=="wasm":
        row_out["production_node_js_bytes"]=files[binary+".js"]["bytes"]
    result[f"{p}/{c}/{v}"]=row_out
(HERE/"summary.json").write_text(json.dumps(result,indent=2,sort_keys=True)+"\n")
print("PASS",len(result),"counted rows with exact HO hits and zero requested storage at teardown")

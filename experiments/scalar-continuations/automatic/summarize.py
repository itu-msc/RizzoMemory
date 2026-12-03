#!/usr/bin/env python3
"""Check, normalize and retain the full same-typed original/automatic differential."""
import hashlib
import json
from pathlib import Path
import sys

root = Path(sys.argv[1]).resolve()
modes = ["original-off", "original-int", "automatic-off", "automatic-int"]
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
result = {}
for fusion, scratch in [(1, root), (0, root / "no-fusion")]:
    section = result[str(fusion)] = {}
    verification = json.loads((scratch / "node-verification.json").read_text())
    for phase, modes_report in verification.items():
        for mode, report in modes_report.items():
            assert (report["events"], report["lifetimes"], report["sha256"]) == (
                970, 20, "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e")
            if mode != "js":
                artifact = "spreadsheet" if phase == "production" else "spreadsheet-counted"
                assert report["artifact"] == sha(scratch / mode / f"web/src/generated/{artifact}.wasm")
                if phase == "counted":
                    assert report["counts"] == modes_report["original-off"]["counts"]
    native = json.loads((scratch / "native-verification.json").read_text())
    assert len(native["cases"]) == 10 and set(native["builds"]) == set(modes)
    assert all(v["disposed"] for c in native["cases"]
               for pair in c["results"].values() for v in pair.values())
    for mode in modes:
        for kind, digest in native["builds"][mode]["binaries"].items():
            assert digest == sha(scratch / "native" / mode / kind)
    for target in ["native", "wasm"]:
        section[target] = {}
        for typed in ["off", "int"]:
            original, automatic = [json.loads((scratch / f"profile-{source}-{typed}" /
                                           f"{target}-counts.json").read_text())
                               for source in ["original", "automatic"]]
            def records(profile):
                meta = profile["metadata"]
                cases = profile["cases"] if target == "native" else profile["variants"]["lean-ready"]
                for key, case in cases.items():
                    if target == "native":
                        before = case["raw"]["before"]
                        after = case["raw"]["after"]
                        setup = dict(zip(meta["metrics"], before["metrics"], strict=True))
                        setup["rc_mutations"] = setup["pointer_inc"] + setup["pointer_dec"] + setup["parent_zero_writes"]
                        extra = {n: after["hits"][i]-before["hits"][i] for n, i in meta["extra"].items()}
                    else:
                        setup = case["setup"]["metrics"]
                        extra = case["extra"]
                    yield key, {"setup": setup, "event": case["metrics"], "event_extra": extra}
            aa, bb = dict(records(original)), dict(records(automatic))
            pairs = section[target][typed] = {}
            for key, a in aa.items():
                b = bb[key]
                rows, scenario = key.split("/")
                rows = int(rows)
                dependent = 13 * rows if scenario == "dense" else 0
                delta = {}
                for region in ["setup", "event"]:
                    delta[region] = {metric: b[region][metric]-value for metric,value in a[region].items()}
                for field, expected in {
                    "malloc_calls": -rows, "malloc_requested_bytes": -32*rows,
                    "pap_alloc": -rows, "pointer_inc": -rows, "pointer_dec": -rows,
                    "rc_mutations": -2*rows, "callback1_fallbacks": -rows,
                    "live_requested_bytes": -32*rows,
                }.items():
                    assert delta["setup"][field] == expected, (fusion,target,typed,key,field)
                for field, expected in {
                    "malloc_calls": 0, "malloc_requested_bytes": 0, "pap_alloc": 0,
                    "pap_free": 0, "free_calls": 0, "free_requested_bytes": 0,
                    "pointer_inc": -(3-fusion)*dependent, "pointer_dec": -(3-fusion)*dependent,
                    "rc_mutations": -(6-2*fusion)*dependent, "callback1_fallbacks": -dependent,
                    "pap_inc": -(3-fusion)*dependent, "pap_dec": -(3-fusion)*dependent,
                    "advances": 0, "parent_zero_writes": 0,
                }.items():
                    assert delta["event"][field] == expected, (fusion,target,typed,key,field)
                assert a["event_extra"]["retained_saturated_captured"] == dependent
                assert b["event_extra"]["retained_saturated_captured"] == 0
                assert a["event_extra"]["delay_fusion_hits"] == b["event_extra"]["delay_fusion_hits"]
                if dependent and fusion:
                    assert a["event_extra"]["fusion_pointer_capture:rizz_map"] == dependent
                    assert b["event_extra"]["fusion_target:rizz_map_SCALAR_CONTINUATION0"] == dependent
                    assert b["event_extra"]["fusion_pointer_capture:rizz_map_SCALAR_CONTINUATION0"] == 0
                pairs[key] = {"original": a, "automatic": b, "automatic_minus_original": delta}
    section["artifacts"] = {mode: {
        "native": native["builds"][mode]["binaries"],
        "wasm": {phase: verification[phase][mode]["artifact"] for phase in verification},
        "source": sha(scratch/mode/"web/spreadsheet.rizz"),
        "generated_c": sha(scratch/mode/"web/.build/spreadsheet.c"),
    } for mode in modes}
    section["verification"] = {
        "native": sha(scratch/"native-verification.json"),
        "node": sha(scratch/"node-verification.json"),
        "shared_global_node": sha(scratch/"shared-global-node.json"),
        "shared_global_native": sha(scratch/"shared-global-native.jsonl"),
    }
print(json.dumps(result,indent=2))

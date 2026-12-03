#!/usr/bin/env python3
"""Check historical predictions, unchanged inputs, actual code and allocation sites."""
import gzip
import hashlib
import json
from pathlib import Path
import sys

here = Path(__file__).resolve().parent
root = Path(sys.argv[1]).resolve()
actual = json.loads((root / "differential.json").read_text())
with gzip.open(here.parent / "clone/differential.json.gz") as file:
    predicted = json.load(file)
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
source_sha = "b3ff58a879a0b92a0d5a5940e1a62cf64ea89062e6094923d79562dd864e6acc"
compiler_sha = "1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb"
assert sha(root / "_build/default/src/bin/main.exe") == compiler_sha
report = {"clone_differential_sha256": sha(here.parent / "clone/differential.json.gz"),
          "compiler_sha256": compiler_sha, "source_sha256": source_sha, "cases": []}

def source_sites(profile, data, setup, target):
    locations = profile["metadata"]["locations"]
    if target == "native":
        before = data["raw"]["before"]
        after = before if setup else data["raw"]["after"]
        return {label: {k: after[k][int(i)] - (0 if setup else before[k][int(i)])
                        for k in ("hits", "mallocs", "bytes")}
                for i, label in locations.items()}
    return ({label: {k: data["setup"][k][int(i)] for k in ("hits", "mallocs", "bytes")}
             for i, label in locations.items()} if setup else
            {locations[i]: values for i, values in data["sites"].items()})

for f in ("1", "0"):
    scratch = root if f == "1" else root / "no-fusion"
    for typed in ("off", "int"):
        for mode in ("original", "automatic"):
            build = scratch / f"{mode}-{typed}"
            assert sha(build / "web/spreadsheet.rizz") == source_sha
            assert sha(build / "web/spreadsheet-host.c") == sha(scratch / "base/web/spreadsheet-host.c")
            generated = build / "web/.build/spreadsheet.c"
            assert generated.read_bytes() == (root / f"{mode}-{typed}/web/.build/spreadsheet.c").read_bytes()
            assert (build / "final-rc.txt").read_text().splitlines()[:-1] == (root / f"{mode}-{typed}/final-rc.txt").read_text().splitlines()[:-1]
            c = generated.read_text()
            if mode == "automatic":
                assert "if (fn == rizz_map_SCALAR_CONTINUATION_THUNK0) return rizz_map_SCALAR_CONTINUATION0;" in c
                assert "rz_call_destination(rizz_map_SCALAR_CONTINUATION0, 2, (rz_box_t[]){rizz_row, rizz_global}, rz_dest)" in c
                start = c.index("rz_box_t rizz_map_SCALAR_CONTINUATION0(size_t _, rz_box_t* args) {")
                body = c[start:]
                assert "rz_destination_claim(rizz_map_SCALAR_CONTINUATION0)" in body
                assert "rz_destination_signal(rz_dest" in body
                assert "rz_call(rizz_sheet_dependent_value, 2, (rz_box_t[]){rizz_f, rizz_sig_head86})" in body
                assert "rz_lift_c_fun(rizz_map_SCALAR_CONTINUATION_THUNK0, 2, (rz_box_t[]){rizz_f}, 1)" in body
                assert "rz_apply1_retained" not in body
            else:
                assert "SCALAR_CONTINUATION" not in c
        for target in ("native", "wasm"):
            prof = [json.loads((scratch / f"profile-{mode}-{typed}/{target}-counts.json").read_text())
                    for mode in ("original", "automatic")]
            cases = [p["cases"] if target == "native" else p["variants"]["lean-ready"] for p in prof]
            for key, pair in actual[f][target][typed].items():
                old = predicted[f][target][typed][key]
                for region in ("setup", "event"):
                    assert pair["original"][region] == old["original"][region], (f,target,typed,key,region)
                    assert pair["automatic"][region] == old["clone"][region], (f,target,typed,key,region)
                rows, scenario = key.split("/")
                rows = int(rows)
                a, b = [c[key] for c in cases]
                if target == "wasm":
                    for field in ("actions", "effective", "sha256", "statsDelta", "destination", "indexDelta",
                                  "batches", "resetBatches"):
                        assert a[field] == b[field], (f,typed,key,field)
                else:
                    assert a["raw"]["before"]["stats"] == b["raw"]["before"]["stats"]
                    assert a["raw"]["after"]["stats"] == b["raw"]["after"]["stats"]
                setup = [source_sites(p, c, True, target) for p, c in zip(prof, (a,b))]
                event = [source_sites(p, c, False, target) for p, c in zip(prof, (a,b))]
                for i, mode in enumerate(("original", "automatic")):
                    for region, site in (("setup", setup[i]), ("event", event[i])):
                        assert sum(v["mallocs"] for v in site.values()) == pair[mode][region]["malloc_calls"]
                        assert sum(v["bytes"] for v in site.values()) == pair[mode][region]["malloc_requested_bytes"]
                callbacks = [{k:v for k,v in ss.items() if "rz_lift_c_fun(rizz_sheet_dependent_value" in k and v["mallocs"]} for ss in setup]
                assert len(callbacks[0]) == 1 and not callbacks[1]
                assert list(callbacks[0].values()) == [{"hits":rows, "mallocs":rows, "bytes":32*rows}]
                specialized = {k:v for k,v in event[1].items() if "SCALAR_CONTINUATION" in k and any(v.values())}
                expected = 13 * rows if scenario == "dense" else 0
                specialized_alloc = {k:v for k,v in specialized.items() if v["mallocs"]}
                assert len(specialized_alloc) == (4 + (f == "0") if expected else 0), (f,target,typed,key,specialized_alloc)
                assert all(v["mallocs"] == expected for v in specialized_alloc.values())
                assert sorted(v["bytes"]//expected for v in specialized_alloc.values()) == (
                    sorted([24,32,24,40] + ([32] if f == "0" else [])) if expected else [])
                if not expected:
                    assert not specialized
                report["cases"].append({"fusion": int(f), "target": target, "typed": typed, "case": key,
                                        "setup_removed": callbacks[0], "automatic_event_sites": specialized,
                                        "destination": b.get("destination"), "event_metrics_match_clone": True,
                                        "setup_metrics_match_clone": True})
print(json.dumps(report, indent=2))

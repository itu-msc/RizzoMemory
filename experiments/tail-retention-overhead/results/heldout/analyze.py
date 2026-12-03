#!/usr/bin/env python3
"""Validate saved held-out evidence and recompute summaries without running timed artifacts."""
import argparse
import csv
import gzip
import hashlib
import json
import math
from pathlib import Path
import statistics
import struct
from collections import Counter

ROOT = Path(__file__).resolve().parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--output-dir", type=Path, required=True)
OUT = parser.parse_args().output_dir
OUT.mkdir(parents=True, exist_ok=False)
MODES = ["product-ready", "product-scan", "ready-f1-t0", "ready-f1-t1",
         "scan-f1-t0", "scan-f1-t1", "ready-f0-t0", "ready-f0-t1"]
OFF, ON = "ready-f1-t0", "ready-f1-t1"
ORDERS = ["forward", "reverse"]
METRICS = ["core", "bridge", "total", "outer"]
TARGETS = ["native", "node", "chromium-engine-store"]
KINDS = ["production", "counted"]
STATS = ["median", "p95"]


def read_bytes(path):
    return gzip.decompress(path.read_bytes()) if path.suffix == ".gz" else path.read_bytes()


def read(path):
    return json.loads(read_bytes(ROOT / path))


def sha(path):
    return hashlib.sha256(read_bytes(path)).hexdigest()


def write_csv(name, columns, rows):
    with (OUT / name).open("x", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(columns)
        writer.writerows(rows)


def close(a, b):
    assert math.isclose(a, b, rel_tol=1e-10, abs_tol=1e-9), (a, b)


def fixture(item):
    """Independently recompute the formula snapshots and effective writes in the binary oracle."""
    path = ROOT / "fixtures" / (item["id"] + ".bin.gz")
    assert sha(path) == item["sha256"]
    raw = read_bytes(path)
    words = struct.unpack("<" + "i" * (len(raw)//4), raw)
    cursor = 0

    def take(n):
        nonlocal cursor
        assert 0 <= n <= len(words) - cursor
        values = words[cursor:cursor+n]
        cursor += n
        return values

    rows, nbatches = take(2)
    assert rows == item["rows"] and nbatches == item["batches"] == 80
    state = [list(r % 31 for r in range(rows)), list(-(r % 17) for r in range(rows)),
             [0], [0], [0]*rows, [0]*rows]
    initial_state = [x.copy() for x in state]

    def cells():
        out = []
        for r in range(rows):
            a, b = state[0][r], state[1][r]
            selected = b*11-4 if state[4][r] else a*7+3
            out.extend((a, b, a*2+1, a*3-2, a*5-1, selected, state[2][0]+r,
                        selected*2+1 if state[5][r] else -2147483648))
        return tuple(out)

    initial = take(rows*8)
    assert initial == cells()
    totals = Counter()
    touched = {}

    def batch(reset=False):
        n, effective = take(2)
        assert 0 <= effective <= n <= 64
        actual = Counter()
        edits = []
        for _ in range(n):
            k, r, v = take(3)
            assert 0 <= k <= 5 and 0 <= r < len(state[k])
            assert (-10000 <= v <= 10000) if k < 4 else v in [0, 1]
            edits.append((k, r, v))
            if state[k][r] != v:
                actual[k] += 1
            state[k][r] = v
            if not reset:
                touched[k, r] = v
        assert sum(actual.values()) == effective
        assert take(rows*8) == cells()
        if not reset:
            totals.update(actions=n, effective=effective, globals=actual[2],
                          globalTransactions=int(actual[2]>0),
                          mixed=int(actual[2]>0 and sum(actual[k] for k in [0,1,4,5])>0),
                          switches=actual[4], children=actual[5], idle=int(n==0),
                          zeroEffective=int(effective==0))
        else:
            assert effective == n
        return edits

    for _ in range(nbatches):
        batch()
    for k, value in totals.items():
        assert item[k] == value, (item["id"], k, value)
    resets = take(1)[0]
    assert resets == item["resets"]
    expected = [(k,r,initial_state[k][r]) for (k,r),v in touched.items()
                if initial_state[k][r] != v]
    assert [edit for _ in range(resets) for edit in batch(True)] == expected
    assert state == initial_state and cursor == len(words)
    return (item["id"], rows, nbatches, resets, (1+nbatches+resets)*rows*8,
            totals["actions"], totals["effective"], totals["globals"])


def ratio(a, b):
    return a / b if b else None


def main():
    manifest = read("frozen/manifest.json")
    assert manifest == read("fixtures/manifest.json")
    assert sha(ROOT/"fixtures/manifest.json") == sha(ROOT/"frozen/manifest.json")
    pinned = read("frozen/artifacts.json")
    frozen = read("frozen/profile-selection.json")
    assert sha(ROOT/"frozen/oracle.mjs") == manifest["oracleSha256"]
    assert sha(ROOT/"frozen/native-profile") == frozen["countedProfilerSha256"]
    assert sha(ROOT/"fixtures/manifest.json") == frozen["fixtureManifestSha256"]
    assert sha(ROOT/"raw/count.json") == frozen["countReportSha256"]
    assert sha(ROOT/"raw/verify.json") == "2203f40bcc458fa2211037c87d513813f92941df6ba597849f7018dfab8a30a4"
    assert sha(ROOT/"raw/browser-verify.json") == "fb30ae734a58f6087c4c69c025c30155256bde423c36c4f0b3a3d30383f8efa7"
    original = read("source-hashes.json")
    assert original["scratchArtifactsChecked"] == len(pinned)
    for source, digest in original["originalFiles"].items():
        p = Path(source)
        if p.suffix == ".bin":
            archived = ROOT/"fixtures"/(p.name+".gz")
        elif p.name == "manifest.json":
            archived = ROOT/"fixtures"/p.name
        elif "/heldout/" in source:
            archived = ROOT/"raw"/(p.name+".gz")
        else:
            archived = ROOT/"raw"/p.name.removeprefix("rizzo-tail-heldout-07cd286-")
        assert sha(archived) == digest, source
    items = {c["id"]: c for c in manifest["cases"]}
    assert len(items) == 15
    oracle = [fixture(c) for c in items.values()]
    write_csv("oracle.csv", ["case","rows","batches","resets","oracle_cell_values","actions","effective","globals"], oracle)
    count = read("raw/count.json")
    profiles = {c["id"]:c for c in frozen["cases"]}
    assert count["cases"] == frozen["cases"]
    for id, c in profiles.items():
        assert c["replacements"] == items[id]["rows"]*items[id]["globals"]
        assert 0 <= c["replacements"] <= c["advances"] and c["advances"] > 0
        assert c["fraction"] == c["replacements"]/c["advances"]
        assert c["profile"] == (ON if 2*c["replacements"] >= c["advances"] else OFF)
    assert Counter(c["profile"] for c in profiles.values()) == {ON:11, OFF:4}

    stats = {}
    verification = Counter()
    series = Counter()
    batch_records = Counter()
    order_rows = []
    chromium_toolchain = read("raw/browser-verify.json")["toolchain"]

    def check_report(report, phase, order, browser):
        assert report["phase"] == phase and report["order"] == order
        assert report["samples"] == (21 if phase == "time" else 0)
        assert report["manifest"] == manifest and report["artifacts"] == pinned
        names = ["browser.mjs" if browser else "run.mjs", "replay.mjs", "manifest.json", "artifacts.json"]
        if not browser:
            names.append("generate.mjs")
        assert set(report["inputs"]) == set(names)
        for path,digest in report["inputs"].items():
            assert sha(ROOT/"frozen"/path) == digest
        if browser:
            assert report["chromium"] == "159.0.8154.6" and report["toolchain"] == chromium_toolchain
        else:
            assert report["node"] == "v24.21.0"
        assert [c["id"] for c in report["cases"]] == list(items)

    check_report(count, "count", "forward", False)

    def check_series(report, phase, order, browser):
        check_report(report, phase, order, browser)
        base = MODES if order == "forward" else MODES[::-1]
        for i,c in enumerate(report["cases"]):
            id = c["id"]
            item = items[id]
            rotated = base[i%8:] + base[:i%8]
            assert c["order"] == (["js"] + rotated if browser else rotated)
            entries = [(TARGETS[2], c["results"])] if browser else [(TARGETS[0],c["native"]),(TARGETS[1],c["node"])]
            for target, modes in entries:
                names = rotated if target == "native" else ["js"]+rotated
                assert list(modes) == names
                if phase == "time":
                    order_rows.append((order,target,id," ".join(names)))
                for mode, kinds in modes.items():
                    assert list(kinds) == (KINDS if phase == "verify" else ["production"])
                    for r in kinds.values():
                        assert r["disposed"] is True
                        if target == "native":
                            assert [r["scheduler"],r["flags"]] == ([0,1] if "scan" in mode else [4,11])
                        if phase == "verify" or target != "native":
                            assert r["verifiedBatches"] == item["batches"] and r["verifiedResetBatches"] == item["resets"]
                        if phase == "verify":
                            assert "samples" not in r
                            verification[target] += 1
                            continue
                        samples = r["samples"]
                        assert len(samples) == 21
                        series[target] += 1
                        metrics = ["core"] if target == "native" else METRICS
                        values = {metric:[] for metric in metrics}
                        for sample in samples:
                            if target == "native":
                                batch = sample["batchNs"]
                                assert len(batch) == item["batches"]
                                assert all(isinstance(v,int) and v>=0 for v in batch)
                                assert sum(batch) == sample["coreNs"]
                                values["core"].append(sample["coreNs"]/1e6)
                            else:
                                batch = sample["batches"]
                                assert len(batch) == item["batches"]
                                for record in batch:
                                    assert set(record) == set(METRICS[:3])
                                    assert all(math.isfinite(v) and v>=0 for v in record.values())
                                    close(record["core"]+record["bridge"],record["total"])
                                for metric in METRICS[:3]:
                                    close(sum(b[metric] for b in batch),sample[metric])
                                for metric in metrics:
                                    values[metric].append(sample[metric])
                            batch_records[target] += len(batch)
                        for metric, vals in values.items():
                            assert all(math.isfinite(v) and v>=0 for v in vals)
                            stats[order,target,id,mode,metric] = (statistics.median(vals), sorted(vals)[math.ceil(.95*len(vals))-1])

    check_series(read("raw/verify.json"),"verify","forward",False)
    check_series(read("raw/browser-verify.json"),"verify","forward",True)
    for order in ORDERS:
        check_series(read(f"raw/native-node-{order}.json.gz"),"time",order,False)
        check_series(read(f"raw/chromium-core-{order}.json.gz"),"time",order,True)
    assert verification == dict(zip(TARGETS,[240,270,270]))
    assert series == dict(zip(TARGETS,[240,270,270]))
    assert batch_records == {k:v*21*80 for k,v in series.items()}
    write_csv("orders.csv", ["order","target","case","mode_order"],order_rows)
    write_csv("stats.csv", ["order","target","case","mode","metric","median_ms","p95_ms"],
              [(*k,*v) for k,v in stats.items()])
    pairs = []
    policies = []
    differences = []
    for order in ORDERS:
        for target in TARGETS:
            modes = MODES + ([] if target == "native" else ["js"])
            for id in items:
                choice = profiles[id]["profile"]
                for metric in (["core"] if target == "native" else METRICS):
                    s = {m:stats[order,target,id,m,metric] for m in modes}
                    comparisons = [(m,ref) for m in MODES for ref in ["product-scan","product-ready"] + ([] if target == "native" else ["js"]) if m!=ref]
                    comparisons += [(ON,OFF),("ready-f0-t1","ready-f0-t0"),("scan-f1-t1","scan-f1-t0"),
                                    ("ready-f1-t1","ready-f0-t1"),("ready-f1-t0","ready-f0-t0"),
                                    ("ready-f1-t1","scan-f1-t1"),("ready-f1-t0","scan-f1-t0")]
                    for m,ref in comparisons:
                        pairs.append((order,target,id,metric,m,ref,*(ratio(a,b) for a,b in zip(s[m],s[ref]))))
                    for j,stat in enumerate(STATS):
                        best = min([OFF,ON],key=lambda m:s[m][j])
                        best_all = min(MODES,key=lambda m:s[m][j])
                        refs = [OFF,ON,best,best_all,"product-scan","product-ready"] + ([] if target=="native" else ["js"])
                        selected = s[choice][j]
                        policies.append((order,target,id,profiles[id]["fraction"],choice,metric,stat,selected,
                                         s[OFF][j],s[ON][j],best,s[best][j],best_all,s[best_all][j],
                                         *(ratio(selected,s[ref][j]) for ref in refs[:6]),
                                         ratio(selected,s["js"][j]) if "js" in s else None))
                    if order == "reverse":
                        for m in modes:
                            f = stats["forward",target,id,m,metric]
                            differences.append((target,id,m,metric,*(ratio(a,b) for a,b in zip(s[m],f))))
    write_csv("ratios.csv",["order","target","case","metric","candidate","reference","median_ratio","p95_ratio"],pairs)
    write_csv("policy.csv",["order","target","case","eligible_fraction","selected_mode","metric","statistic",
                            "selected_ms","off_ms","on_ms","offline_best_tail_mode","offline_best_tail_ms",
                            "offline_best_wasm_or_native_mode","offline_best_wasm_or_native_ms","selected_over_off",
                            "selected_over_on","regret_over_tail_best","regret_over_all_modes","selected_over_product_scan",
                            "selected_over_product_ready","selected_over_matched_js"],policies)
    write_csv("order-differences.csv",["target","case","mode","metric","reverse_over_forward_median","reverse_over_forward_p95"],differences)
    result = {"pinned_scratch_artifact_hashes_checked_at_archive":len(pinned),"fixtures":len(items),
              "independently_recomputed_oracle_values":sum(r[4] for r in oracle),
              "trace_batches":sum(c["batches"] for c in items.values()),"reset_batches":sum(c["resets"] for c in items.values()),
              "count_cases":len(profiles),"profile_choices":dict(Counter(c["profile"] for c in profiles.values())),
              "verification_checks":dict(verification),"timed_series":dict(series),
              "retained_samples":{k:v*21 for k,v in series.items()},"batch_records":dict(batch_records),
              "statistics_pairs":len(stats),"mode_ratio_pairs":len(pairs),"policy_rows":len(policies),
              "order_difference_pairs":len(differences)}
    with (OUT/"validation.json").open("x") as f:
        f.write(json.dumps(result,indent=2)+"\n")
    print(json.dumps(result,indent=2))


if __name__ == "__main__":
    main()

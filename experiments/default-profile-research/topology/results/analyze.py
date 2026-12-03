#!/usr/bin/env python3
"""Offline validation and summary. No compiler, runtime or benchmark invocation."""
from collections import Counter, defaultdict
import gzip
import hashlib
import json
import math
from pathlib import Path
import statistics as st
import tarfile

HERE = Path(__file__).resolve().parent
PREP = HERE.parent
ROOT = PREP.parents[2]
TARGETS = ["native", "wasm"]
MODES = ["scan", "ready"]


def sha(data):
    return hashlib.sha256(data).hexdigest()


def read(path):
    return json.loads(path.read_bytes())


def q(xs):
    xs = sorted(xs)
    return {"median": st.median(xs), "p95": xs[math.ceil(.95 * len(xs)) - 1]}


def pins():
    manifest_data = (PREP / "manifest.json").read_bytes()
    m = json.loads(manifest_data)
    assert m["revision"] == "89195917385e35cfecf68fab9669f60cf3674eb8"
    for name, digest in m["sources"].items():
        path = ROOT / name
        if path == PREP / "topology.py" and sha(path.read_bytes()) != digest:
            path = HERE / "original-topology.py"
        assert sha(path.read_bytes()) == digest, name
    runtime = hashlib.sha256()
    for p in sorted((ROOT / "src/runtime").glob("*.h")):
        runtime.update(p.name.encode() + b"\0" + p.read_bytes() + b"\0")
    assert runtime.hexdigest() == m["runtime_sha256"]
    archive = PREP / "prepared.tar"
    assert sha(archive.read_bytes()) == (PREP / "prepared.tar.sha256").read_text().split()[0]
    with tarfile.open(archive) as tar:
        members = {x.name.removeprefix("./"): x for x in tar.getmembers() if x.isfile()}
        assert set(members) == set(m["artifacts"]) | {"manifest.json"}
        for name, pin in m["artifacts"].items():
            data = tar.extractfile(members[name]).read()
            assert pin == {"sha256": sha(data), "bytes": len(data)}, name
            if name.endswith(".json"):
                assert data == (PREP / name).read_bytes(), name
        assert tar.extractfile(members["manifest.json"]).read() == manifest_data
    for target in TARGETS:
        for mode in MODES:
            macros = m["macros"][target + "-" + mode]
            expected = {"SCHEDULER": 4 if mode == "ready" else 0,
                        "DESTINATION": 1, "DESTINATION_HO": int(mode == "ready"),
                        "DEFER_BLOCKS": 1, "STABLE_TAIL": 2, "CHANNEL_HEADS": 0,
                        "DELAY_FUSION": 0, "TAIL_REPLACEMENT": 0}
            assert all(macros["RZ_HEAP_" + k] == str(v) for k, v in expected.items())
            cmd = m["commands"][target + "-" + mode + "-timing"]
            assert "-O3" in cmd and not any("RZ_HEAP_STATS" in x or "RZ_BENCH_" in x for x in cmd)
    return m, sha(manifest_data)


def expected_trace(w):
    """Independent workload model: predict ordered IDs and head values, then
    encode the driver's little-endian FNV-1a digest protocol. No runtime code."""
    active, idle = w["active"], w["idle"]
    first = end = outputs = visits = candidates = 0
    peak = active + idle
    state = 0xcbf29ce484222325
    mask = (1 << 64) - 1

    def digest_words(*words):
        nonlocal state
        for word in words:
            for b in (word & mask).to_bytes(8, "little"):
                state = ((state ^ b) * 0x100000001b3) & mask

    kinds = []
    for n in range(w["warmup"] + w["events"]):
        channel, value = 2, n + 1
        ids = range(active)
        before = active + idle + end - first
        if w["kind"] == "rewire":
            channel += n % 2
        if w["kind"] == "grow-shrink":
            phase = n % 14
            if phase in (8, 13):
                channel = 3
                ids = range(active + first, active + end)
                kinds.append("probe")
            elif phase < 8:
                value = w["batch"]
                end += value
                kinds.append("grow")
            else:
                value = -2 * w["batch"]
                first -= value
                kinds.append("remove")
        digest_words(n, channel, value, len(ids))
        for i in ids:
            digest_words(i, value)
        outputs += len(ids)
        after = active + idle + end - first
        assert end >= first
        if n >= w["warmup"]:
            peak = max(peak, after)
            visits += before
            candidates += len(ids)
    return {"digest": f"{state:016x}", "outputs": outputs,
            "peak_signals_after_event": peak, "scan_visits": visits,
            "ready_candidates": candidates, "end_signals": active + idle + end - first,
            "event_kinds": kinds or None}


def verify_counts(m):
    counts = read(PREP / "counts.json")
    v = read(PREP / "verification.json")
    assert v["passed"] and v["counted_runs"] == 40 and v["sanitized_runs"] == 20
    assert v["digest_order_checks"] == 10 and v["production_timing_executed"] is False
    assert v["block_probe"]["scan"] == v["block_probe"]["ready"] == "Ready-block trace over 4511 events: f94ffa36cb7b40c2\n"
    assert set(counts) == set(m["workloads"])
    result = {}
    for name, w in m["workloads"].items():
        o = expected_trace(w)
        result[name] = {"oracle": o, "memory": {}, "event_counters": {}}
        variants = [f"{t}-{mode}" for t in TARGETS for mode in MODES]
        assert set(counts[name]) == set(variants + [f"native-{mode}-sanitized" for mode in MODES])
        for variant, c in counts[name].items():
            assert c["counted"] is True
            for k in ("digest", "outputs", "peak_signals_after_event"):
                assert c[k] == o[k], (name, variant, k, c[k], o[k])
            if variant.endswith("-sanitized"):
                assert c == counts[name][variant.removesuffix("-sanitized")]
            for phase in ("setup", "warmup", "events", "teardown"):
                a = c["after_" + phase]
                assert a["index_bytes"] == a["index_live_bytes"] + a["index_reserved_bytes"]
                assert a["index_peak_bytes"] >= a["index_bytes"]
                assert a["fallbacks"] == 0 and a["destination_hits"] == 0
            assert c["after_setup"]["signals"] == c["after_warmup"]["signals"] == w["active"] + w["idle"]
            a, b = c["after_events"], c["after_warmup"]
            assert a["signals"] == o["end_signals"]
            scan = "-scan" in variant
            delta = {k: a[k] - b[k] for k in ("scan_visits", "candidate_visits", "edge_links", "edge_unlinks",
                     "wait_edge_visits", "dependent_edge_visits", "stable_tail_skips")}
            assert delta["scan_visits"] == (o["scan_visits"] if scan else 0)
            assert delta["candidate_visits"] == (0 if scan else o["ready_candidates"])
            end = c["after_teardown"]
            assert all(end.get(k, 0) == 0 for k in ("signals", "live_edges", "index_live_bytes",
                       "live_wait_heads", "wait_head_bytes", "block_count", "block_bytes"))
            assert end["edge_links"] == end["edge_unlinks"]
            if scan:
                assert a["index_peak_bytes"] == 0
            if variant in variants:
                result[name]["memory"][variant] = {
                    "setup": c["after_setup"]["index_bytes"],
                    "live": a["index_live_bytes"], "reserved": a["index_reserved_bytes"],
                    "peak": a["index_peak_bytes"]}
                result[name]["event_counters"][variant] = delta
    return result


def mode_summary(samples):
    averages = [st.mean(s["event_ns"]) for s in samples]
    events = [x for s in samples for x in s["event_ns"]]
    by_kind = defaultdict(list)
    for s in samples:
        for k, x in zip(s.get("event_kinds", ()), s["event_ns"]):
            by_kind[k].append(x)
    summary = {"setup_ns": q([s["setup_ns"] for s in samples]),
               "teardown_ns": q([s["teardown_ns"] for s in samples]),
               "run_mean_ns_per_event": q(averages), "individual_event_ns": q(events),
               "paired_samples": [{"setup_ns": s["setup_ns"], "teardown_ns": s["teardown_ns"],
                                   "mean_ns_per_event": a} for s, a in zip(samples, averages, strict=True)],
               "raw_samples": [{"event_ns": s["event_ns"], "event_kinds": s.get("event_kinds"),
                                "event_quantiles": q(s["event_ns"])} for s in samples]}
    if by_kind:
        summary["individual_event_ns_by_kind"] = {k: q(v) for k, v in by_kind.items()}
    p95 = summary["individual_event_ns"]["p95"]
    slow = [sum(x > p95 for x in s["event_ns"]) for s in samples]
    detail = {k: v for k, v in summary.items() if k not in ("paired_samples", "raw_samples")}
    detail.update({"events": len(events), "mean_ns": st.mean(events), "max_ns": max(events),
                   "zero_events": events.count(0), "run_p95_ns": q([q(s["event_ns"])["p95"] for s in samples]),
                   "above_p95_count": sum(slow), "top_3_runs_above_p95": sum(sorted(slow)[-3:]),
                   "max_run_mean_ns": max(averages)})
    return summary, detail


def check_raw(m, manifest_hash, counted):
    pins = {name: digest for digest, name in (line.split() for line in (HERE / "raw.sha256").read_text().splitlines())}
    assert sha((HERE / "window.log").read_bytes()) == pins["window.log"]
    results = {}
    sample_count = event_count = 0
    for order in ("forward", "reverse"):
        filename = f"topology-{order}.json"
        raw = gzip.decompress((HERE / (filename + ".gz")).read_bytes())
        assert sha(raw) == pins[filename]
        r = json.loads(raw)
        assert r["prepared_manifest_sha256"] == manifest_hash
        assert r["order"] == order and r["clock"] == "CLOCK_MONOTONIC" and r["cpu_affinity"] == [4]
        assert r["platform"] == m["platform"]
        targets = TARGETS if order == "forward" else TARGETS[::-1]
        cases = list(m["workloads"]) if order == "forward" else list(m["workloads"])[::-1]
        base = MODES if order == "forward" else MODES[::-1]
        orders = [base if i % 4 in (0, 3) else base[::-1] for i in range(21)]
        assert r["paired_rotation_orders"] == orders
        assert list(r["targets"]) == targets
        res = results[order] = {"timestamp_utc": r["timestamp_utc"], "first_mode_counts": dict(Counter(x[0] for x in orders)), "targets": {}}
        for target in targets:
            dest = res["targets"][target] = {}
            assert list(r["targets"][target]) == cases
            for case in cases:
                c = r["targets"][target][case]
                w = m["workloads"][case]
                o = counted[case]["oracle"]
                assert c["workload"] == w and set(c["raw"]) == set(c["modes"]) == set(MODES)
                d = dest[case] = {"modes": {}}
                for mode in MODES:
                    samples = c["raw"][mode]
                    assert len(samples) == 21
                    for s in samples:
                        assert s["counted"] is False and s["peak_signals_after_event"] == o["peak_signals_after_event"]
                        assert len(s["event_ns"]) == w["events"] and s.get("event_kinds") == o["event_kinds"]
                        assert all(type(x) is int and x >= 0 for x in [*s["event_ns"], s["setup_ns"], s["teardown_ns"]])
                        sample_count += 1
                        event_count += len(s["event_ns"])
                    summary, detail = mode_summary(samples)
                    assert summary == c["modes"][mode], (order, target, case, mode)
                    d["modes"][mode] = detail
                a, b = ([st.mean(s["event_ns"]) for s in c["raw"][mode]] for mode in MODES)
                ratios = [x / y for x, y in zip(a, b, strict=True)]
                assert c["pairs_with_nonzero_ready_mean"] == len(ratios) == 21
                assert q(ratios) == c["paired_scan_over_ready"]
                d["paired_scan_over_ready"] = {**q(ratios), "min": min(ratios), "max": max(ratios),
                                                  "ready_wins": sum(x > 1 for x in ratios),
                                                  "by_first_mode": {mode: q([ratio for ratio, rotation in zip(ratios, orders) if rotation[0] == mode]) for mode in MODES}}
                d["setup_ready_over_scan"] = d["modes"]["ready"]["setup_ns"]["median"] / d["modes"]["scan"]["setup_ns"]["median"]
    assert sample_count == 1680
    assert event_count == 84 * 2 * sum(w["events"] for w in m["workloads"].values())
    return results, sample_count, event_count


def historical(m, counted):
    path = ROOT / "experiments/stable-tail-council/results/native-full-repeat.json.gz"
    data = path.read_bytes()
    old = json.loads(gzip.decompress(data))
    cases = {}
    for name, w in m["workloads"].items():
        c, o = old["cases"][name], counted[name]["oracle"]
        assert c["workload"] == w and c["digest"] == o["digest"] and c["outputs"] == o["outputs"]
        cases[name] = {mode: c["modes"][mode]["timing"]["individual_event_ns"]
                       for mode in ("0", "4-defer-single")}
    return {"archive_sha256": sha(data),
            **{k: old[k] for k in ("revision", "timestamp_utc", "runtime_sha256", "bench_c_sha256")},
            "rotation_count": len(old["paired_rotation_orders"]), "cases": cases}


def main():
    m, mh = pins()
    counted = verify_counts(m)
    results, samples, events = check_raw(m, mh, counted)
    output = {"prepared_manifest_sha256": mh, "source_pins_verified": len(m["sources"]),
              "archived_artifacts_verified": len(m["artifacts"]), "timing_processes": samples,
              "event_durations": events, "counted_runs_verified": 60,
              "layout": m["layout"], "production_artifact_bytes": {k: v["bytes"] for k, v in m["artifacts"].items() if "-timing" in k},
              "counts": counted, "orders": results, "historical_native_cross_window": historical(m, counted)}
    print(json.dumps(output, indent=2))


if __name__ == "__main__":
    main()

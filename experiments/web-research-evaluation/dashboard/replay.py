#!/usr/bin/env python3
"""Dashboard-only replay of pinned research-candidate engine binaries."""
import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import time

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
REFERENCE = HERE.parents[1] / "research-candidate"
sys.path.insert(0, str(REFERENCE))
import runner as reference

VARIANTS = ("published-scan", "published-ready", "candidate-off")
CASES = ("dashboard-sparse", "dashboard-dense")
PAIRS = (("published-scan", "candidate-off"), ("published-ready", "candidate-off"))


def untimed(record):
    return {k: v for k, v in record.items() if k not in ("step_ns", "event_ns")}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("mode", choices=("count", "timing"))
    p.add_argument("--work", type=Path, required=True, help="Prepared native or wasm directory")
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--counts", type=Path, help="Count output required for timing")
    p.add_argument("--cpu", type=int, default=4)
    p.add_argument("--pairs", type=int, default=12)
    a = p.parse_args()
    assert not a.output.exists()
    assert a.cpu in os.sched_getaffinity(0)
    work = a.work.resolve()
    manifest_path = work / "manifest.json"
    m = reference.read(manifest_path)
    assert m["runner_sha256"] == reference.sha(REFERENCE / "runner.py")
    wasm = m["target"] == "wasm"
    assert m["target"] in ("native", "wasm")
    source, inputs = reference.con.source()
    assert source == (work / "app.rizz").read_text() and inputs == m["inputs"]
    assert reference.sha(work / "app.rizz") == m["source_sha256"]["app"]
    assert m["flags"] == ["-O3", "-std=c11"] + (
        ["-sENVIRONMENT=node", "-sEXIT_RUNTIME=1", "-sALLOW_MEMORY_GROWTH=1"] if wasm else []
    )
    expected_config = {
        "published-scan": {"scheduler": 0},
        "published-ready": {"scheduler": 4},
        "candidate-off": {"scheduler": 4, "destination": 1, "defer_blocks": 1,
                          "stable_tail": 2, "channel_heads": 0, "ho": 1},
    }
    for v in VARIANTS:
        cfg = m["variants"][v]
        assert cfg["configuration"] == expected_config[v]
        assert cfg["pin"] == ("966f97f" if v == "candidate-off" else "c299016")
        assert cfg["compiler_flags"] == (
            ["--reuse-mode", "hybrid", "--perceus", "off", "--list-performance", "both",
             "--typed-backend", "off"] if v == "candidate-off" else []
        )
        assert all(c in cfg["cases"] for c in CASES)

    commands = []
    env = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_")}
    report = {
        "target": m["target"], "manifest_sha256": reference.sha(manifest_path),
        "cpu": a.cpu, "node": subprocess.check_output(["node", "--version"], text=True).strip() if wasm else None,
        "cases": {c: reference.CASES[c] for c in CASES},
        "variants": {v: m["variants"][v] for v in VARIANTS},
        "source_sha256": m["source_sha256"]["app"], "binaries": {},
        "rows": {}, "commands": commands,
    }

    def replay(v, c, counted):
        binary = work / (v + "-app-" + ("counted" if counted else "plain") + (".cjs" if wasm else ""))
        for f in [binary, binary.with_suffix(".wasm")] if wasm else [binary]:
            digest = reference.sha(f)
            assert digest == m["binaries"][str(f)]
            report["binaries"][str(f)] = digest
        cmd = list(map(str, ["taskset", "-c", a.cpu, *(["node"] if wasm else []), binary, *reference.CASES[c]]))
        commands.append(cmd)
        if a.mode == "timing":
            start = time.perf_counter_ns()
        raw = subprocess.check_output(cmd, env=env, text=True)
        wall = time.perf_counter_ns() - start if a.mode == "timing" else None
        return json.loads(raw), wall

    if a.mode == "count":
        historical = reference.read(REFERENCE / "results" / (m["target"] + "-counts.json.gz"))
        for c in CASES:
            rows = report["rows"][c] = {}
            for v in VARIANTS:
                counted, _ = replay(v, c, True)
                plain, _ = replay(v, c, False)
                delta = reference.validate(counted, plain, expected_config[v])
                old = historical["rows"][c][v]
                assert delta == old["event_delta"]
                assert untimed(counted) == untimed(old["counted"])
                assert untimed(plain) == untimed(old["plain"])
                for row in rows.values():
                    reference.same(counted, row["counted"])
                rows[v] = {"counted": untimed(counted), "plain": untimed(plain),
                           "event_delta": delta, "historical_exact_match": True}
                print(m["target"], c, v, "PASS", flush=True)
    else:
        assert a.counts and a.pairs >= 2 and a.pairs % 2 == 0
        counts = reference.read(a.counts)
        assert counts["target"] == m["target"]
        assert counts["manifest_sha256"] == report["manifest_sha256"]
        for c in CASES:
            rows = report["rows"][c] = {}
            for left, right in PAIRS:
                samples = {v: [] for v in (left, right)}
                orders = []
                for i in range(a.pairs):
                    order = [left, right] if i % 2 == 0 else [right, left]
                    orders.append(order)
                    for v in order:
                        actual, wall = replay(v, c, False)
                        assert untimed(actual) == counts["rows"][c][v]["plain"]
                        assert actual["step_ns"] > 0 and len(actual["event_ns"]) == reference.CASES[c][3]
                        assert actual["step_ns"] == sum(actual["event_ns"])
                        samples[v].append({"step_ns": actual["step_ns"], "event_ns": actual["event_ns"],
                                           "process_wall_ns": wall})
                ratios = {k: [r[k] / l[k] for l, r in zip(samples[left], samples[right])]
                          for k in ("step_ns", "process_wall_ns")}
                rows[left + "=" + right] = {
                    "orders": orders, "samples": samples, "paired_ratios": ratios,
                    "median_ratios": {k: statistics.median(values) for k, values in ratios.items()},
                    "medians": {v: {k: statistics.median(s[k] for s in samples[v]) for k in ratios} for v in samples},
                }
                print(m["target"], c, left, right, rows[left + "=" + right]["median_ratios"], flush=True)
    reference.save(a.output, report)


if __name__ == "__main__":
    main()

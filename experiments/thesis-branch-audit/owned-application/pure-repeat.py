#!/usr/bin/env python3
"""Paired repeats of the original compiled pure probes, no timed printing."""
import argparse
import gzip
import hashlib
import json
from pathlib import Path
import statistics
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
p = argparse.ArgumentParser(description=__doc__)
p.add_argument("work", type=Path)
p.add_argument("--evidence", type=Path, default=HERE / "counts.json.gz")
p.add_argument("--cpu", type=int, required=True)
p.add_argument("--pairs", type=int, default=12)
p.add_argument("--output", type=Path, required=True)
a = p.parse_args()
assert a.pairs > 0 and a.pairs % 2 == 0 and not a.output.exists()
work = a.work.resolve()
sha = lambda f: hashlib.sha256(f.read_bytes()).hexdigest()
with gzip.open(a.evidence, "rt") as f:
    evidence = json.load(f)
report = {"cpu": a.cpu, "pairs": a.pairs, "repetitions": 4096, "evidence_sha256": sha(a.evidence), "rows": {}}
with tempfile.TemporaryDirectory(prefix="rz-owned-pure-repeat.") as tmp:
    tmp = Path(tmp)
    for case in ("pure-structures", "capture"):
        model = work / ("lean-" + case)
        assert sha(model / "model.c") == evidence["hashes"][str(model / "model.c")]
        expected = ((HERE / "capture.expected") if case == "capture" else
                    (HERE.parents[1] / "profile-correctness/fixtures" / (case + ".expected")))
        lines = expected.read_text().splitlines()
        assert len(lines) == 8
        (tmp / "expected.h").write_text("static const char *expected[] = {\n" +
            ",\n".join(json.dumps(line, ensure_ascii=True) for line in lines) + "\n};\n")
        bins = []
        builds = []
        for transfer in (0, 1):
            runtime = work / f"runtime-0-{transfer}"
            for file, digest in evidence["hashes"][str(runtime)].items():
                assert sha(runtime / file) == digest
            exe = tmp / f"{case}-{transfer}"
            cmd = ["cc", "-O3", "-std=gnu11", "-DRZ_HEAP_SCHEDULER=4",
                   "-DRZ_HEAP_DESTINATION=1", "-DRZ_HEAP_DEFER_BLOCKS=1",
                   "-DRZ_HEAP_STABLE_TAIL=2", "-DRZ_HEAP_CHANNEL_HEADS=0",
                   "-include", str(HERE.parents[1] / "ho-auto-policy/ho-auto.h"),
                   "-I", str(runtime), "-I", str(model), "-I", str(work),
                   "-I", str(tmp), str(HERE/"pure-repeat.c"), "-o", str(exe), "-lm"]
            subprocess.run(cmd, check=True)
            bins.append(exe)
            builds.append({"argv": cmd, "sha256": sha(exe)})
        samples = [[], []]
        order = []
        for rep in range(a.pairs):
            order.append([rep % 2, 1-rep % 2])
            for i in order[-1]:
                proc = subprocess.run(["taskset", "-c", str(a.cpu), str(bins[i])],
                                      check=True, capture_output=True, text=True)
                assert not proc.stderr
                samples[i].append(int(proc.stdout.strip()))
        ratios = [b / x for x,b in zip(*samples)]
        report["rows"][case] = {"builds": builds, "expected_sha256": sha(expected),
                                "baseline_ns": samples[0], "transfer_ns": samples[1],
                                "order": order, "ratios": ratios,
                                "median_ratio": statistics.median(ratios)}
        print(case, statistics.median(ratios))
a.output.write_text(json.dumps(report, indent=2) + "\n")

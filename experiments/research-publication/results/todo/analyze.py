#!/usr/bin/env python3
"""Recompute Todo results offline from retained inputs; require a fresh output."""
import argparse
import csv
import hashlib
import io
import json
import math
from pathlib import Path
import re
import statistics
import subprocess
import tarfile

HERE = Path(__file__).resolve().parent
MODES = ("lean-ready", "integrated-ready", "integrated-dense")
ORDERS = {"forward": MODES, "reverse": MODES[::-1]}
RENDERERS = ("dom", "react")
ACTIONS = ("noop", "add", "delete", "toggle", "edit", "filterActive", "filterAll")
METRICS = ("update", "transfer", "persist", "commit", "syncMs", "microtaskMs", "rafMs")
COMPARISONS = ((MODES[1], MODES[0]), (MODES[2], MODES[1]))
REVISION = {MODES[0]: "7f8980f9f6bacd38d9bd1356e018d1415f64deb8",
            MODES[1]: "07cd28629c216d8244e5d52abdb98ba15a521766",
            MODES[2]: "07cd28629c216d8244e5d52abdb98ba15a521766"}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def manifest(data):
    return {path: digest for digest, path in
            (line.split("  ", 1) for line in data.decode().splitlines())}


def verify_manifest(entries, read):
    for path, digest in entries.items():
        require(sha(read(path)) == digest, f"Hash mismatch: {path}")


def expected_digest(cycles):
    # Recreate replay.mjs's seed and state transitions. Each add/delete pair
    # still advances nextId; toggles/filters restore values after even cycles.
    state = {"version": 1, "nextId": 501 + cycles, "filter": 0,
             "rows": [{"id": i, "title": "Edited profiling task 1" if i == 250
                       else f"Sample task {i}", "completed": i % 2 == 0}
                      for i in range(500, 0, -1)]}
    return sha(json.dumps(state, separators=(",", ":")).encode())


def stats(values):
    require(all(isinstance(v, (int, float)) and not isinstance(v, bool)
                and math.isfinite(v) and v >= 0 for v in values), "Bad timing")
    values = sorted(values)
    return {"median": statistics.median(values),
            "p95": values[math.ceil(len(values) * .95) - 1],
            "max": values[-1], "over16_7ms": sum(v > 16.7 for v in values)}


def cases(report, mode):
    require(report["mode"] == mode, f"Expected report mode {mode}")
    result = {c["renderer"]: c for c in report["cases"]}
    require(len(report["cases"]) == len(result) == 2 and set(result) == set(RENDERERS),
            "Expected exactly two renderer cases")
    return result


def provenance(benchmark, repo):
    archive = benchmark / "prepared.tar.gz"
    archive_hash = sha(archive.read_bytes())
    require(archive_hash == manifest((benchmark / "prepared.tar.gz.sha256").read_bytes())[
        archive.name], "Prepared archive checksum mismatch")
    member_manifest = benchmark / "prepared-members.sha256"
    require(sha(member_manifest.read_bytes()) == manifest(
        (benchmark / "prepared-members.sha256.sha256").read_bytes())[member_manifest.name],
        "Prepared member manifest checksum mismatch")
    result = {}
    with tarfile.open(archive) as tar:
        # Do not extract or execute archives.
        members = {m.name.removeprefix("./"): tar.extractfile(m).read()
                   for m in tar if m.isfile()}

        def read(path):
            return members[path]

        verify_manifest(manifest(member_manifest.read_bytes()), read)
        for mode in MODES:
            def web(path):
                return read(f"{mode}/web/{path}")

            verify_manifest(manifest(read(f"{mode}.sha256")), web)
            verify_manifest(manifest(read(f"{mode}.inputs.sha256")),
                            lambda path: read(f"{mode}/{path}"))
            build = read(f"{mode}.args").decode().splitlines()[0]
            scalar, dense = {"lean-ready": ("not available", 0),
                             "integrated-ready": ("off", 0),
                             "integrated-dense": ("int", 1)}[mode]
            require(build == (f"source={REVISION[mode][:7]}; compiler reuse=hybrid "
                              f"perceus=off list=both typed=off scalar={scalar}; "
                              f"fusion={dense} retention={dense}"), "Unexpected build configuration")
            # Pin archive source to the exact local Git objects, including
            # compiler/runtime and the shared web implementation and lockfile.
            source_count = 0
            for rev, paths in ((REVISION[mode], ["src", "dune-project", "rizzoc.opam"]),
                               (REVISION[MODES[0]], ["web"])):
                snapshot = subprocess.check_output(["git", "-C", str(repo), "archive", rev, *paths])
                with tarfile.open(fileobj=io.BytesIO(snapshot)) as source:
                    for member in source.getmembers():
                        if member.isfile():
                            require(read(f"{mode}/{member.name}") ==
                                    source.extractfile(member).read(),
                                    f"Git source mismatch: {mode}/{member.name}")
                            source_count += 1
            replay = web("bench/evaluation-todo.mjs")
            require(replay == (repo / "experiments/web-research-evaluation/todo/replay.mjs").read_bytes(),
                    f"Replay source mismatch: {mode}")
            html = web("dist/todo.html")
            loader, = re.findall(rb'<script type="module"[^>]*src="(/assets/todo-[^"]+\.js)"', html)
            loader = loader.decode()
            js = web("dist" + loader)
            wasm, = sorted(set(re.findall(rb'/assets/todo-[A-Za-z0-9_-]+\.wasm', js)))
            wasm = wasm.decode()
            wasm_hash = sha(web("dist" + wasm))
            require(wasm_hash == sha(web("src/generated/todo.wasm")), "Bundled Wasm changed")
            verification = json.loads(read(f"{mode}.todo-verification.json"))
            require(verification["distTodoHtmlSha256"] == sha(html), "Verification HTML mismatch")
            for case in cases(verification, "verify").values():
                require((case["count"], case["pass"], case["targetId"], case["liveSignals"],
                         case["actions"], case["finalStateSha256"]) ==
                        (500, "verify", 250, 2, 12, expected_digest(2)), "Bad verification case")
            result[mode] = {
                "revision": REVISION[mode], "buildConfiguration": build, "sourceFilesVerified": source_count,
                "replaySha256": sha(replay), "htmlSha256": sha(html),
                "loader": loader, "loaderSha256": sha(js),
                "wasmAsset": wasm, "generatedAndBundledWasmSha256": wasm_hash,
                "fetchedWasmSha256": None,
                "verification": verification,
            }
    return archive_hash, result


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("output", type=Path)
    p.add_argument("--raw", type=Path, default=HERE / "raw")
    p.add_argument("--benchmark", type=Path, default=HERE / "../../benchmark")
    p.add_argument("--repo", type=Path, default=HERE.parents[3])
    args = p.parse_args()
    require(not args.output.exists(), "Output must not exist")
    verify_manifest(manifest((args.raw / "SHA256SUMS").read_bytes()),
                    lambda path: (args.raw / path).read_bytes())
    archive_hash, artifacts = provenance(args.benchmark, args.repo)
    log = (args.raw / "timing-window.log").read_text()
    timestamps = re.findall(r"^\d{4}-\d{2}-\d{2}T[^\n]+", log, re.M)
    require(len(timestamps) == 3 and timestamps == sorted(set(timestamps)), "Bad window timestamps")
    for segment in re.split(r"^\d{4}-\d{2}-\d{2}T[^\n]+", log, flags=re.M)[1:-1]:
        require(re.findall(r"^PASS timing: 500 (\w+)$", segment, re.M) ==
                list(RENDERERS) * len(MODES), "Unexpected timing log")
    summaries = {}
    rows = []
    for order, modes in ORDERS.items():
        require(tuple((args.raw / order / "modes.txt").read_text().splitlines()) == modes,
                f"Unexpected {order} mode order")
        for mode in modes:
            report = json.loads((args.raw / order / f"{mode}.todo.json").read_text())
            verification = artifacts[mode]["verification"]
            require({k: v for k, v in report.items() if k not in ("mode", "cases")} ==
                    {k: v for k, v in verification.items() if k not in ("mode", "cases")},
                    f"Timing metadata differs from verification: {order}/{mode}")
            for renderer, case in cases(report, "timing").items():
                require((case["count"], case["pass"], case["targetId"], case["liveSignals"],
                         case["actions"], case["warmup"], case["repetitions"], case["finalStateSha256"]) ==
                        (500, "natural", 250, 2, 96, 4, 12, expected_digest(16)), "Bad timed case")
                require(set(case["samples"]) == set(case["summary"]) == set(ACTIONS), "Bad actions")
                for action in ACTIONS:
                    samples = case["samples"][action]
                    metrics = METRICS[4:] if action == "noop" else METRICS
                    keys = set(metrics) | ({"type"} if action != "noop" else set())
                    require(len(samples) == 12, f"Bad sample count: {action}")
                    for sample in samples:
                        require(set(sample) == keys, "Unexpected sample fields")
                        if action != "noop":
                            require(sample["type"] == ("filter" if action.startswith("filter") else action),
                                    "Unexpected sample type")
                    reconstructed = {metric: stats([sample[metric] for sample in samples])
                                     for metric in metrics}
                    require(reconstructed == case["summary"][action],
                            f"Summary mismatch: {order}/{mode}/{renderer}/{action}")
                    summaries[order, mode, renderer, action] = reconstructed
                    for metric, summary in reconstructed.items():
                        rows.append(dict(order=order, mode=mode, renderer=renderer,
                                         action=action, metric=metric, n=12, **summary))
    comparisons = []
    for order in ORDERS:
        for candidate, baseline in COMPARISONS:
            for renderer in RENDERERS:
                for action in ACTIONS:
                    a = summaries[order, candidate, renderer, action]
                    b = summaries[order, baseline, renderer, action]
                    for metric in a:
                        for statistic in ("median", "p95", "max"):
                            old, new = b[metric][statistic], a[metric][statistic]
                            comparisons.append(dict(order=order, candidate=candidate, baseline=baseline,
                                renderer=renderer, action=action, metric=metric, statistic=statistic,
                                candidate_ms=new, baseline_ms=old, ratio=new / old if old else None))
    args.output.mkdir(parents=True)
    for name, data in (("summaries.csv", rows), ("ratios.csv", comparisons)):
        with (args.output / name).open("x", newline="") as file:
            writer = csv.DictWriter(file, fieldnames=list(data[0]))
            writer.writeheader()
            writer.writerows(data)
    (args.output / "verification.json").write_text(json.dumps({
        "archiveSha256": archive_hash, "artifacts": artifacts, "windowTimestamps": timestamps,
        "modeOrder": ORDERS, "verificationDigest": expected_digest(2),
        "timingDigest": expected_digest(16), "cases": 12, "samplesPerAction": 12,
        "retainedActionSamples": 12 * 12 * 6, "retainedNoopSamples": 12 * 12,
        "summaryRows": len(rows), "ratioRows": len(comparisons),
        "fetchedWasmLimitation": "Todo replay did not record response-byte hashes. "
            "Verified archived generated/bundled Wasm and HTML-to-loader-to-Wasm URL; "
            "cannot independently attest bytes fetched during either timing window."
    }, indent=2) + "\n")
    print(f"Verified 12 timing cases and 6 verification cases; {len(rows)} summaries, {len(comparisons)} ratios.")


if __name__ == "__main__":
    main()

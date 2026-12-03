#!/usr/bin/env python3
"""Validate archived spreadsheet evidence and derive fresh CSV results offline."""
import argparse
import csv
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
import re
import statistics
import struct
import tarfile

HERE = Path(__file__).resolve().parent
BENCH = HERE.parent.parent / "benchmark"
MODES = ("lean-ready", "integrated-ready", "integrated-dense")
ORDERS = {"forward": MODES, "reverse": MODES[::-1]}
CASES = [(r, s) for r in (128, 1280) for s in ("dense", "sparse", "switch", "churn", "diamond")]
METRICS = ("core", "bridge", "total", "outer")
N = 21
ORACLE = "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e"
DOM = "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31"


def check(condition, detail):
    if not condition:
        raise ValueError(detail)


def eq(a, b, detail):
    check(a == b, detail)


def close(a, b, detail):
    check(math.isfinite(a) and math.isfinite(b) and abs(a-b) < 1e-8, detail)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def manifest(data):
    entries = {}
    for line in data.decode().splitlines():
        digest, name = line.split("  ", 1)
        name = name.removeprefix("./")
        check(re.fullmatch("[0-9a-f]{64}", digest) and name not in entries, "Invalid manifest entry: " + name)
        entries[name] = digest
    return entries


def verify_manifest(entries, read, prefix=""):
    for name, digest in entries.items():
        eq(sha(read(prefix + name)), digest, "Hash mismatch: " + prefix + name)


def fixture(data, rows):
    words = struct.unpack("<" + "i" * (len(data)//4), data)
    check(words[0] == rows and words[1] > 0, "Fixture header")
    i = 2
    initial = words[i:i+rows*8]
    i += rows*8

    def batches(n, i):
        trace = []
        effective = []
        final = None
        for _ in range(n):
            count, eff = words[i:i+2]
            i += 2
            check(0 <= eff <= count, "Fixture effective count")
            trace.append([list(words[j:j+3]) for j in range(i, i+count*3, 3)])
            effective.append(eff)
            i += count*3
            final = words[i:i+rows*8]
            i += rows*8
            eq(len(final), rows*8, "Fixture cell count")
        return trace, effective, final, i

    trace, effective, _, i = batches(words[1], i)
    reset, _, final, i = batches(words[i], i+1)
    eq(i, len(words), "Fixture trailing words")
    eq(final, initial, "Fixture reset returns to initial")
    return trace, reset, effective


def stats(values):
    eq(len(values), N, "Warm sample count")
    check(all(math.isfinite(v) and v >= 0 for v in values), "Invalid sample")
    return {"median": statistics.median(values), "p95": sorted(values)[math.ceil(.95*N)-1]}


def check_stats(computed, reported, label):
    eq(set(computed), set(reported), label + " summary keys")
    for key, value in computed.items():
        close(value, reported[key], label + " " + key)


def rotate(seq, i):
    i %= len(seq)
    return seq[i:] + seq[:i]


def stamp(value):
    return datetime.fromisoformat(value)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New directory, must not exist")
    parser.add_argument("--raw", type=Path, default=HERE / "raw")
    parser.add_argument("--benchmark", type=Path, default=BENCH)
    args = parser.parse_args()
    check(not args.output.exists(), "Output directory already exists")
    raw, bench = args.raw, args.benchmark
    raw_names = {"timing-window.log"} | {
        f"{order}/{name}" for order in ORDERS
        for name in ("native.json", "node.json", "modes.txt", *(m+".browser.json" for m in MODES))
    }
    raw_hashes = manifest((raw / "SHA256SUMS").read_bytes())
    eq(set(raw_hashes), raw_names, "Raw manifest coverage")
    verify_manifest(raw_hashes, lambda p: (raw / p).read_bytes())
    rjson = lambda p: json.loads((raw / p).read_bytes())

    # Verify both top-level pins, then every regular member, without extracting or executing.
    for path in ("prepared.tar.gz", "prepared-members.sha256"):
        pin = manifest((bench / (path+".sha256")).read_bytes())
        eq(set(pin), {path}, "Top-level pin")
        verify_manifest(pin, lambda p: (bench / p).read_bytes())
    members = manifest((bench / "prepared-members.sha256").read_bytes())
    check(bool(members), "Empty prepared member manifest")
    with tarfile.open(bench / "prepared.tar.gz", "r:gz") as tar:
        archive = {}
        for member in tar:
            if member.isdir():
                continue
            check(member.isfile(), "Non-regular archive member")
            name = member.name.removeprefix("./")
            check(name not in archive, "Duplicate archive member")
            archive[name] = tar.extractfile(member).read()
    eq(set(archive), set(members), "Prepared manifest coverage")
    verify_manifest(members, archive.__getitem__)
    aj = lambda p: json.loads(archive[p])
    verify_manifest(manifest(archive["compilers.sha256"]), archive.__getitem__)
    for mode in MODES:
        for suffix, prefix in ((".sha256", mode+"/web/"), (".inputs.sha256", mode+"/")):
            verify_manifest(manifest(archive[mode+suffix]), archive.__getitem__, prefix)

    fixtures = {}
    fixture_hashes = {}
    for rows, scenario in CASES:
        name = f"{rows}-{scenario}.bin"
        data = archive["fixtures/"+name]
        fixture_hashes[name] = sha(data)
        fixtures[(rows, scenario)] = fixture(data, rows)

    verified = aj("verification.json")
    builds = {}
    native_verification = aj("native-verification.json")
    eq(native_verification["phase"], "verify", "Native verification phase")
    eq(native_verification["fixtures"], fixture_hashes, "Native verification fixtures")
    eq([c["fixture"] for c in native_verification["cases"]], list(fixture_hashes), "Native verification cases")
    for mode in MODES:
        prefix = mode+"/web/"
        generated = prefix+"src/generated/spreadsheet"
        for phase, suffix in (("production", ".wasm"), ("counted", "-counted.wasm")):
            for engine in ("js", mode):
                entry = verified[phase][engine]
                eq((entry["events"], entry["lifetimes"], entry["sha256"]), (970, 20, ORACLE), "Node oracle")
                path = prefix+"src/spreadsheet/js-engine.js" if engine == "js" else generated+suffix
                eq(entry["artifact"], sha(archive[path]), "Node oracle artifact")
        browser = aj(mode+".browser-verification.json")
        for engine in ("js", "wasm"):
            eq((browser[engine]["batches"], browser[engine]["sha256"]), (344, DOM), "Browser DOM oracle")
        eq(browser["wasm"]["wasmSha256"], sha(archive[generated+".wasm"]), "Browser oracle artifact")
        dist = [p for p in archive if p.startswith(prefix+"dist/assets/spreadsheet-") and p.endswith(".wasm")]
        eq(len(dist), 1, "Browser Wasm bundle count")
        eq(sha(archive[dist[0]]), sha(archive[generated+".wasm"]), "Browser bundle Wasm")
        if mode != "lean-ready":
            eq(archive[mode+".npm-test.exit"].strip(), b"0", "Web test status")
        base = "native/"+mode+"/"
        build = builds[mode] = aj(base+"build.json")
        eq(build, native_verification["builds"][mode], "Native verification build")
        eq((build["scheduler"], build["flags"], build["delayFusion"], build["tailReplacement"]),
           (4, 11, int(mode == "integrated-dense"), int(mode == "integrated-dense")), "Native profile")
        verify_manifest(build["inputs"], archive.__getitem__, mode+"/")
        verify_manifest(build["binaries"], archive.__getitem__, base)
        report = aj(base+"verification.json")
        eq(report["fixtures"], fixture_hashes, "Native per-mode fixture hash")
        eq(report["builds"], {mode: build}, "Native per-mode build")
        eq(len(report["cases"]), len(CASES), "Native per-mode case count")
        for i, (rows, scenario) in enumerate(CASES):
            name = f"{rows}-{scenario}.bin"
            trace, reset, _ = fixtures[(rows, scenario)]
            expected = {kind: {"scheduler": 4, "flags": 11, "verifiedBatches": len(trace),
                               "verifiedResetBatches": len(reset), "disposed": True} for kind in ("production", "counted")}
            eq(report["cases"][i], {"fixture": name, "results": expected}, "Native per-mode oracle")
            eq(native_verification["cases"][i]["results"][mode], expected, "Native aggregate oracle")

    # Common source inputs for the matched JS and Wasm application.
    for path in archive:
        if path.startswith("lean-ready/web/src/") and "/generated/" not in path:
            for mode in MODES[1:]:
                eq(sha(archive[path]), sha(archive[mode+path.removeprefix("lean-ready")]), "Matched frontend "+path)

    # Capture each distribution independently. Browser JS is local to its bundle.
    values = {}
    def add(order, runtime, bundle, case, engine, metric, sample_values, summary):
        computed = stats(sample_values)
        check_stats(computed, summary, str((order, runtime, bundle, case, engine, metric)))
        values[(order, runtime, bundle, *case, engine, metric)] = computed

    def web_samples(order, runtime, bundle, case, engine, samples, summary):
        trace, _, _ = fixtures[case]
        eq(len(samples), N, "Web warm sample count")
        eq(set(summary), set(METRICS), "Web summary metrics")
        sums = []
        for s in samples:
            totals = s["sum"] if runtime == "browser" else s
            eq(len(s["batches"]), len(trace), "Web batch count")
            for b in s["batches"]:
                for metric in METRICS[:3]:
                    check(math.isfinite(b[metric]) and b[metric] >= 0, "Invalid batch time")
                close(b["core"]+b["bridge"], b["total"], "Batch additive identity")
            for metric in METRICS[:3]:
                close(sum(b[metric] for b in s["batches"]), totals[metric], "Replay sum")
            check(totals["outer"] >= totals["total"]-1e-8, "Outer excludes interval?")
            sums.append(totals)
        for metric in METRICS:
            add(order, runtime, bundle, case, engine, metric, [s[metric] for s in sums], summary[metric])

    log = (raw/"timing-window.log").read_text()
    windows = [stamp(line) for line in log.splitlines() if re.fullmatch(r"\d{4}-\d\d-\d\dT.*", line)]
    eq(len(windows), 3, "Timing window boundaries")
    check(windows[0] < windows[1] < windows[2], "Timing window order")
    eq(log.count("Oracle reports match JS and all selected production/counting Wasm artifacts."), 2, "Timing oracle checks")
    for rows, scenario in CASES:
        eq(log.count(f"Measured {rows}/{scenario}\n"), 2, "Timing case log")
    start_times = {}
    for index, (order, modes) in enumerate(ORDERS.items()):
        eq(tuple((raw/order/"modes.txt").read_text().splitlines()), modes, "Declared order")
        native = rjson(order+"/native.json")
        node = rjson(order+"/node.json")
        browser = {m: rjson(order+"/"+m+".browser.json") for m in modes}
        eq(native["phase"], "time", "Native timing phase")
        eq(native["fixtures"], fixture_hashes, "Native timing fixtures")
        eq(native["builds"], builds, "Native timing builds")
        eq(native["verification"], {m: sha(archive[f"native/{m}/verification.json"]) for m in MODES}, "Native timing oracle hashes")
        meta = node["metadata"]
        eq((meta["names"], meta["warmSamples"], meta["coldSamples"], meta["preconditionReplays"], meta["seed"], meta["visibleRows"]),
           (["js", *modes], N, 0, 3, 2603905697, 12), "Node timing metadata")
        for mode in modes:
            prefix = mode+"/web/"
            generated = prefix+"src/generated/spreadsheet"
            eq(meta["artifacts"][mode], {part: sha(archive[generated+"."+part]) for part in ("mjs", "wasm")}, "Node timing artifacts")
            bm = browser[mode]["metadata"]
            eq((bm["mode"], bm["command"], bm["warmSamples"], bm["preconditionReplays"], bm["seed"], bm["visibleRows"], bm["viewport"], bm["sampler"]),
               (mode, "browser", N, 3, 2603905697, 12, {"width": 1440, "height": 900}, "serial JS/Wasm paired rotation"), "Browser timing metadata")
            eq((bm["wasmSha256"], bm["loaderSha256"], bm["htmlSha256"]),
               (sha(archive[generated+".wasm"]), sha(archive[generated+".mjs"]), sha(archive[prefix+"dist/spreadsheet.html"])), "Browser timing artifacts")
            eq(bm["chromium"], aj(mode+".browser-verification.json")["wasm"]["chromium"], "Chromium version")
        stamps = [stamp(native["startedAt"]), stamp(meta["startedAt"]), *[stamp(browser[m]["metadata"]["startedAt"]) for m in modes]]
        check(windows[index] <= stamps[0] and all(a < b for a,b in zip(stamps, stamps[1:])) and stamps[-1] < windows[index+1], "Serial start timestamps")
        start_times[order] = [s.isoformat() for s in stamps]
        for report in [native, node, *browser.values()]:
            eq(len(report["cases"]), len(CASES), "Timing case count")
        for i, case in enumerate(CASES):
            rows, scenario = case
            trace, reset, _ = fixtures[case]
            c = native["cases"][i]
            eq(c["fixture"], f"{rows}-{scenario}.bin", "Native fixture order")
            eq(tuple(c["order"]), rotate(modes, i), "Native rotation")
            eq(tuple(c["results"]), rotate(modes, i), "Native result insertion order")
            for mode in modes:
                eq(set(c["results"][mode]), {"production"}, "Only production timed")
                r = c["results"][mode]["production"]
                eq((r["scheduler"], r["flags"], r["disposed"]), (4, 11, True), "Native timing profile/disposal")
                for s in r["samples"]:
                    eq(len(s["batchNs"]), len(trace), "Native batch count")
                    check(all(isinstance(v, int) and v >= 0 for v in s["batchNs"]), "Native batch time")
                    eq(sum(s["batchNs"]), s["coreNs"], "Native replay sum")
                add(order, "native", "", case, mode, "core", [s["coreNs"]/1e6 for s in r["samples"]], r["summaryMs"])
            c = node["cases"][i]
            eq((c["rows"], c["scenario"], c["trace"], c["reset"]), (rows, scenario, trace, reset), "Node fixture")
            eq((c["batches"], c["actions"]), (len(trace), sum(map(len, trace))), "Node workload counts")
            eq(tuple(c["engines"]), ("js", *modes), "Node engine order")
            for engine, result in c["engines"].items():
                eq(result["cold"], {"samples": [], "summary": {}}, "No cold timing")
                web_samples(order, "node", "", case, engine, **result["warm"])
            for mode in modes:
                c = browser[mode]["cases"][i]
                eq((c["rows"], c["scenario"], c["trace"], c["reset"]), (rows, scenario, trace, reset), "Browser fixture")
                eq(tuple(c["engines"]), ("js", "wasm"), "Browser paired engines")
                for engine, result in c["engines"].items():
                    web_samples(order, "browser", mode, case, mode if engine == "wasm" else "js", **result)

    # All ratios compare medians or p95s, never pool independent order distributions.
    distributions = []
    ratios = []
    effects = []
    def lookup(order, runtime, case, engine, metric, bundle=""):
        return values[(order, runtime, bundle, *case, engine, metric)]

    def compare(order, runtime, case, metric, num, den, num_bundle="", den_bundle=""):
        a = lookup(order, runtime, case, num, metric, num_bundle)
        b = lookup(order, runtime, case, den, metric, den_bundle)
        for stat in ("median", "p95"):
            ratios.append([order, runtime, *case, metric, num, den, num_bundle, den_bundle, stat,
                           a[stat], b[stat], a[stat]/b[stat] if b[stat] else ""])

    for key, v in values.items():
        distributions.append([*key, N, v["median"], v["p95"]])
        order, runtime, bundle, rows, scenario, engine, metric = key
        if order == "forward":
            other = values[("reverse", *key[1:])]
            for stat in ("median", "p95"):
                effects.append([runtime, bundle, rows, scenario, engine, metric, stat, v[stat], other[stat],
                                other[stat]/v[stat] if v[stat] else ""])
    for order in ORDERS:
        for case in CASES:
            for runtime in ("native", "node", "browser"):
                for metric in ("core",) if runtime == "native" else METRICS:
                    for num, den in ((MODES[1], MODES[0]), (MODES[2], MODES[0]), (MODES[2], MODES[1])):
                        compare(order, runtime, case, metric, num, den,
                                num if runtime == "browser" else "", den if runtime == "browser" else "")
                    if runtime != "native":
                        for mode in MODES:
                            bundle = mode if runtime == "browser" else ""
                            compare(order, runtime, case, metric, mode, "js", bundle, bundle)

    args.output.mkdir(parents=True, exist_ok=False)
    def write(name, header, rows):
        with (args.output/name).open("x", newline="") as f:
            w = csv.writer(f)
            w.writerow(header.split(","))
            w.writerows(rows)
    write("distributions.csv", "order,runtime,bundle,rows,scenario,engine,boundary,warm_samples,median_ms,p95_ms", distributions)
    write("ratios.csv", "order,runtime,rows,scenario,boundary,numerator,denominator,numerator_bundle,denominator_bundle,stat,numerator_ms,denominator_ms,ratio", ratios)
    write("order-effects.csv", "runtime,bundle,rows,scenario,engine,boundary,stat,forward_ms,reverse_ms,reverse_over_forward", effects)
    (args.output/"validation.json").write_text(json.dumps({
        "prepared_members": len(members), "prepared_sha256": sha((bench/"prepared.tar.gz").read_bytes()),
        "raw_files": len(raw_hashes), "raw_sha256": raw_hashes, "fixtures": fixture_hashes,
        "native_verified_cases": 60, "node_oracle": ORACLE, "browser_oracle": DOM,
        "node_events_per_engine_and_phase": 970, "node_lifetimes_per_engine_and_phase": 20,
        "browser_batches_per_engine_and_bundle": 344, "warm_samples_per_distribution": N,
        "distributions": len(distributions), "ratios": len(ratios), "order_effects": len(effects),
        "serial_start_times": start_times,
    }, indent=2)+"\n")
    print(f"Validated {len(members)} archive members, {len(raw_hashes)} raw files, {len(distributions)} distributions, {len(ratios)} ratios; wrote {args.output}")


if __name__ == "__main__":
    main()

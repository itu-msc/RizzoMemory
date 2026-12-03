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
BENCH = HERE
EXPERIMENT = HERE.parent
EXPERIMENTS = EXPERIMENT.parent
MODES = ("integrated-dense-ordinary", "integrated-dense-shortcut", "integrated-dense-interval",
         "integrated-ready-ordinary", "integrated-ready-interval")
COMPARISONS = ((MODES[2], MODES[1]), (MODES[1], MODES[0]), (MODES[2], MODES[0]), (MODES[4], MODES[3]))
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
    raw_names = {"window.log"} | {
        f"{order}/{name}" for order in ORDERS
        for name in ("native.json", "node.json", "modes.txt", "browser-suffix.txt", *(m+".browser.json" for m in MODES))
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
    verify_manifest(manifest(archive["prepared.sha256"]), archive.__getitem__)
    for mode in (*MODES, "lean-ready"):
        verify_manifest(manifest(archive[mode+".sha256"]), archive.__getitem__, mode+"/web/")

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
    count_summary = aj("count-summary.json")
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
        base = "native/"+mode+"/"
        build = builds[mode] = aj(base+"build.json")
        eq(build, native_verification["builds"][mode], "Native verification build")
        eq((build["scheduler"], build["flags"], build["delayFusion"], build["tailReplacement"]),
           (4, 11, int("dense" in mode), int("dense" in mode)), "Native profile")
        # Mode manifests and flags must select the same implementation in both targets.
        wasm_build = aj(mode+"/build.json")
        eq(aj(mode+"/mode.json"), [4, 11], "Wasm runtime mode")
        defines = [] if mode.endswith("ordinary") else ["-DRZ_HEAP_FRONT_ORDER=1", "-DRZ_HEAP_INTERVAL_ACTIVATION="+str(int(mode.endswith("interval")))]
        eq(build["defines"], defines, "Native mode defines")
        eq(wasm_build["defines"], defines, "Wasm mode defines")
        eq(build["profile"], mode.rsplit("-",1)[0], "Native mode profile")
        eq(wasm_build["profile"], build["profile"], "Wasm mode profile")
        patch = sha((EXPERIMENT/"prototype/frontier.patch").read_bytes()) if defines else None
        eq(build["patchSha256"], patch, "Native patch")
        eq(wasm_build["patchSha256"], patch, "Wasm patch")
        eq(wasm_build["nativeBuild"], sha(archive[base+"build.json"]), "Native build binding")
        eq(wasm_build["compilerSha256"], sha(archive["integrated-ready/_build/default/src/bin/main.exe"]), "Compiler binding")
        eq(wasm_build["generatedC"], {p:sha(archive[prefix+".build/"+p]) for p in ("spreadsheet.c", "spreadsheet-counted.c")}, "Generated C binding")
        eq(wasm_build["hostWrapperSha256"], sha(archive[prefix+"frontier-counted-host.c"]), "Counted host")
        eq(build["driverSha256"], sha((EXPERIMENTS/"research-publication/benchmark/native.c").read_bytes()), "Native driver")
        eq(build["hoSha256"], sha((EXPERIMENTS/"ho-auto-policy/ho-auto.h").read_bytes()), "HO policy")
        eq(build["countedDriverSha256"], sha(archive[base+"counted-driver.c"]), "Counted native driver")
        eq(build["counterFields"], wasm_build["counterFields"], "Counter fields")
        for target in (build, wasm_build):
            for kind, cmd in target["commands"].items():
                eq([f for f in cmd if f.startswith(("-DRZ_HEAP_FRONT_ORDER=", "-DRZ_HEAP_INTERVAL_ACTIVATION="))], defines, "Command defines")
                for flag, value in (("SCHEDULER",4), ("DESTINATION",1), ("DEFER_BLOCKS",1), ("STABLE_TAIL",2), ("CHANNEL_HEADS",0), ("DELAY_FUSION",int("dense" in mode)), ("TAIL_REPLACEMENT",int("dense" in mode))):
                    check(f"-DRZ_HEAP_{flag}={value}" in cmd, "Common command flags")
                eq("-DSHEET_INSTRUMENT" in cmd, kind=="counted", "Instrumentation flag")
        verify_manifest(build["inputs"], archive.__getitem__, mode+"/")
        verify_manifest(build["binaries"], archive.__getitem__, base)
        report = aj(base+"verification.json")
        eq(report["fixtures"], fixture_hashes, "Native per-mode fixture hash")
        eq(report["builds"], {mode: build}, "Native per-mode build")
        eq(len(report["cases"]), len(CASES), "Native per-mode case count")
        fields=build["counterFields"]
        eq(fields, verified["counted"][mode]["counterFields"], "Node counter fields")
        node_counts={(r["rows"],r["scenario"]):r for r in verified["counted"][mode]["runtimeStats"]}
        eq(set(node_counts),set(CASES),"Counted Node cases")
        for i, (rows, scenario) in enumerate(CASES):
            name = f"{rows}-{scenario}.bin"
            trace, reset, _ = fixtures[(rows, scenario)]
            expected = {kind: {"scheduler": 4, "flags": 11, "verifiedBatches": len(trace),
                               "verifiedResetBatches": len(reset), "disposed": True} for kind in ("production", "counted")}
            observed=report["cases"][i]
            eq(observed["fixture"], name, "Native per-mode fixture order")
            eq(observed["results"], native_verification["cases"][i]["results"][mode], "Native aggregate oracle binding")
            for kind in expected:
                eq({k:observed["results"][kind][k] for k in expected[kind]}, expected[kind], "Native verification counts/disposal")
            eq(len(observed["results"]["counted"]["runtimeStats"]), len(trace)+1, "Counted snapshots")
            eq(len(observed["results"]["counted"]["verifiedResetRuntimeStats"]), len(reset)+1, "Counted reset snapshots")
            n=observed["results"]["counted"]
            nc=node_counts[rows,scenario]
            eq(len(nc["snapshots"]),len(trace)+1,"Node trace snapshots")
            for field in ("candidate_visits","scan_visits","dependent_edge_visits","order_steps","tree_steps","enqueues","block_activations",*[f for f in fields if f.startswith("activation_") or f=="shortcut_tests"]):
                j=fields.index(field)
                eq([v[j]-n["runtimeStats"][0][j] for v in n["runtimeStats"]],
                   [v[j]-nc["snapshots"][0][j] for v in nc["snapshots"]], "Native / Node count agreement")
            for field in ("live_edges","block_count"):
                j=fields.index(field)
                eq((n["disposedRuntimeStats"][j],nc["disposed"][j]),(0,0),"Counted disposal")
            eq({f:nc["snapshots"][-1][j]-nc["snapshots"][0][j] for j,f in enumerate(fields)
                if f in ("order_steps","tree_steps","block_activations","candidate_visits") or f.startswith("activation_") or f=="shortcut_tests"},
               count_summary[mode][f"{rows}/{scenario}"], "Count summary")

    # Common source inputs, same dense generated C for all dense variants, and
    # unchanged ordinary production modules versus the historical publication.
    for path in archive:
        if path.startswith(MODES[0]+"/web/src/spreadsheet/"):
            for mode in MODES[1:]:
                eq(sha(archive[path]), sha(archive[mode+path.removeprefix(MODES[0])]), "Matched frontend "+path)
    for candidate, ordinary in ((MODES[1], MODES[0]), (MODES[2], MODES[0]), (MODES[4], MODES[3])):
        for path in builds[ordinary]["inputs"]:
            if path not in ("src/runtime/heap_blocks.h", "src/runtime/heap_index.h", "web/frontier-counted-host.c"):
                eq(builds[candidate]["inputs"][path], builds[ordinary]["inputs"][path], "Shared source "+path)
    eq(builds[MODES[1]]["inputs"], builds[MODES[2]]["inputs"], "Shortcut and interval source identity")
    historical = json.loads((EXPERIMENTS/"research-publication/results/spreadsheet/raw/forward/node.json").read_text())
    for mode in (MODES[0], MODES[3]):
        for part, digest in historical["metadata"]["artifacts"][mode.rsplit("-",1)[0]].items():
            eq(sha(archive[mode+"/web/src/generated/spreadsheet."+part]), digest, "Approved ordinary module identity")

    # Capture each distribution independently. Browser JS is local to its bundle.
    values = {}
    samples_by_key = {}
    def add(order, runtime, bundle, case, engine, metric, sample_values, summary):
        computed = stats(sample_values)
        check_stats(computed, summary, str((order, runtime, bundle, case, engine, metric)))
        key=(order, runtime, bundle, *case, engine, metric)
        values[key] = computed
        samples_by_key[key]=sample_values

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

    log = (raw/"window.log").read_text()
    windows = [stamp(line) for line in log.splitlines() if re.fullmatch(r"\d{4}-\d\d-\d\dT.*", line)]
    eq(len(windows), 3, "Timing window boundaries")
    check(windows[0] < windows[1] < windows[2], "Timing window order")
    eq(log.count("Oracle reports match JS and all selected production/counting Wasm artifacts."), 2, "Timing oracle checks")
    for rows, scenario in CASES:
        eq(log.count(f"Measured {rows}/{scenario}\n"), 2, "Timing case log")
    start_times = {}
    for index, (order, modes) in enumerate(ORDERS.items()):
        eq(tuple((raw/order/"modes.txt").read_text().splitlines()), modes, "Declared order")
        check(re.fullmatch(r"frontier-[0-9a-f]{24}", (raw/order/"browser-suffix.txt").read_text().strip()), "Browser suffix")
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
    normalized = []
    paired = []
    def lookup(order, runtime, case, engine, metric, bundle=""):
        return values[(order, runtime, bundle, *case, engine, metric)]

    def compare(order, runtime, case, metric, num, den, num_bundle="", den_bundle=""):
        a = lookup(order, runtime, case, num, metric, num_bundle)
        b = lookup(order, runtime, case, den, metric, den_bundle)
        for stat in ("median", "p95"):
            ratios.append([order, runtime, *case, metric, num, den, num_bundle, den_bundle, stat,
                           a[stat], b[stat], a[stat]/b[stat] if b[stat] else ""])

    for key, v in values.items():
        # With 21 samples, nearest-rank quartiles are the 6th and 16th values.
        raw_values=sorted(samples_by_key[key])
        distributions.append([*key, N, raw_values[0], raw_values[5], v["median"], raw_values[15], v["p95"], raw_values[-1]])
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
                    for num, den in COMPARISONS:
                        compare(order, runtime, case, metric, num, den,
                                num if runtime == "browser" else "", den if runtime == "browser" else "")
                        if runtime == "browser":
                            for stat in ("median", "p95"):
                                a=lookup(order,runtime,case,num,metric,num)[stat]
                                b=lookup(order,runtime,case,den,metric,den)[stat]
                                ja=lookup(order,runtime,case,"js",metric,num)[stat]
                                jb=lookup(order,runtime,case,"js",metric,den)[stat]
                                normalized.append([order,*case,metric,num,den,stat,a,b,ja,jb,(a/ja)/(b/jb) if min(ja,jb,b)>0 else ""])

                    if runtime != "native":
                        for mode in MODES:
                            bundle = mode if runtime == "browser" else ""
                            compare(order, runtime, case, metric, mode, "js", bundle, bundle)
                            if runtime == "browser":
                                a=samples_by_key[(order,runtime,bundle,*case,mode,metric)]
                                b=samples_by_key[(order,runtime,bundle,*case,"js",metric)]
                                vals=sorted(x/y for x,y in zip(a,b) if y>0)
                                paired.append([order,*case,metric,mode,len(vals),statistics.median(vals) if vals else "", vals[math.ceil(.95*len(vals))-1] if vals else ""])


    args.output.mkdir(parents=True, exist_ok=False)
    def write(name, header, rows):
        with (args.output/name).open("x", newline="") as f:
            w = csv.writer(f)
            w.writerow(header.split(","))
            w.writerows(rows)
    write("distributions.csv", "order,runtime,bundle,rows,scenario,engine,boundary,warm_samples,min_ms,q1_ms,median_ms,q3_ms,p95_ms,max_ms", distributions)
    write("ratios.csv", "order,runtime,rows,scenario,boundary,numerator,denominator,numerator_bundle,denominator_bundle,stat,numerator_ms,denominator_ms,ratio", ratios)
    write("order-effects.csv", "runtime,bundle,rows,scenario,engine,boundary,stat,forward_ms,reverse_ms,reverse_over_forward", effects)
    write("browser-normalized.csv", "order,rows,scenario,boundary,numerator,denominator,stat,numerator_wasm_ms,denominator_wasm_ms,numerator_js_ms,denominator_js_ms,normalized_ratio", normalized)
    write("browser-paired-samples.csv", "order,rows,scenario,boundary,mode,nonzero_js_pairs,median_wasm_over_js,p95_wasm_over_js", paired)
    (args.output/"validation.json").write_text(json.dumps({
        "prepared_members": len(members), "prepared_sha256": sha((bench/"prepared.tar.gz").read_bytes()),
        "raw_files": len(raw_hashes), "raw_sha256": raw_hashes, "fixtures": fixture_hashes,
        "native_verified_cases": 100, "node_oracle": ORACLE, "browser_oracle": DOM,
        "node_events_per_engine_and_phase": 970, "node_lifetimes_per_engine_and_phase": 20,
        "browser_batches_per_engine_and_bundle": 344, "warm_samples_per_distribution": N,
        "distributions": len(distributions), "ratios": len(ratios), "order_effects": len(effects), "browser_normalized_ratios":len(normalized), "browser_paired_distributions":len(paired),
        "serial_start_times": start_times,
    }, indent=2)+"\n")
    print(f"Validated {len(members)} archive members, {len(raw_hashes)} raw files, {len(distributions)} distributions, {len(ratios)} ratios; wrote {args.output}")


if __name__ == "__main__":
    main()

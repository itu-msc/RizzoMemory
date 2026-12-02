#!/usr/bin/env python3
"""Count current compiler list modes. Timing is a separate explicit invocation."""
import argparse
import gzip
import importlib.util
import itertools
import json
import os
from pathlib import Path
import re
import statistics
import subprocess
import sys
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.dont_write_bytecode = True

def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module

pc = load("pc", ROOT / "experiments/perceus/bench.py")
stores = load("stores", ROOT / "experiments/perceus-stores/bench.py")
ho = load("ho", ROOT / "experiments/destination-higher-order/run.py")
base = pc.base
once = base.replace_one
sha = base.sha
MODES = ("off", "transfer", "callback", "both")
PERCEUS = ("off", "both-stores")
VARIANTS = tuple(itertools.product(PERCEUS, MODES))
PURE = {f"{k}-{s}": [k, s] for k, s in itertools.product(
    ("append", "reverse", "map-int", "map"), ("unique", "shared"))}
HO = {f"{k}-{density}": [k, a, d, 64]
      for k, (density, a, d) in itertools.product(
          ("list", "map-scan"), (("sparse", 32, 4064), ("dense", 1024, 0),
                                  ("active32", 32, 0), ("dormant4064", 0, 4064)))}
EXTRA = ("pap_alloc", "pap_free", "pap_bytes", "pap_inc", "pap_dec",
         "fused_reset_attempts", "fused_reset_hits", "fused_reset_shared",
         "fused_reset_other", "fused_drop_attempts", "fused_drop_hits",
         "fused_drop_shared", "fused_drop_other", "direct_shared_dec",
         "callback1_calls", "callback1_hits", "callback1_fallbacks",
         "callback2_calls", "callback2_hits", "callback2_fallbacks")

def run(*args, env=None):
    return subprocess.check_output([str(x) for x in args], cwd=ROOT, text=True, env=env)

def read_json(path):
    with (gzip.open(path, "rt") if str(path).endswith(".gz") else Path(path).open()) as stream:
        return json.load(stream)

def write_json(path, data):
    with (gzip.open(path, "wt") if str(path).endswith(".gz") else Path(path).open("w")) as stream:
        json.dump(data, stream, indent=2)
        stream.write("\n")

def unpack(archive, dest):
    dest.mkdir()
    with tarfile.open(archive) as f:
        f.extractall(dest, filter="data")

def runtime(path):
    stores.instrument_runtime(path)
    h = path / "core.h"
    s = h.read_text()
    # Leave the underlying malloc macro at its actual invocation site. The
    # original HO host classifies signal allocations by __FILE__.
    s = once(s, "static inline void *store_malloc(size_t n)", "static inline size_t store_malloc_size(size_t n)")
    s = once(s, "return rz_malloc(n);", "return n;")
    s = once(s, "#define rz_malloc(n) store_malloc(n)", "#define rz_malloc(n) malloc(store_malloc_size(n))")
    s = once(s, "X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse)",
             "X(ordinary_alloc) X(ordinary_free) X(ordinary_reuse) " +
             " ".join(f"X({k})" for k in EXTRA))
    s = once(s, "++pc.raw_inc_pointer;",
             "++pc.raw_inc_pointer; if (obj->header.obj_type == RZ_PARTIAL_APP) ++pc.pap_inc;")
    s = once(s, "++pc.raw_dec_pointer;",
             "++pc.raw_dec_pointer; if (obj->header.obj_type == RZ_PARTIAL_APP) ++pc.pap_dec;")
    s = once(s, "rz_function_t* fun = (rz_function_t*) rz_malloc(size);",
             "++pc.pap_alloc; pc.pap_bytes += size;\n    rz_function_t* fun = (rz_function_t*) rz_malloc(size);")
    s = once(s, "    rz_free(fun);", "    ++pc.pap_free; rz_free(fun);")
    for n in (1, 2):
        marker = f"static inline rz_box_t rz_apply{n}_retained("
        start = s.index(marker)
        end = s.index("\n}", start) + 2
        fn = s[start:end]
        fn = once(fn, f"rz_fun *fn = rz_retained_exact(f, {n});",
                  f"++pc.callback{n}_calls;\n    rz_fun *fn = rz_retained_exact(f, {n});")
        fn = once(fn, "if (fn)\n        return fn(", f"if (fn) {{\n        ++pc.callback{n}_hits;\n        return fn(")
        fn = once(fn, "    rz_refcount_inc_box(f);",
                  f"    }}\n    ++pc.callback{n}_fallbacks;\n    rz_refcount_inc_box(f);")
        s = s[:start] + fn + s[end:]
    h.write_text(s)

def instrument(source, dest):
    # Existing RC profiler observes actual box calls and generic transfers.
    metadata = stores.instrument_generated(source, dest)
    s = dest.read_text()
    # Direct fused shared decrements bypass the generic runtime. Record the
    # raw operation, not a fictitious box call. Direct drop free is not an
    # RC decrement (the transferred owner's header is set to zero).
    s, n = re.subn(r"(?m)^(\s*)(--rz_fused_owner_\d+->header\.refcount;)$",
                   r"\1++pc.direct_shared_dec; ++pc.raw_dec_pointer;\n\1\2", s)
    metadata["direct_shared_decrement_sites"] = n
    # Attribute fused outcomes to the actual emitted branches.
    # The final compiler emission is checked below; avoid silently dropping
    # any direct mutation or free even if formatting changes.
    lines = s.splitlines()
    out = []
    owner = None
    kind = None
    depth = None
    for i, line in enumerate(lines):
        m = re.match(r"( +)rz_object_t \*(rz_fused_owner_\d+)\s*=", line)
        if m:
            owner = m[2]
            depth = len(m[1])
            # The branch ends at the first closing brace of the guard.
            end = next(j for j in range(i+1, len(lines)) if lines[j] == " " * depth + "}")
            block = "\n".join(lines[i:end+1])
            kind = "drop" if f"rz_free({owner});" in block else "reset"
            out.append(" "*depth + f"++pc.fused_{kind}_attempts;")
        out.append(line)
        if owner:
            pfx = " " * (len(line) - len(line.lstrip()) + 4)
            if re.search(r"if \(.*" + owner + r"->header.refcount == 1\)", line):
                out.append(pfx + f"++pc.fused_{kind}_hits;")
            if f"--{owner}->header.refcount;" in line:
                out.insert(-1, " " * (len(line)-len(line.lstrip())) + f"++pc.fused_{kind}_shared;")
            if line == " "*depth + "} else {":
                out.append(pfx + f"++pc.fused_{kind}_other;")
            if f"rz_free({owner});" in line:
                out.insert(-1, " " * (len(line)-len(line.lstrip())) + "++pc.ordinary_free;")
            if i == end:
                owner = None
    dest.write_text("\n".join(out)+"\n")
    return metadata

def cleanup(before, after):
    for alloc, free in (("ordinary_alloc", "ordinary_free"), ("pap_alloc", "pap_free")):
        assert before[alloc] + after[alloc] == before.get(free, 0) + after[free], (alloc, before, after)

def check_profile(profile):
    c = profile["counts"]
    for k in (1, 2):
        assert c[f"callback{k}_calls"] == c[f"callback{k}_hits"] + c[f"callback{k}_fallbacks"]
    for k in ("reset", "drop"):
        assert c[f"fused_{k}_attempts"] == sum(c[f"fused_{k}_{t}"] for t in ("hits", "shared", "other")), c
    assert c["direct_shared_dec"] == c["fused_reset_shared"] + c["fused_drop_shared"], c
    assert c["raw_dec_pointer"] >= c["box_dec_pointer"] + c["direct_shared_dec"]
    return c

def pure_host(source, target):
    s = source.read_text()
    s = once(s, "    pc_clear();", '    printf("{\\"setup\\":"); dp_print();\n    pc_clear();')
    s = once(s, 'printf("{\\"profile\\":");', 'printf(",\\"profile\\":");')
    s = once(s, '    printf(",\\"digest\\":', '    printf(",\\"teardown\\":"); dp_print();\n    printf(",\\"digest\\":')
    target.write_text(s)

def ho_host(source, target):
    s = once(source.read_text(), "assert(active && events);", "assert((active || idle) && events);")
    target.write_text(s)

def ho_count_host(source, target):
    s = once(source.read_text(), '    printf("}");\n}', r'''    printf(",\"scan_visits\":%" PRIu64 ",\"candidate_visits\":%" PRIu64,
           rz_heap_stats.scan_visits, rz_heap_stats.candidate_visits);
    printf(",\"profile\":"); dp_print();
    printf("}");
}''')
    target.write_text(s)

def compare(row, ref):
    assert row["digest"] == ref["digest"], (row["digest"], ref["digest"])
    for key in ("event_digests", "kind", "active", "idle", "event_count"):
        if key in ref:
            assert row[key] == ref[key], key
    for phase in ("setup", "events", "teardown"):
        for key in ("signals", "heap_signals") + (("live_edges",) if phase == "teardown" else ()):
            if key in ref.get(phase, {}) and key in row.get(phase, {}):
                assert row[phase][key] == ref[phase][key], (phase, key)

def validate(row, group, argv, dest):
    if group == "pure":
        setup = check_profile(row["setup"])
        check_profile(row["profile"])
        cleanup(setup, check_profile(row["teardown"]))
    else:
        for phase in ("setup", "events", "teardown"):
            check_profile(row[phase]["profile"])
        cleanup({"ordinary_alloc": 0, "pap_alloc": 0}, row["teardown"]["profile"]["counts"])
        assert row["step_ns"] == 0
        row["events_delta"] = base.delta(row["events"], row["setup"])
        if group == "ho":
            ho.verify(row, argv, dest)
        else:
            assert row["teardown"]["signals"] == 0

def prepare(group, tmp):
    if group == "pure":
        d = tmp / "linked"
        unpack(HERE / "baseline/linked-code.tar.gz", d)
        fixtures = []
        for name, src, pinned in (("perceus", "perceus-model.rizz", d/"perceus"),
                                  ("perceus-stores", "model.rizz", d)):
            p = tmp / name
            p.mkdir()
            original = ROOT / "experiments" / name
            driver = original / "driver.c"
            pure_host(driver, p/"count.c")
            for n, h in (("perceus", "pure_oracles.h"), ("perceus-stores", "store_oracles.h")):
                (p/h).write_text((ROOT/"experiments"/n/"driver.c").read_text().split("int main(",1)[0])
            fixtures.append((name, d/src, p/"count.c", original/"timing_driver.c", p,
                             {m:pinned/f"eager-{m}"/"model.c" for m in PERCEUS}, PURE))
        return fixtures
    if group == "reactive":
        d = tmp / "archive"
        unpack(HERE / "baseline/borrowed-feasibility.tar.gz", d)
        ref = json.load(gzip.open(HERE/"baseline/dashboard.json.gz"))
        driver = d/"archive/experiments/combined-frame/app-driver.c"
        return [("dashboard", d/"model.rizz", driver, driver, d,
                 {"both-stores":d/"model.c"}, ref["case_arguments"])]
    d = tmp / "ho"
    d.mkdir()
    source = ROOT/"experiments/destination-higher-order"
    ho_host(source/"host.c", d/"host.c")
    ho_count_host(d/"host.c", d/"count.c")
    unpack(source/"timing-generated-evidence.tar.gz", d/"pinned")
    return [("higher-order", source/"model.rizz", d/"count.c", d/"host.c", d,
             {"off":d/"pinned/model.c"}, HO)]

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("group", choices=("pure", "reactive", "ho"))
    p.add_argument("--compiler", type=Path, default=ROOT/"_build/default/src/bin/main.exe")
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--timing", action="store_true")
    p.add_argument("--counts", type=Path)
    p.add_argument("--cpu", type=int)
    p.add_argument("--pairs", type=int, default=12)
    p.add_argument("--case", action="append", help="Select a timing case (repeatable)")
    p.add_argument("--pair", action="append", help="Select a timing pair by exact LEFT=RIGHT name (repeatable)")
    p.add_argument("--scheduler", type=int, choices=(0,4), help="Limit HO timing to one scheduler")
    p.add_argument("--iterations", type=int, default=2048)
    p.add_argument("--batch", type=int, default=256)
    a = p.parse_args()
    if a.timing and (a.counts is None or a.cpu not in os.sched_getaffinity(0) or a.pairs < 2 or a.pairs % 2):
        p.error("Timing needs --counts, allowed --cpu, and positive even --pairs")
    if not a.timing and (a.case or a.pair or a.scheduler is not None):
        p.error("Case/pair/scheduler selectors apply only to timing")
    if a.scheduler is not None and a.group != "ho":
        p.error("--scheduler is only for HO")
    a.compiler = a.compiler.resolve()
    if a.output.exists():
        p.error("Use a new output path")
    env = {k:v for k,v in os.environ.items() if not k.startswith("RIZZO_")}
    result = {"group":a.group, "timing":a.timing, "revision":run("git","rev-parse","HEAD").strip(),
              "compiler_sha256":sha(a.compiler), "script_sha256":sha(Path(__file__)),
              "runtime_hashes":{p.name:sha(p) for p in sorted((ROOT/"src/runtime").glob("*.h"))},
              "cc":run("gcc","--version").splitlines()[0], "generated":{}, "cases":{},
              "timing_options": {"cpu":a.cpu,"pairs":a.pairs,"iterations":a.iterations,"batch":a.batch,
                                 "cases":a.case,"comparisons":a.pair,"scheduler":a.scheduler}}
    ref = read_json(a.counts) if a.timing else None
    dashboard_ref = read_json(HERE/"baseline/dashboard.json.gz") if a.group=="reactive" else None
    pure_ref = {"perceus": read_json(HERE/"baseline/pure.json.gz")["cases"],
                "perceus-stores": read_json(HERE/"baseline/linked-counts.json.gz")} if a.group=="pure" else None
    ho_ref = json.loads((ROOT/"experiments/destination-higher-order/counts.json").read_text()) if a.group=="ho" else None
    if ref:
        for k in ("group","compiler_sha256","script_sha256","runtime_hashes","cc"):
            assert result[k] == ref[k], k
        assert not ref["timing"]
    seen_pairs = set()
    def measure(name, case, argv, bins, left_cfg, left, right_cfg, right, comparison):
        seen_pairs.add(comparison)
        labels = (left, right) if left_cfg == right_cfg else (left_cfg+":"+left,right_cfg+":"+right)
        keys = dict(zip(labels, ((left_cfg,left),(right_cfg,right))))
        samples = {k:[] for k in labels}
        orders = []
        for rep in range(a.pairs):
            order = labels if rep%2 == 0 else labels[::-1]
            orders.append(order)
            for label in order:
                cfg,key = keys[label]
                args = [*argv,a.iterations,a.batch] if a.group=="pure" else argv
                row = json.loads(run("taskset","-c",a.cpu,bins[cfg,key],*args))
                compare(row,ref["cases"][name][cfg+"/"+case][key])
                ns = row["transform_ns" if a.group=="pure" else "step_ns"]
                assert ns > 0
                samples[label].append(ns)
        ratios = [r/l for l,r in zip(samples[labels[0]],samples[labels[1]])]
        return {"samples_ns":samples,"orders":orders,"ratios":ratios,
                "median_ratio":statistics.median(ratios)}
    with tempfile.TemporaryDirectory(prefix="rizzo-list-matrix-") as td:
        tmp = Path(td)
        if not a.timing:
            runtime(tmp/"runtime")
        for name, source, count_driver, time_driver, includes, pinned, cases in prepare(a.group, tmp):
            result["generated"][name] = {}
            result["cases"][name] = {}
            bins = {}
            if a.case:
                assert set(a.case) <= set(cases), (a.case,list(cases))
                cases = {k:v for k,v in cases.items() if k in a.case}
            configs = tuple(itertools.product((0,4), ("direct","ho"))) if a.group=="ho" else ((4,"off"),)
            if a.scheduler is not None:
                configs = tuple(c for c in configs if c[0] == a.scheduler)
            for perceus, mode in VARIANTS:
                key = f"{perceus}/{mode}"
                d = tmp / (name + "-" + perceus + "-" + mode)
                d.mkdir()
                cmd = [a.compiler, "--reuse-mode", "eager", "--perceus", perceus,
                       "--overwrite-stdpath", ROOT/"src/stdlib", source]
                run(*cmd,"--list-performance",mode,"-o",d/"model",env=env)
                model = d/"model.c"
                row = {"source_sha256":sha(source),"c_sha256":sha(model),
                       "count_driver_sha256":sha(count_driver),"time_driver_sha256":sha(time_driver)}
                if mode == "off":
                    run(*cmd,"-o",d/"default",env=env)
                    row["default_matches_off"] = (d/"default.c").read_bytes() == model.read_bytes()
                    assert row["default_matches_off"], (name,key)
                    if perceus in pinned:
                        row["pinned_sha256"] = sha(pinned[perceus])
                        row["pinned_matches_off"] = row["pinned_sha256"] == row["c_sha256"]
                        if a.group == "reactive":
                            # The retained dashboard C used both, not both-stores.
                            normalized = re.sub(
                                r"rz_reuse_object_preserving\((rz_unbox_ptr\(\w+\), \d+, \d+, )UINT64_C\(0x[0-9a-f]+\), ",
                                r"rz_reuse_object(\1", model.read_text())
                            row["pinned_matches_after_store_normalization"] = normalized == pinned[perceus].read_text()
                            assert row["pinned_matches_after_store_normalization"]
                        elif a.group == "ho":
                            # Final HO Council tightened only the preprocessor guard.
                            normalized = model.read_text().replace(
                                "#if defined(RZ_HEAP_DESTINATION) && defined(RZ_HEAP_DESTINATION_HO) && RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO",
                                "#if RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO", 1)
                            row["pinned_matches_after_guard_normalization"] = normalized == pinned[perceus].read_text()
                            assert row["pinned_matches_off"] or row["pinned_matches_after_guard_normalization"]
                        else:
                            assert row["pinned_matches_off"], (name,key)
                    elif a.group=="reactive":
                        row["pinned_sha256"] = dashboard_ref["generated"]["eager-off"]["c_sha256"]
                        row["pinned_matches_off"] = row["pinned_sha256"] == row["c_sha256"]
                        assert row["pinned_matches_off"]
                row["oracle_hashes"] = {h.name:sha(h) for h in sorted(includes.glob("*oracles.h"))}
                if ref:
                    assert row["oracle_hashes"] == ref["generated"][name][key]["oracle_hashes"]
                    assert row["c_sha256"] == ref["generated"][name][key]["c_sha256"]
                    assert row["time_driver_sha256"] == ref["generated"][name][key]["time_driver_sha256"]
                else:
                    (d/"counted").mkdir()
                    row["sites"] = instrument(model,d/"counted/model.c")
                result["generated"][name][key] = row
                for scheduler, dest in configs:
                    cfg = f"s{scheduler}-{dest}"
                    exe = d/cfg
                    flags = ["-std=c11", "-O3" if a.timing else "-O2",
                             f"-DRZ_HEAP_SCHEDULER={scheduler}",
                             f"-DRZ_HEAP_DESTINATION={int(dest != 'off')}",
                             f"-DRZ_HEAP_DESTINATION_HO={int(dest == 'ho')}",
                             "-DRZ_HEAP_DEFER_BLOCKS=0","-DRZ_HEAP_STABLE_TAIL=0","-DRZ_HEAP_CHANNEL_HEADS=0"]
                    if not a.timing:
                        flags += ["-DDP_PROFILE","-DRZ_HEAP_STATS"]
                        if a.group=="ho":
                            flags += ["-DDH_COUNT"]
                    run("gcc",*flags,"-I"+str(d if a.timing else d/"counted"),
                        "-I"+str(ROOT/"src/runtime" if a.timing else tmp/"runtime"),
                        "-I"+str(includes),time_driver if a.timing else count_driver,"-o",exe,"-lm")
                    bins[cfg,key] = exe
            for scheduler,dest in configs:
                cfg = f"s{scheduler}-{dest}"
                for case, argv in cases.items():
                    casekey = cfg+"/"+case
                    rows = {}
                    result["cases"][name][casekey] = rows
                    if not a.timing:
                        for perceus,mode in VARIANTS:
                            key = f"{perceus}/{mode}"
                            row = json.loads(run(bins[cfg,key],*argv))
                            validate(row,a.group,argv,dest)
                            if rows: compare(row,next(iter(rows.values())))
                            if scheduler != configs[0][0] or dest != configs[0][1]:
                                compare(row,result["cases"][name][f"s{configs[0][0]}-{configs[0][1]}/{case}"][key])
                            if a.group=="reactive":
                                compare(row,dashboard_ref["cases"][case]["eager-both"])
                            if mode=="off" and a.group in ("pure","reactive"):
                                prior_mode = "eager-"+("both" if perceus=="both-stores" else perceus)
                                if a.group=="pure":
                                    old = pure_ref[name][case][prior_mode] if name=="perceus" else pure_ref[name]["eager-"+perceus][case]
                                    compare(row,old)
                                    phases = [(row["profile"],old["profile"])]
                                else:
                                    old = dashboard_ref["cases"][case][prior_mode]
                                    phases = [(row[p]["profile"],old[p]["profile"]) for p in ("setup","events","teardown")]
                                for live, prior in phases:
                                    for counter in ("raw_inc_pointer","raw_dec_pointer","ordinary_alloc","ordinary_free","ordinary_reuse"):
                                        assert live["counts"][counter]==prior["counts"][counter], (name,case,key,counter)
                                row["pinned_rc_allocation_digest_match"] = True
                            if a.group=="ho" and f"s{scheduler}-{case}" in ho_ref["results"]:
                                prior = ho_ref["results"][f"s{scheduler}-{case}"][dest]
                                compare(row,prior)
                                if key=="off/off":
                                    assert row["event_delta"] == prior["event_delta"], (case,key,row["event_delta"],prior["event_delta"])
                                    row["pinned_ho_event_delta_match"] = True
                            rows[key] = row
                    else:
                        # Every comparison is an adjacent serial AB/BA pair.
                        pairs = [(f"{perceus}/off",f"{perceus}/{mode}") for perceus in PERCEUS for mode in MODES[1:]]
                        pairs += [("off/off","both-stores/off"),("off/off","both-stores/both")]
                        for left,right in pairs:
                            comparison = f"{left}={right}"
                            if a.pair and comparison not in a.pair:
                                continue
                            rows[comparison] = measure(name,case,argv,bins,cfg,left,cfg,right,comparison)
                    print(name, casekey, "passed", flush=True)
            if a.timing and a.group == "ho":
                for scheduler in sorted({s for s,_ in configs}):
                    for case,argv in cases.items():
                        rows = {}
                        for key in ("off/off","both-stores/off","both-stores/both"):
                            comparison = f"direct:{key}=ho:{key}"
                            if a.pair and comparison not in a.pair:
                                continue
                            rows[comparison] = measure(name,case,argv,bins,f"s{scheduler}-direct",key,
                                                       f"s{scheduler}-ho",key,comparison)
                        result["cases"][name][f"s{scheduler}-direct-vs-ho/{case}"] = rows
        if a.pair:
            assert set(a.pair) == seen_pairs, (a.pair,seen_pairs)
    assert sha(a.compiler)==result["compiler_sha256"], "Compiler changed during run"
    assert result["runtime_hashes"] == {p.name:sha(p) for p in sorted((ROOT/"src/runtime").glob("*.h"))}, "Runtime changed during run"
    write_json(a.output,result)

if __name__ == "__main__":
    main()

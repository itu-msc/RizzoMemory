#!/usr/bin/env python3
"""Compare pinned flag-off compilers. Keep raw and normalized preprocessor hashes."""
import difflib, gzip, hashlib, itertools, json, os, re, subprocess
from pathlib import Path

HERE = Path(__file__).resolve().parent
repo = HERE.parents[2]
scratch = Path((HERE / "scratch-path.txt").read_text().strip())
roots = {r: scratch / r for r in ("07cd286", "7f8980f", "966f97f")}
env = {k: v for k, v in os.environ.items() if not k.startswith("RIZZO_")}
report = {"commands": [], "raw": [], "preprocessed": [], "sources": {}}
def sha(b): return hashlib.sha256(b).hexdigest()
def run(rev, argv):
    p = subprocess.run(argv, cwd=roots[rev], env=env, capture_output=True)
    report["commands"].append(dict(rev=rev, argv=argv, exit=p.returncode, stderr=p.stderr.decode(errors="replace"), stdout_sha256=sha(p.stdout)))
    assert p.returncode == 0 and not p.stderr, (argv, p.stderr.decode())
    return p.stdout
def normalize(data):
    # Only diagnostic source line numbers can change when guarded C is added.
    data = re.sub(rb'(__assert_fail\s*\("[^"\n]*",\s*"[^"\n]*",\s*)\d+', rb'\g<1>LINE', data)
    data = re.sub(rb'(fprintf\((?:stderr|\(stderr\)), "Rizzo Runtime error at \(%s, %d\): unexpected tag %d", "[^"\n]*",\s*)\d+',rb'\g<1>LINE',data)
    return data
def strip_metadata(data):
    # Strip only the two exact compiler-emitted preprocessor blocks when the
    # corresponding new runtime flag is off.
    data = re.sub(rb'#if defined\(RZ_HEAP_DELAY_FUSION\) && RZ_HEAP_DELAY_FUSION\n#define RZ_DELAY_FUSION_METADATA 1\n#endif\n', b'', data)
    data = re.sub(rb'#if defined\(RZ_HEAP_DELAY_FUSION\) && RZ_HEAP_DELAY_FUSION\nstatic rz_fun \*rz_delay_fusion_target\(rz_fun \*fn\) \{\n(?:    if \(fn == \w+\) return \w+;\n)*    return NULL;\n\}\n#endif\n', b'', data)
    return data
def save_diff(name, a, b):
    (HERE / (name + ".diff")).write_text("".join(difflib.unified_diff(a.decode().splitlines(True), b.decode().splitlines(True), fromfile="baseline", tofile="integrated")))
def generate(rev, fixture, flags):
    out = roots[rev] / "compare-out"
    out.mkdir(exist_ok=True)
    run(rev, ["_build/default/src/bin/main.exe", *flags, *(["--scalar-continuations","off"] if rev=="07cd286" else []), fixture, "-o", "compare-out/model"])
    return (out / "model.c").read_bytes()
fixtures = [
    "web/spreadsheet.rizz", "web/todo.rizz", "examples/simple.rizz", "examples/reuse.rizz",
    "src/test/scheduler_model.rizz", "experiments/destination-passing/destination-test.rizz",
    "experiments/perceus/regression.rizz", "experiments/scalar-continuations/regression/model.rizz",
    "experiments/tail-replacement/regression/model.rizz", "experiments/continuation-allocation/regression/regression.rizz",
]
try:
    # Shared exact inputs from 07cd286; do not change either prior compiler
    # or its own runtime / stdlib.
    for fixture in fixtures:
        data = subprocess.check_output(["git", "-C", str(repo), "show", "07cd286:" + fixture])
        report["sources"][fixture] = sha(data)
        for p in roots.values():
            f = p / "comparison-fixtures" / fixture
            f.parent.mkdir(parents=True, exist_ok=True)
            f.write_bytes(data)
        # 4 list/typed combinations for all fixtures, plus the original
        # scalar regression's complete reuse/Perceus/typed matrix.
        settings = list(itertools.product(("off","both"), ("off","int"), ("eager",), ("off",)))
        if fixture.endswith("scalar-continuations/regression/model.rizz"):
            settings += list(itertools.product(("both",), ("off","int"), ("eager","drop-guided","hybrid","disabled"), ("off","drop","immediate","both","drop-stores","both-stores")))
        for listperf, typed, reuse, perceus in dict.fromkeys(settings):
            flags = ["--list-performance",listperf,"--typed-backend",typed,"--reuse-mode",reuse,"--perceus",perceus]
            variant = dict(fixture=fixture, flags=flags)
            sources = {r: generate(r, "comparison-fixtures/" + fixture, flags) for r in roots}
            for rev in ("7f8980f","966f97f"):
                a,b = sources[rev], sources["07cd286"]
                row = dict(variant, reference=rev, old_sha256=sha(a), new_sha256=sha(b), raw_identical=a==b, metadata_stripped_identical=a==strip_metadata(b))
                report["raw"].append(row)
                if not row["metadata_stripped_identical"]:
                    save_diff("raw-first-failure",a,strip_metadata(b))
                    raise AssertionError(row)
            for config in ("defaults", "explicit-off", "ready-off", "scan-off"):
                ccflags = ["gcc", "-E", "-P", "-Werror=undef", "-I","src/runtime"]
                if config in ("ready-off","scan-off"):
                    ccflags += ["-DRZ_HEAP_STATS", "-DRZ_HEAP_DESTINATION=1", "-include","experiments/ho-auto-policy/ho-auto.h"]
                    if config=="ready-off": ccflags += ["-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DEFER_BLOCKS=1","-DRZ_HEAP_STABLE_TAIL=2"]
                pp = {}
                for r in roots:
                    newflags = ["-DRZ_HEAP_DELAY_FUSION=0","-DRZ_HEAP_TAIL_REPLACEMENT=0"] if r=="07cd286" and config != "defaults" else []
                    pp[r] = run(r, [*ccflags, *newflags, "compare-out/model.c"])
                for rev in ("7f8980f","966f97f"):
                    a,b = pp[rev], pp["07cd286"]
                    na,nb = normalize(a),normalize(b)
                    row = dict(variant, config=config, reference=rev, old_sha256=sha(a), new_sha256=sha(b), old_normalized_sha256=sha(na), new_normalized_sha256=sha(nb), raw_identical=a==b, normalized_identical=na==nb)
                    report["preprocessed"].append(row)
                    if na != nb:
                        save_diff("preprocess-first-failure",na,nb)
                        raise AssertionError(row)
        print("PASS", fixture, flush=True)
    report["status"] = "PASS"
finally:
    (HERE/"compare.json.gz").write_bytes(gzip.compress(json.dumps(report,indent=2).encode(),mtime=0))

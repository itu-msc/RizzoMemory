#!/usr/bin/env python3
"""Non-timed manual retained-callback variants of archived compiler output."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tarfile
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
ARCHIVE = HERE / "baseline/linked-code.tar.gz"
HELPER = HERE / "callback-feasibility.inc"
DRIVER = HERE / "callback-feasibility-oracles.c"
FIXTURES = ("perceus", "perceus-stores")
POLICIES = ("eager", "drop-guided", "hybrid")
MODES = ("off", "drop", "both-stores")

MAP = re.compile(
    r"(?m)^        rz_refcount_inc_box\((\w+)\);\n"
    r"        rz_box_t (\w+) = rz_apply1\(rz_unbox_ptr\(\1\), (\w+)\);$")
FOLD = re.compile(
    r"(?m)^        rz_refcount_inc_box\((\w+)\);\n"
    r"        rz_box_t (\w+) = rz_apply1\(rz_unbox_ptr\(\1\), (\w+)\);\n"
    r"        rz_box_t (\w+) = rz_apply1\(rz_unbox_ptr\(\2\), (\w+)\);$")

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def run(*args):
    return subprocess.check_output([str(x) for x in args], cwd=ROOT, text=True)

def read_fn(source, name):
    match = re.search(r"(?ms)^rz_box_t rizz_" + name + r"\([^\n]*\) \{\n.*?^\}", source)
    assert match, name
    return match

def patch(source, rc):
    evidence = {}
    for name, pattern in (("list_map", MAP), ("list_fold", FOLD)):
        fn = read_fn(source, name)
        matches = list(pattern.finditer(fn[0]))
        assert len(matches) == 1, name
        match = matches[0]
        body = re.search(r"(?ms)^fun " + name + r"\(.*?(?=\n\n)", rc)
        assert body
        seq = re.search(r"(?m)^       inc (\w+);\n       let (\w+) = \1 (\w+) in\n"
                        + (r"       let (\w+) = \2 (\w+) in\n" if name == "list_fold" else ""), body[0])
        assert seq
        assert tuple("rizz_" + x for x in seq.groups()) == match.groups()
        if name == "list_map":
            f, result, a = match.groups()
            replacement = f"        rz_box_t {result} = rz_apply1_retained({f}, {a});"
        else:
            f, p, a, result, b = match.groups()
            assert not re.search(r"\b" + p + r"\b", fn[0][match.end():])
            assert not re.search(r"\b" + seq[2] + r"\b", body[0][seq.end():])
            replacement = f"        rz_box_t {result} = rz_apply2_retained({f}, {a}, {b});"
        evidence[name] = {
            "c_line": source.count("\n", 0, fn.start() + match.start()) + 1,
            "c": match[0], "rc_line": rc.count("\n", 0, body.start()+seq.start())+1,
            "rc": seq[0], "replacement": replacement
        }
    # Replace the exact sites in reverse source order so recorded lines refer to
    # original C and no other generated region changes.
    for name, pattern in (("list_map", MAP), ("list_fold", FOLD)):
        fn = read_fn(source, name)
        patched = pattern.sub(lambda _: evidence[name]["replacement"], fn[0], count=1)
        source = source[:fn.start()] + patched + source[fn.end():]
    assert source.startswith('#include "rizzo.h"\n')
    return source.replace('#include "rizzo.h"\n', '#include "rizzo.h"\n#include "callback-feasibility.inc"\n', 1), evidence

def count_runtime(folder):
    shutil.copytree(ROOT / "src/runtime", folder)
    # Only the disposable count copy of the runtime is edited.
    allocation = folder / "allocation.h"
    s = allocation.read_text()
    old = "#define rz_malloc(size) malloc(size)\n#define rz_free free"
    assert s.count(old) == 1
    allocation.write_text(s.replace(old, """#include <stdint.h>
static uint64_t cb_allocs, cb_bytes, cb_frees, cb_paps, cb_pap_bytes, cb_pap_inc, cb_pap_dec;
static inline void *cb_malloc(size_t n) {
    ++cb_allocs; cb_bytes += n; return malloc(n);
}
static inline void cb_free(void *p) {
    if (p) ++cb_frees;
    free(p);
}
#define rz_malloc(size) cb_malloc(size)
#define rz_free cb_free"""))
    core = folder / "core.h"
    s = core.read_text()
    for old, new in (
        ("if (obj) obj->header.refcount++;",
         "if (obj && obj->header.obj_type == RZ_PARTIAL_APP) ++cb_pap_inc;\n    if (obj) obj->header.refcount++;"),
        ("rz_refcount_t new_count = --obj->header.refcount;",
         "if (obj->header.obj_type == RZ_PARTIAL_APP) ++cb_pap_dec;\n    rz_refcount_t new_count = --obj->header.refcount;"),
        ("rz_function_t* fun = (rz_function_t*) rz_malloc(size);",
         "++cb_paps; cb_pap_bytes += size;\n    rz_function_t* fun = (rz_function_t*) rz_malloc(size);"),
    ):
        assert s.count(old) == 1, old
        s = s.replace(old, new)
    core.write_text(s)

def validate(base, fast):
    assert len(base) == len(fast) == 18
    for b, f in zip(base, fast):
        key = b["case"]
        assert (key, b["shared"], b["effects"]) == (f["case"], f["shared"], f["effects"])
        if key in ("map-exact", "generated-map-int"):
            assert b["pap_inc"] - f["pap_inc"] == b["pap_dec"] - f["pap_dec"] == 64
            for k in ("allocs", "bytes", "frees", "paps", "pap_bytes"):
                assert b[k] == f[k], (key, k, b, f)
        elif key in ("fold-exact", "generated-fold-int"):
            assert b["paps"] - f["paps"] == b["allocs"] - f["allocs"] == b["frees"] - f["frees"] == 64
            assert b["pap_bytes"] - f["pap_bytes"] == b["bytes"] - f["bytes"] > 0
            assert b["pap_inc"] - f["pap_inc"] == 64
            assert b["pap_dec"] - f["pap_dec"] == 128
        else:
            assert b == f, (key, b, f)

def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--fixtures", nargs="+", choices=FIXTURES, default=FIXTURES)
    p.add_argument("--policies", nargs="+", choices=POLICIES, default=POLICIES)
    p.add_argument("--modes", nargs="+", choices=MODES, default=MODES)
    p.add_argument("--destination", nargs="+", type=int, choices=(0,1), default=(0,))
    p.add_argument("--sanitize", action="store_true")
    a = p.parse_args()
    result = {
        "archive_sha256": sha(ARCHIVE), "driver_sha256": sha(DRIVER),
        "helper_sha256": sha(HELPER), "cc": run("gcc","--version").splitlines()[0],
        "runtime_hashes": {str(p.relative_to(ROOT)): sha(p) for p in sorted((ROOT / "src/runtime").glob("*.h"))},
        "builds": {}
    }
    with tempfile.TemporaryDirectory(prefix="rizzo-callback-") as temp:
        d = Path(temp)
        with tarfile.open(ARCHIVE) as f:
            f.extractall(d, filter="data")
        runtime = d / "runtime"
        count_runtime(runtime)
        for fixture in a.fixtures:
            for policy in a.policies:
                for mode in a.modes:
                    folder = d / ("perceus" if fixture == "perceus" else "") / f"{policy}-{mode}"
                    model, rc = folder/"model.c", folder/"rc.plain.txt"
                    source = model.read_text()
                    patched, evidence = patch(source,rc.read_text())
                    heavy = read_fn(source,"dp_heavy")[0]
                    fold_callback = re.search(r"rz_box_t (\w+) = rz_lift_c_fun\((\w+), 2, \(rz_box_t\[\]\)\{\}, 0\);\n"
                                              r"    rz_box_t \w+ = rz_lift_c_fun\(rizz_list_fold, 3, \(rz_box_t\[\]\)\{\1, rz_make_int\(0\)\}, 2\);",heavy)
                    assert fold_callback, fixture
                    for dest in a.destination:
                        key = f"{fixture}/{policy}/{mode}/destination-{dest}"
                        row = {"source_sha256":sha(model),"rc_sha256":sha(rc),"evidence":evidence,
                               "generated_fold_callback":fold_callback[2], "counts":{}}
                        for variant, code in (("baseline",source),("retained",patched)):
                            out = d/"variant"
                            out.mkdir(exist_ok=True)
                            (out/"model.c").write_text(code)
                            exe = out/"probe"
                            args = ["gcc","-std=c11","-DRZ_HEAP_SCHEDULER=4",f"-DRZ_HEAP_DESTINATION={dest}",
                                    "-DCB_GENERATED_FOLD="+fold_callback[2],"-I"+str(out),"-I"+str(HERE),
                                    "-I"+str(runtime)]
                            flags = (["-O1","-g","-fsanitize=address,undefined","-fno-omit-frame-pointer","-no-pie"]
                                     if a.sanitize else ["-O3"])
                            run(*args,*flags,DRIVER,"-o",exe,"-lm")
                            row["counts"][variant] = [json.loads(line) for line in run(exe).splitlines()]
                        validate(row["counts"]["baseline"],row["counts"]["retained"])
                        result["builds"][key] = row
                        print(key, "passed", flush=True)
    result["sanitize"] = a.sanitize
    a.output.write_text(json.dumps(result, indent=2)+"\n")

if __name__ == "__main__":
    main()

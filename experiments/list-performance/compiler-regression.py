#!/usr/bin/env python3
"""Inspect actual list-performance C and run native ASan/UBSan oracles; no timing."""
import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
from itertools import product
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
MODES = ("off", "transfer", "callback", "both")
PERCEUS = ("off", "both-stores")
REUSE = ("eager", "disabled")
TRANSFER = ("list_fold", "list_append", "list_reverse_acc", "list_map", "lp_record")
CALLBACK = {"list_fold": (0, 1), "list_map": (1, 0), "lp_nonterminal": (1, 0),
            "lp_escape": (2, 0), "lp_borrowed": (1, 0)}
EXCLUDED = ("lp_wide", "lp_record_head", "lp_signal_fields", "lp_signal_consume", "lp_owned", "lp_capture",
            "lp_map_int", "lp_map_string", "lp_fold_int", "lp_append", "lp_reverse")
DECL = re.compile(r"rz_object_t \*(rz_fused_owner_\d+) = rz_unbox_ptr\((\w+)\);")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run(args, env=None):
    result = subprocess.run(list(map(str, args)), cwd=ROOT, env=env,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode:
        raise RuntimeError(f"{shlex.join(map(str, args))}\n{result.stdout}")
    return result.stdout


def body(c, name):
    found = re.search(rf"(?ms)^rz_box_t rizz_{name}\([^\n]*\) \{{\n.*?^\}}", c)
    assert found, name
    return found[0]


def exact_transfer(section, keep):
    """Check both projections, exact guard, each acquisition and consume."""
    match = DECL.search(section)
    assert match, section
    ptr, owner = match.groups()
    projection = re.search(
        rf"(?m)^        rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\({owner}\), 0\);\n"
        rf"        rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\({owner}\), 1\);\n"
        + (r"        rz_box_t (\w+);\n" if keep else "")
        + r"        $", section[:match.start()])
    assert projection, section
    x, y = projection.groups()[:2]
    token = projection[3] if keep else None
    assert x != y and x != owner and y != owner, section
    unique = (f"{token} = {owner};\n" if keep else
              f"{ptr}->header.refcount = 0;\n                rz_free({ptr});\n")
    shared = (f"                {token} = rz_make_ptr(NULL);\n" if keep else "")
    consume = (f"{token} = rz_make_ptr(rz_reset_object(rz_unbox_ptr({owner})));"
               if keep else f"rz_refcount_dec_box({owner});")
    expected = (
        f"rz_object_t *{ptr} = rz_unbox_ptr({owner});\n"
        f"        if ({owner}.kind == RZ_BOX_PTR && {ptr} != NULL && "
        f"{ptr}->header.obj_type == RZ_OBJECT && {ptr}->header.num_fields == 2 && "
        f"{ptr}->header.refcount > 0) {{\n"
        f"            if ({ptr}->header.refcount == 1) {{\n"
        f"                {unique}"
        "            } else {\n"
        f"                rz_refcount_inc_box({x});\n"
        f"                rz_refcount_inc_box({y});\n"
        f"                --{ptr}->header.refcount;\n"
        f"{shared}"
        "            }\n"
        "        } else {\n"
        f"            rz_refcount_inc_box({x});\n"
        f"            rz_refcount_inc_box({y});\n"
        f"            {consume}\n"
        "        }")
    assert section[match.start():].startswith(expected), section
    if keep:
        assert re.search(rf"rz_reuse_object(?:_preserving)?\(rz_unbox_ptr\({token}\),",
                         section[match.start()+len(expected):]), section
    assert "rz_perceus_try_drop(" not in section, section
    return {"owner": owner, "children": [x, y], "token": token, "code": expected}


def verify(c, mode, perceus, reuse):
    transfer = mode in ("transfer", "both")
    callback = mode in ("callback", "both")
    assert len(DECL.findall(c)) == (len(TRANSFER) if transfer else 0)
    shapes = {}
    for name in TRANSFER:
        section = body(c, name)
        if transfer:
            shapes[name] = exact_transfer(section, reuse != "disabled" and name != "list_fold")
        elif perceus != "off":
            keep = str(reuse != "disabled" and name != "list_fold").lower()
            assert re.search(rf"rz_perceus_try_drop\(\w+, UINT64_C\(0x3\), {keep}\)", section), name
        else:
            assert "rz_perceus_try_drop(" not in section, name
    for name in EXCLUDED:
        section = body(c, name)
        assert not DECL.search(section) and "rz_apply1_retained(" not in section and "rz_apply2_retained(" not in section, section
    wide = body(c,"lp_wide")
    keep_wide = str(reuse != "disabled").lower()
    assert (f"rz_perceus_try_drop(rizz_p, UINT64_C(0x7), {keep_wide})" in wide) == (perceus != "off")
    assert "rz_perceus_try_drop(" not in body(c,"lp_record_head")
    signal = body(c, "lp_signal_consume")
    assert ("rz_perceus_try_drop(rizz_p, UINT64_C(0x1), false)" in signal) == (perceus != "off")
    for name, (one, two) in CALLBACK.items():
        section = body(c, name)
        assert section.count("rz_apply1_retained(") == one * callback, section
        assert section.count("rz_apply2_retained(") == two * callback, section
        if callback:
            shapes.setdefault(name, {})["retained_calls"] = re.findall(
                r"rz_box_t \w+ = rz_apply[12]_retained\([^;]+;", section)
    assert c.count("rz_apply1_retained(") == sum(x[0] for x in CALLBACK.values()) * callback
    assert c.count("rz_apply2_retained(") == sum(x[1] for x in CALLBACK.values()) * callback
    for name, arity in (("list_map",1), ("list_fold",2)):
        section = body(c, name)
        if callback:
            assert "rz_refcount_inc_box(rizz_f);" not in section, section
            expected = r"rizz_f, rizz_ctor_field\d+" if arity == 1 else r"rizz_f, rizz_acc, rizz_ctor_field\d+"
            assert re.search(rf"rz_apply{arity}_retained\({expected}\)",section), section
        else:
            assert re.search(r"rz_refcount_inc_box\(rizz_f\);\n        rz_box_t \w+ = rz_apply1\(rz_unbox_ptr\(rizz_f\),",section), section
    nonterminal = body(c, "lp_nonterminal")
    prefix = "rz_apply1_retained(rizz_f, rizz_a)" if callback else "rz_apply1(rz_unbox_ptr(rizz_f), rizz_a)"
    assert re.search(rf"rizz_p = {re.escape(prefix)};\n    rz_box_t rizz_x = rz_apply1\(rz_unbox_ptr\(rizz_observe\), rizz_b\);\n    rz_box_t \w+ = rz_apply1\(rz_unbox_ptr\(rizz_p\), rizz_x\);", nonterminal), nonterminal
    escaping = body(c, "lp_escape")
    assert f"rizz_p = {prefix};" in escaping and re.search(
        r"rz_ctor_var\(0, 2, rizz_p, rizz_f\)", escaping), escaping
    assert "rz_apply2_retained(" not in escaping + nonterminal
    return {"positive":shapes, "exclusions":{name:body(c,name) for name in
            ("lp_wide", "lp_record_head", "lp_signal_fields", "lp_signal_consume",
             "lp_owned", "lp_nonterminal", "lp_escape")}}


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT / "_build/default/src/bin/main.exe")
    p.add_argument("--build", action="store_true", help="build with opam exec -- dune first")
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--jobs", type=int, default=3)
    a = p.parse_args()
    if a.build:
        run(["opam", "exec", "--", "dune", "build", "src/bin/main.exe"])
    compiler = a.compiler.resolve()
    if a.jobs < 1:
        p.error("--jobs must be positive")
    cc = shlex.split(os.environ.get("CC", "gcc"))
    files = [compiler, HERE/"compiler-regression.rizz", HERE/"compiler-regression.c",
             Path(__file__), ROOT/"src/bin/main.ml", ROOT/"src/lib/backend_c.ml",
             ROOT/"src/lib/rizzoc.ml", *sorted((ROOT/"src/runtime").glob("*.h"))]
    evidence = {"git_head": run(["git","rev-parse","HEAD"]).strip(),
                "gcc": run([*cc,"--version"]).splitlines()[0],
                "sha256": {str(f.relative_to(ROOT)) if f.is_relative_to(ROOT) else str(f): sha(f)
                           for f in files}, "builds": {}}
    env = dict(os.environ, ASAN_OPTIONS="halt_on_error=1:detect_leaks=1",
               UBSAN_OPTIONS="halt_on_error=1:print_stacktrace=1")
    flags = ["-std=c11", "-g", "-O0", "-fno-omit-frame-pointer", "-fno-pie", "-no-pie",
             "-fsanitize=address,undefined", "-fno-sanitize-recover=all", "-DRZ_HEAP_STATS"]
    evidence["native_flags"] = flags
    with tempfile.TemporaryDirectory(prefix="rizzo-compiled-list-regression-") as td:
        tmp = Path(td)
        configs = list(product(PERCEUS, REUSE, MODES))
        for perceus,reuse,mode in configs:
            key = f"{perceus}/{reuse}/{mode}"
            d = tmp/key; d.mkdir(parents=True)
            output = run([compiler,"--list-performance",mode,"--perceus",perceus,
                          "--reuse-mode",reuse,"--typed-backend","off",
                          "--overwrite-stdpath",ROOT/"src/stdlib","--print-ast:rc",
                          HERE/"compiler-regression.rizz","-o",d/"model"])
            rc = re.sub(r"\x1b\[[0-9;]*m","",output).split("Compilation successful!",1)[0]
            source = d/"model.c"
            shapes = verify(source.read_text(),mode,perceus,reuse)
            evidence["builds"][key] = {"generated_sha256":sha(source),
                                      "rc_sha256":hashlib.sha256(rc.encode()).hexdigest(),
                                      "shapes":shapes,"native":{}}
            print("PASS generated",key,flush=True)

        def native(config):
            perceus,reuse,mode,scheduler,dest = config
            key = f"{perceus}/{reuse}/{mode}"
            d = tmp/key; binary = d/f"native-{scheduler}-{dest}"
            defines = [f"-DRZ_HEAP_SCHEDULER={scheduler}", f"-DRZ_HEAP_DESTINATION={dest}"]
            run([*cc,*flags,*defines,f"-I{ROOT/'src/runtime'}",f"-I{d}",
                 HERE/"compiler-regression.c","-o",binary,"-lm"],env)
            stdout = run([binary],env)
            assert stdout.startswith("PASS:"), stdout
            return key, f"scheduler-{scheduler}/destination-{dest}", {
                "binary_sha256":sha(binary),"stdout":stdout.strip()}
        native_configs = [(*c,*n) for c in configs for n in product((0,4),(0,1))]
        with ThreadPoolExecutor(max_workers=a.jobs) as pool:
            for key, label, result in pool.map(native,native_configs):
                evidence["builds"][key]["native"][label]=result
                print("PASS native",key,label,flush=True)
    a.output.write_text(json.dumps(evidence,indent=2)+"\n")
    print(f"PASS {len(configs)} generated C checks, {len(native_configs)} sanitized native configurations")


if __name__ == "__main__":
    main()

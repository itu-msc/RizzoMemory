#!/usr/bin/env python3
"""Count actual compiler/runtime RC operations, without modifying src or timing."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BASELINE = "9d09006649dfcd826b3632d89c5f1d6b64fd32c8"
PRIOR = ROOT / "experiments/destination-passing"
MODES = ("eager", "drop-guided", "disabled")
PURE = ("map", "map-int", "append", "reverse", "record", "tuple", "tree", "borrow-swap")
REACTIVE = {"mk": ["mk", 32, 0, 128], "map-signal": ["map", 32, 0, 128],
            "list-heavy": ["heavy", 32, 0, 128], "mixed": ["mixed", 32, 0, 68]}

def run(args, **kw):
    kw.setdefault("cwd", ROOT)
    return subprocess.run([str(x) for x in args], check=True, **kw)

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def replace_one(s, old, new):
    assert s.count(old) == 1, old
    return s.replace(old, new)

def runtime(path, source):
    shutil.copytree(source, path)
    core = (path / "core.h").read_text()
    core = replace_one(core, "#include <inttypes.h>", "#include <inttypes.h>\n" + (HERE / "profile.h").read_text())
    for old, new in [
        ("if (obj) obj->header.refcount++;",
         "if (obj) { ++pc.raw_inc_pointer; if (obj->header.refcount < 0) ++pc.raw_inc_immortal; obj->header.refcount++; } else ++pc.raw_inc_null;"),
        ("if (!obj) return;\n    rz_refcount_t new_count",
         """if (!obj) { ++pc.raw_dec_null; return; }
    ++pc.raw_dec_pointer;
    if (obj->header.refcount < 0) ++pc.raw_dec_immortal;
    if (obj->header.obj_type == RZ_OBJECT && obj->header.refcount > 0) {
        if (obj->header.refcount == 1) ++pc.ordinary_drop_unique;
        else ++pc.ordinary_drop_shared;
    }
    rz_refcount_t new_count"""),
        ("/* reset-shared */", """/* reset-shared */
    if (obj->header.obj_type == RZ_OBJECT && obj->header.refcount > 0) {
        if (obj->header.refcount == 1) ++pc.ordinary_reset_unique;
        else ++pc.ordinary_reset_shared;
    }"""),
        ("rz_object_fields_t* obj = (rz_object_fields_t*) rz_malloc", "++pc.ordinary_alloc;\n    rz_object_fields_t* obj = (rz_object_fields_t*) rz_malloc"),
        ("rz_free(obj);\n            } break;\n            case RZ_STRING:", "++pc.ordinary_free;\n                rz_free(obj);\n            } break;\n            case RZ_STRING:"),
        ("/* reuse-unique */", "/* reuse-unique */\n    ++pc.ordinary_reuse;"),
    ]:
        core = replace_one(core, old, new)
    for op in ("inc", "dec"):
        old = f"static inline void rz_refcount_{op}_box(rz_box_t box) {{"
        core = replace_one(core, old, old + f"""
    if (rz_is_boxed(box)) ++pc.box_{op}_immediate;
    else if (box.as.obj) ++pc.box_{op}_pointer;
    else ++pc.box_{op}_null;""")
    (path / "core.h").write_text(core + "\n" + (HERE / "hooks.h").read_text())

PROJ = re.compile(r"\s*rz_box_t (\w+) = rz_object_get_field\(rz_unbox_ptr\((\w+)\), (\d+)\);")
INC = re.compile(r"\s*rz_refcount_inc_box\((\w+)\);")
DEC = re.compile(r"\s*rz_refcount_dec_box\((\w+)\);")
RESET = re.compile(r"\s*rz_box_t \w+ = rz_make_ptr\(rz_reset_object\(rz_unbox_ptr\((\w+)\)\)\);")

def generated(src, dest):
    """Find strictly contiguous RProj/FnInc pairs, then exact parent FnDec/RReset.
    No crossing a call, branch, unrelated operation, or repeated field index.
    Original C line numbers and text provide a reproducible structural witness.
    """
    lines = src.read_text().splitlines()
    before, after, sites = {}, {}, []
    fun = None
    for i, line in enumerate(lines):
        m = re.fullmatch(r"rz_box_t (\w+)\(.*\) \{", line)
        if m:
            fun = m[1]
        p = PROJ.fullmatch(line)
        if not p:
            continue
        child, parent, idx = p.groups()
        m = INC.fullmatch(lines[i+1])
        inc = bool(m and m[1] == child)
        after[i] = f"pc_proj({child}, {str(inc).lower()});"
        if not inc:
            continue
        # Only begin at the start of a maximal same-parent projection run.
        if i >= 2:
            prior, prior_inc = PROJ.fullmatch(lines[i-2]), INC.fullmatch(lines[i-1])
            if prior and prior_inc and prior[2] == parent and prior[1] == prior_inc[1]:
                continue
        j, children, indices = i, [], []
        while j+1 < len(lines):
            q, r = PROJ.fullmatch(lines[j]), INC.fullmatch(lines[j+1])
            if not q or not r or q[1] != r[1] or q[2] != parent:
                break
            children.append(q[1])
            indices.append(int(q[3]))
            j += 2
        drop, reset = DEC.fullmatch(lines[j]), RESET.fullmatch(lines[j])
        if not ((drop and drop[1] == parent) or (reset and reset[1] == parent)):
            continue
        if len(indices) != len(set(indices)):
            continue
        site = len(sites)
        assert site < 4096
        before[j] = f"pc_candidate({site}, {parent}, {len(children)}, (rz_box_t[]){{{', '.join(children)}}});"
        sites.append({"id": site, "function": fun, "kind": "RReset" if reset else "FnDec",
                      "first_line": i+1, "last_line": j+1, "field_indices": indices,
                      "generated_c": lines[i:j+1]})
    output = []
    for i, line in enumerate(lines):
        if i in before:
            output.append(before[i])
        output.append(line.replace("rz_refcount_inc_box(", "pc_gen_inc(")
                          .replace("rz_refcount_dec_box(", "pc_gen_dec(")
                          .replace("rz_reset_object(", "pc_gen_reset("))
        if i in after:
            output.append(after[i])
    dest.write_text("\n".join(output) + "\n")
    return sites

def delta(new, old):
    return {k: delta(v, old.get(k, {})) if isinstance(v, dict) else v-old.get(k, 0)
            for k, v in new.items()}

def summary(counts, sites):
    out = {}
    for label in ("unique", "shared"):
        for key in (label, f"{label}_pointer_fields", f"{label}_immediate_fields", f"{label}_immortal_fields"):
            out[key] = sum(x[key] for x in sites.values())
    assert out["unique"] <= counts["generated_drop_unique"] + counts["generated_reset_unique"]
    assert out["shared"] <= counts["generated_drop_shared"] + counts["generated_reset_shared"]
    assert out["unique_pointer_fields"] + out["shared_pointer_fields"] <= counts["proj_inc_pointer"]
    assert counts["generated_inc_pointer"] <= counts["box_inc_pointer"] <= counts["raw_inc_pointer"]
    assert counts["generated_dec_pointer"] <= counts["box_dec_pointer"] <= counts["raw_dec_pointer"]
    assert counts["generated_inc_immediate"] <= counts["box_inc_immediate"]
    assert counts["generated_dec_immediate"] <= counts["box_dec_immediate"]
    return out

def normalized(profile):
    counts = profile["counts"].copy()
    sites = counts.pop("sites")
    return {"counts": counts, "sites": sites, "candidates": summary(counts, sites)}

def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--output", type=Path, required=True)
    ap.add_argument("--sanitize", action="store_true")
    ap.add_argument("--mode", choices=MODES, action="append")
    a = ap.parse_args()
    if a.output.exists():
        ap.error("output already exists")
    cc = shlex.split(os.environ.get("CC", "cc"))
    flags = ["-std=c11", "-O2", "-DRZ_HEAP_SCHEDULER=4", "-DRZ_HEAP_DESTINATION=0", "-DDP_PROFILE"]
    if a.sanitize:
        flags += ["-O1", "-g", "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
                  "-fno-omit-frame-pointer", "-fno-pie", "-no-pie"]
    source = (ROOT/"src/test/scheduler_model.rizz").read_text()
    source = replace_one(source, "fun entry _ = retain_scheduler_model (scheduler_model, scheduler_fields, scheduler_reuse)", "")
    source += "\n" + (PRIOR/"model.rizz").read_text() + "\n" + (HERE/"model.rizz").read_text()
    source += "\nfun entry _ = retain_scheduler_model (scheduler_model, dp_mk, dp_map, dp_heavy, pc_map, pc_map_int, pc_append, pc_reverse, pc_record, pc_tuple, pc_tree, pc_borrow_then_swap)\n"
    result = {"git_head": BASELINE,
              "cc": run([*cc, "--version"], capture_output=True, text=True).stdout.splitlines()[0],
              "flags": flags, "source_sha256": hashlib.sha256(source.encode()).hexdigest(),
              "source_files_sha256": {str(p.relative_to(ROOT)): sha(p) for p in
                  [*sorted(HERE.glob("*.h")), HERE/"profile.py", HERE/"driver.c", HERE/"model.rizz",
                   PRIOR/"driver.c", PRIOR/"model.rizz", ROOT/"src/test/scheduler_model.rizz"]},
              "cases": {}, "generated": {}, "reactive_args": REACTIVE}
    digests = {}
    with tempfile.TemporaryDirectory(prefix="rizzo-perceus-") as td:
        tmp = Path(td)
        # Extract the pinned compiler without another Git worktree. This also
        # isolates the baseline from concurrent edits to the live checkout.
        baseline = tmp/"baseline"
        baseline.mkdir()
        archive = tmp/"source.tar"
        run(["git", "archive", "--format=tar", "-o", archive, BASELINE, "src", "dune-project", "rizzoc.opam"])
        run(["tar", "-xf", archive, "-C", baseline])
        result["compiler_runtime_sha256"] = {
            str(p.relative_to(baseline)): sha(p) for p in sorted((baseline/"src").rglob("*")) if p.is_file()
        }
        runtime(tmp/"runtime", baseline/"src/runtime")
        model = tmp/"model.rizz"
        model.write_text(source)
        for mode in a.mode or MODES:
            folder = tmp/mode
            folder.mkdir()
            (folder/"counted").mkdir()
            with (folder/"rc.txt").open("w") as ast:
                run(["opam", "exec", "--", "dune", "exec", "--disable-promotion", "rizzoc", "--",
                     "--reuse-mode", mode, "--print-ast:rc", "--overwrite-stdpath", baseline/"src/stdlib",
                     model, "-o", folder/"model"], stdout=ast, cwd=baseline)
            sites = generated(folder/"model.c", folder/"counted/model.c")
            rc = re.sub(r"\x1b\[[0-9;]*m", "", (folder/"rc.txt").read_text())
            snippets = {}
            for fn in ("list_map", "list_append", "list_reverse_acc", "pc_record", "pc_tuple", "pc_tree", "pc_borrow", "pc_borrow_then_swap"):
                # Include ownership annotation preceding each function.
                pattern = rf"(?m)^([^\n]*\nfun {fn}\([^\n]*\n(?:[ \t]+[^\n]*\n)+)"
                m = re.search(pattern, rc)
                assert m, fn
                snippets[fn] = m[1]
            result["generated"][mode] = {"c_sha256": sha(folder/"model.c"), "sites": sites, "rc_snippets": snippets}
            pure, reactive = folder/"pure", folder/"reactive"
            for driver, binary in ((HERE/"driver.c", pure),(PRIOR/"driver.c", reactive)):
                run([*cc, *flags, f"-I{folder/'counted'}", f"-I{tmp/'runtime'}", driver, "-o", binary, "-lm"])
            for case in PURE:
                for sharing in ("unique", "shared"):
                    label = f"{case}-{sharing}"
                    data = json.loads(run([pure, case, sharing], capture_output=True, text=True).stdout)
                    data["profile"] = normalized(data["profile"])
                    assert digests.setdefault(label, data["digest"]) == data["digest"]
                    result["cases"].setdefault(label, {})[mode] = data
            for label, args in REACTIVE.items():
                data = json.loads(run([reactive, *args], capture_output=True, text=True).stdout)
                assert data.pop("step_ns") == 0
                assert data["teardown"]["signals"] == 0
                assert digests.setdefault(label, data["digest"]) == data["digest"]
                # Only count event region; preserve cumulative phase snapshots.
                data["events_delta"] = normalized(delta(data["events"]["profile"], data["setup"]["profile"]))
                result["cases"].setdefault(label, {})[mode] = data
            print(f"{mode}: {len(PURE)*2+len(REACTIVE)} cases checked", flush=True)
    a.output.write_text(json.dumps(result, indent=2) + "\n")

if __name__ == "__main__":
    main()

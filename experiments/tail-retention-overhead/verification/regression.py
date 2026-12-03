#!/usr/bin/env python3
"""Replay the unchanged regression driver with the exact feasibility B runtime."""
import gzip
import hashlib
import importlib.util
from pathlib import Path
import re
import sys
import tempfile

HERE = Path(__file__).resolve().parent
PRIOR = HERE.parents[1] / "tail-replacement/regression"
FEAS = HERE.parent / "feasibility"
original = (PRIOR / "run.py").read_text()
# Preserve the original command runner, matrix, independent oracle and hit
# assertions. Insert the experiment-only transformation after source generation.
def combined(source):
    def read_mapping(name):
        m = re.search(r"static rz_fun \*" + name + r"\(rz_fun \*fn\) \{(.*?)\n\}", source, re.S)
        if not m:
            return None, {}
        entries = re.findall(r"if \(fn == (\w+)\) return (\w+);", m[1])
        assert len(dict(entries)) == len(entries)
        assert m[1].strip() == "\n".join([f"if (fn == {fn}) return {to};" if i == 0 else f"    if (fn == {fn}) return {to};" for i,(fn,to) in enumerate(entries)] + ["    return NULL;"])
        return m, dict(entries)
    fusion, targets = read_mapping("rz_delay_fusion_target")
    retention, formulas = read_mapping("rz_tail_replacement_formula")
    if retention is None:
        return source, targets, formulas
    assert fusion and set(formulas) <= set(targets)
    lines = ["#if RZ_SHARED_ROOT_INSPECTION", "static rz_fun *rz_shared_root_target(rz_fun *fn, rz_fun **formula) {"]
    for fn, target in targets.items():
        if fn in formulas:
            lines += [f"    if (fn == {fn}) {{", f"        *formula = {formulas[fn]};", f"        return {target};", "    }"]
        else:
            lines.append(f"    if (fn == {fn}) return {target};")
    lines += ["    return NULL;", "}", "#endif"]
    return source[:fusion.end()] + source[fusion.end():].replace("\n#endif", "\n#endif\n" + "\n".join(lines), 1), targets, formulas

def transform(gen, runtime, mode, evidence, report):
    prior_source = gzip.decompress((PRIOR / "evidence" / f"{mode}.c.gz").read_bytes())
    assert gen.read_bytes() == prior_source
    patched, targets, formulas = combined(gen.read_text())
    gen.write_text(patched)
    report["source_variants"][-1].update(patched_sha256=digest(gen), fusion_mappings=targets,
                                          replacement_mappings=formulas)
    (evidence / f"{mode}-b.c.gz").write_bytes(gzip.compress(gen.read_bytes(), mtime=0))

def transform_runtime(runtime, evidence, report):
    import subprocess
    heap = runtime / "heap.h"
    subprocess.run(["patch", str(heap), str(FEAS / "b-runtime.patch")], check=True)
    expected = Path("/tmp/rizzo-tail-overhead.agnsXw/ready-f1-b/src/runtime/heap.h")
    assert heap.read_bytes() == expected.read_bytes()
    report["patched_heap_sha256"] = digest(heap)
    (evidence / "heap-b.h.gz").write_bytes(gzip.compress(heap.read_bytes(), mtime=0))

def patch_once(old,new):
    global original
    assert original.count(old) == 1
    original = original.replace(old,new)

patch_once('HERE = Path(__file__).resolve().parent', 'HERE = PRIOR')
patch_once('            for mode in ("off", "int"):', '            transform_runtime(runtime, evidence, report)\n            for mode in ("off", "int"):')
patch_once('                for platform, sched, dest, fusion, tail in itertools.product', '                transform(gen, runtime, mode, evidence, report)\n                for platform, sched, dest, fusion, tail in itertools.product')
patch_once('    (evidence / "oracle.txt").write_text(expected)', '    assert expected.encode() == (PRIOR / "evidence/oracle.txt").read_bytes()\n    (evidence / "oracle.txt").write_text(expected)')
exec(compile(original, str(PRIOR / "run.py"), "exec"))

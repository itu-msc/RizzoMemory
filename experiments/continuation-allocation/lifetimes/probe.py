#!/usr/bin/env python3
"""Regenerate the pinned RC/C and count live object RCs in a disposable Wasm archive."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
p = argparse.ArgumentParser()
p.add_argument("scratch", type=Path)
p.add_argument("--compiler", type=Path, required=True)
p.add_argument("--emcc", default="emcc")
a = p.parse_args()
dst = a.scratch.resolve()
dst.mkdir()
def run(cmd, **kwargs):
    subprocess.run([str(c) for c in cmd], check=True, **kwargs)
subprocess.run(["tar", "-x", "-C", dst], check=True, input=subprocess.check_output(
    ["git", "-C", ROOT, "archive", "966f97f", "src/runtime", "src/stdlib", "web"]))
with (dst / "final-rc-colored.txt").open("w") as out:
    run([a.compiler.resolve(), "--overwrite-stdpath", dst/"src/stdlib", "--print-ast:rc",
         "-o", dst/"spreadsheet", dst/"web/spreadsheet.rizz"], cwd=dst, stdout=out,
        env=dict(os.environ, RIZZO_REUSE_MODE="hybrid", RIZZO_PERCEUS="off",
                 RIZZO_LIST_PERFORMANCE="both", RIZZO_TYPED_BACKEND="off"))
raw = dst/"spreadsheet.c"
assert hashlib.sha256(raw.read_bytes()).hexdigest() == "3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8"
(dst/"final-rc.txt").write_text(re.sub(r"\x1b\[[0-9;]*m", "", (dst/"final-rc-colored.txt").read_text()))

stages = [
    "app_entry", "delay_before_inc", "arg_before_force",
    "delay_at_force", "thunk_before_inc", "thunk_at_apply", "thunk_capture_before_apply",
    "forced_pap", "forced_capture", "arg_before_app_release",
    "arg_after_app_release", "pap_before_application", "capture_before_application",
    "tail_source_before_inc", "tail_source_after_drop",
    "map_callback_entry", "map_source_entry", "mk_sig_arg_entry",
]
# Tags of the actual Later arguments are 1 (Wait), 2 (Tail), 4 (Sync).
# Extra group 7 means generated function entry rather than a runtime Later argument.
width = 2048
n = len(stages)
decl = f"""
enum {{ LP_WIDTH = {width}, LP_STAGES = {n} }};
static uint32_t lp_counts[8][LP_STAGES][LP_WIDTH];
static int lp_force_context;
static void lp_obj(int group, int stage, rz_object_t *obj) {{
    assert(group >= 0 && group < 8 && obj != NULL);
    int rc = obj->header.refcount;
    assert(rc > 0 && rc < LP_WIDTH);
    ++lp_counts[group][stage][rc];
}}
static void lp_box(int group, int stage, rz_box_t box) {{
    if (box.kind == RZ_BOX_PTR && box.as.obj)
        lp_obj(group, stage, box.as.obj);
}}
static void lp_capture(int group, int stage, rz_object_t *pap) {{
    if (pap->header.obj_type == RZ_PARTIAL_APP && pap->header.num_fields == 1)
        lp_box(group, stage, ARGS_OF((rz_function_t *)pap)->args[0]);
}}
"""
def add(text, old, new, count=1):
    assert text.count(old) == count, (old, text.count(old))
    return text.replace(old, new)
heap = dst/"src/runtime/heap.h"
s = heap.read_text()
s = add(s, '#include "os.h"', '#include "os.h"\n#include <assert.h>\n'+decl)
# Only the ordinary advance path is compiled for the exact generated C (no HO adapters).
old = '''        rz_box_t delayed_fun = rz_object_get_field(later, 0);
        rz_refcount_inc_box(delayed_fun);
        rz_box_t fun = rz_advance_delayed(delayed_fun);
        rz_box_t arg_later = rz_object_get_field(later, 1);
        rz_refcount_inc_box(arg_later);
        rz_refcount_dec(later);
        rz_box_t arg = rz_advance(rz_unbox_ptr(arg_later), chan, v);'''
new = '''        rz_box_t delayed_fun = rz_object_get_field(later, 0);
        rz_box_t arg_before = rz_object_get_field(later, 1);
        int group = rz_object_tag(rz_unbox_ptr(arg_before));
        lp_obj(group, 0, later);
        lp_box(group, 1, delayed_fun);
        lp_box(group, 2, arg_before);
        int old_context = lp_force_context;
        lp_force_context = group;
        rz_refcount_inc_box(delayed_fun);
        rz_box_t fun = rz_advance_delayed(delayed_fun);
        lp_force_context = old_context;
        lp_box(group, 7, fun);
        lp_capture(group, 8, rz_unbox_ptr(fun));
        rz_box_t arg_later = rz_object_get_field(later, 1);
        rz_refcount_inc_box(arg_later);
        lp_box(group, 9, arg_later);
        rz_refcount_dec(later);
        lp_box(group, 10, arg_later);
        rz_box_t arg = rz_advance(rz_unbox_ptr(arg_later), chan, v);
        lp_box(group, 11, fun);
        lp_capture(group, 12, rz_unbox_ptr(fun));'''
s = add(s, old, new)
old = '''            rz_object_t* thunk = rz_unbox_ptr(rz_object_get_field(ptr_delayed, 0));
            rz_refcount_inc(thunk);
            rz_refcount_dec(ptr_delayed);
            return rz_apply1(thunk, RZ_UNIT);'''
new = '''            rz_object_t* thunk = rz_unbox_ptr(rz_object_get_field(ptr_delayed, 0));
            lp_obj(lp_force_context, 3, ptr_delayed);
            lp_obj(lp_force_context, 4, thunk);
            rz_refcount_inc(thunk);
            rz_refcount_dec(ptr_delayed);
            lp_obj(lp_force_context, 5, thunk);
            lp_capture(lp_force_context, 6, thunk);
            return rz_apply1(thunk, RZ_UNIT);'''
s = add(s, old, new)
old = '''        rz_refcount_inc_box(l);
        rz_refcount_dec(later);
        return l;'''
s = add(s, old, '''        lp_box(2, 13, l);
        rz_refcount_inc_box(l);
        rz_refcount_dec(later);
        lp_box(2, 14, l);
        return l;''')
heap.write_text(s)
s = raw.read_text()
assert "RZ_DESTINATION_HO_ADAPTERS" not in s
for k, v in {"left":"L","right":"R","diamond":"J","selected":"S","dependent":"D","child":"C"}.items():
    old = f"rz_box_t rizz_sheet_{k}_value(size_t _, rz_box_t* args) {{"
    s = add(s, old, old+f"\n    ++formulas[COUNT_{v}];")
s = add(s, "        rz_box_t rizz_var94 = rz_apply1_retained", "        lp_box(7, 15, rizz_f);\n        lp_box(7, 16, rizz_s);\n        rz_box_t rizz_var94 = rz_apply1_retained")
old = '''rz_box_t rizz_mk_sig(size_t _, rz_box_t* args) {
    rz_box_t rizz_later = args[0];'''
s = add(s, old, old+"\n    lp_box(7, 17, rizz_later);")
(dst/"spreadsheet-counted.c").write_text(s)
host = dst/"web/spreadsheet-host.c"
host.write_text(host.read_text()+"\nuint32_t *sheet_lifetime_counts(void) { return &lp_counts[0][0][0]; }\n")
(dst/"probe-meta.json").write_text(json.dumps(dict(stages=stages,width=width,groups=8)))
(dst/"web/replay-lifetimes.mjs").write_text((HERE/"replay.mjs").read_text())
exports = "_sheet_start,_sheet_tx_data,_sheet_apply,_sheet_collect,_sheet_dispose,_sheet_stats_data,_sheet_scheduler_mode,_sheet_experiment_flags,_sheet_lifetime_counts"
for mode,scheduler,defer,stable in [("scan",0,0,0),("lean",4,1,2)]:
    target = dst/mode
    target.mkdir()
    run([a.emcc,"-O2","--no-entry","-include",ROOT/"experiments/ho-auto-policy/ho-auto.h",
         f"-DRZ_HEAP_SCHEDULER={scheduler}","-DRZ_HEAP_DESTINATION=1",f"-DRZ_HEAP_DEFER_BLOCKS={defer}",
         f"-DRZ_HEAP_STABLE_TAIL={stable}","-DRZ_HEAP_CHANNEL_HEADS=0","-DSHEET_INSTRUMENT","-DSHEET_SCHEDULER_BUILD",
         "-I",dst/"src/runtime","-I",dst,host,"-sMODULARIZE=1","-sEXPORT_ES6=1","-sENVIRONMENT=web",
         "-sALLOW_MEMORY_GROWTH=1","-sABORTING_MALLOC=0","-sEXPORTED_RUNTIME_METHODS=HEAP32,HEAPU8",
         f"-sEXPORTED_FUNCTIONS={exports}","-o",target/"spreadsheet-counted.mjs"],cwd=dst)

#!/usr/bin/env python3
"""Patch copies of the verified actual workbook C and runtime, not product sources."""
from pathlib import Path
import sys

archive = Path(sys.argv[1])
variant = sys.argv[2]
assert variant in ('a', 'b')
heap = archive/'src/runtime/heap.h'
generated = archive/'web/.build/spreadsheet.c'
s = heap.read_text()
def replace(old, new):
    global s
    assert s.count(old) == 1, old
    s = s.replace(old, new, 1)

tail_check_start = s.index('    rz_box_t tail_box = rz_object_get_field(app, 1);')
source_box_start = s.index('    rz_box_t source_box = rz_object_get_field(source_tail, 0);', tail_check_start)
tail_check = s[tail_check_start:source_box_start]
# A: keep exact original preflight, move the whole Tail shape/uniqueness check
# just ahead of inspection of the Delay. No writes or new arguments.
replace(tail_check, '')
replace('    rz_box_t delay_box = rz_object_get_field(app, 0);', tail_check+'    rz_box_t delay_box = rz_object_get_field(app, 0);')
if variant == 'a':
    heap.write_text(s)
    sys.exit()

# Only compile the shared path for both flags; ordinary fusion-only and A
# retain their original signatures and timing.
both = 'RZ_HEAP_DESTINATION && RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA) && RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)'
macro = 'RZ_SHARED_ROOT_INSPECTION'
replace('#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)\nstatic rz_fun *rz_delay_fusion_target', f'#if {both}\n#define {macro} 1\n#endif\n\n#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)\nstatic rz_fun *rz_delay_fusion_target')
# Keep the inactive original dispatch for the historical counter profiler.
# The shared dispatch does not call either original table.
replace('static rz_fun *rz_delay_fusion_target(rz_fun *fn);', f'''static rz_fun *rz_delay_fusion_target(rz_fun *fn);
#if {macro}
static rz_fun *rz_shared_root_target(rz_fun *fn, rz_fun **formula);

/* Common App/Delay/PAP shape and live checks have already passed. An
   immediate old head makes its earlier ordinary release a no-op. */
static bool rz_try_retain_inspected_root(rz_signal_t *sig, bool old_head_is_int,
                                        rz_object_t *app, rz_object_t *delay,
                                        rz_object_t *thunk_obj, rz_function_t *thunk,
                                        rz_fun *formula, rz_destination_t *dest,
                                        rz_box_t *result)
{{
    if (!old_head_is_int || sig->tail.kind != RZ_BOX_PTR || sig->tail.as.obj == NULL ||
        app->header.refcount != 1 || delay->header.refcount != 1 ||
        thunk_obj->header.refcount != 1)
        return false;
    rz_box_t capture = ARGS_OF(thunk)->args[0];
    if (capture.kind != RZ_BOX_INT)
        return false;
{tail_check.replace('return NULL;', 'return false;')}'''+s[s.index('    rz_box_t source_box = rz_object_get_field(source_tail, 0);'):s.index('    args[0] = capture;')].replace('return NULL;', 'return false;')+f'''#ifdef RZ_HEAP_TAIL_REPLACEMENT_HIT
    RZ_HEAP_TAIL_REPLACEMENT_HIT();
#endif
    rz_box_t head = formula(2, (rz_box_t[]){{capture, source->head}});
    *result = rz_destination_signal(dest, head, sig->tail);
    return true;
}}
#endif''')
replace('                                            rz_box_t *result)\n{', f'''#if {macro}
                                            rz_signal_t *sig, bool old_head_is_int,
#endif
                                            rz_box_t *result)
{{''')
replace('    rz_fun *target = rz_delay_fusion_target(thunk->fun);', f'''#if {macro}
    rz_fun *formula = NULL;
    rz_fun *target = rz_shared_root_target(thunk->fun, &formula);
    if (formula != NULL &&
        rz_try_retain_inspected_root(sig, old_head_is_int, later, delay,
                                     thunk_obj, thunk, formula, dest, result))
        return true;
#else
    rz_fun *target = rz_delay_fusion_target(thunk->fun);
#endif''')
# Explicit common liveness checks for App/Delay. Positive refcounts already
# follow from valid ownership; retain fusion-only code as it was.
replace('    rz_box_t delayed = rz_object_get_field(later, 0);\n    if (delayed.kind', f'''#if {macro}
    if (later->header.refcount <= 0)
        return false;
#endif
    rz_box_t delayed = rz_object_get_field(later, 0);
    if (delayed.kind''')
# Both guards have the same prefix. Insert only within fusion function.
i=s.index('static bool rz_try_advance_root_delay_fusion')
j=s.index('    rz_box_t thunk_box = rz_object_get_field(delay, 0);',i)
s=s[:j]+f'#if {macro}\n    if (delay->header.refcount <= 0)\n        return false;\n#endif\n'+s[j:]
replace('''    rz_box_t replacement_args[2];
    rz_fun *replacement_formula = rz_check_root_tail_replacement(sig, replacement_args);''',f'''#if {macro}
    bool old_head_is_int = sig->head.kind == RZ_BOX_INT;
#else
    rz_box_t replacement_args[2];
    rz_fun *replacement_formula = rz_check_root_tail_replacement(sig, replacement_args);
#endif''')
replace('    if (replacement_formula != NULL)\n    {', f'#if !{macro}\n    if (replacement_formula != NULL)\n    {{')
replace('''    else
#endif
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    if (!rz_try_advance_root_delay_fusion(tail, chan, v, &dest, &result))''',f'''    else
#endif
#endif
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    if (!rz_try_advance_root_delay_fusion(tail, chan, v, &dest,
#if {macro}
                                          sig, old_head_is_int,
#endif
                                          &result))''')
heap.write_text(s)

g=generated.read_text()
import re
fusion=re.search(r'static rz_fun \*rz_delay_fusion_target\(rz_fun \*fn\) \{(.*?)\n\}',g,re.S)
retention=re.search(r'static rz_fun \*rz_tail_replacement_formula\(rz_fun \*fn\) \{(.*?)\n\}',g,re.S)
assert fusion and retention
mapping=lambda m: dict(re.findall(r'if \(fn == (\w+)\) return (\w+);',m[1]))
targets,formulas=mapping(fusion),mapping(retention)
assert len(targets)==5 and len(formulas)==1 and set(formulas)<=set(targets)
lines=[f'#if {macro}', 'static rz_fun *rz_shared_root_target(rz_fun *fn, rz_fun **formula) {']
# Match the exact original fusion dispatch order, no heuristic recognition.
for fn,target in targets.items():
    if fn in formulas:
        lines += [f'    if (fn == {fn}) {{',f'        *formula = {formulas[fn]};',f'        return {target};','    }']
    else:
        lines.append(f'    if (fn == {fn}) return {target};')
lines += ['    return NULL;', '}', '#endif']
g=g[:fusion.end()]+g[fusion.end():].replace('\n#endif','\n#endif\n'+'\n'.join(lines),1)
generated.write_text(g)

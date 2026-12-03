#!/usr/bin/env python3
"""Patch only isolated automatic-off archive copies, never compiler or product."""
from pathlib import Path
import sys, hashlib
archive = Path(sys.argv[1]).resolve()
assert archive.is_relative_to(Path('/tmp'))
rt = archive/'src/runtime/heap.h'
g = archive/'web/.build/spreadsheet.c'
s = rt.read_text()
def once(s, old, new):
    assert s.count(old) == 1, old
    return s.replace(old, new)
s = once(s, '#ifndef RZ_HEAP_DELAY_FUSION', '''#ifndef RZ_HEAP_TAIL_REPLACEMENT
#define RZ_HEAP_TAIL_REPLACEMENT 0
#endif
#if RZ_HEAP_TAIL_REPLACEMENT && !RZ_HEAP_DESTINATION
#error "Tail replacement requires destination passing"
#endif

#ifndef RZ_HEAP_DELAY_FUSION''')
s = once(s, 'static void rz_heap_advance_current(rz_channel_t chan, rz_box_t v)', '''#if RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)
static rz_fun *rz_tail_replacement_formula(rz_fun *fn);

static bool rz_try_replace_root_tail(rz_signal_t *sig, rz_destination_t *dest,
                                     rz_box_t *result)
{
    if (sig->head.kind != RZ_BOX_INT)
        return false;
    rz_box_t root = sig->tail;
    if (root.kind != RZ_BOX_PTR || root.as.obj == NULL)
        return false;
    rz_object_t *app = root.as.obj;
    if (rz_object_get_type(app) != RZ_OBJECT ||
        rz_object_tag(app) != RZ_TAG_LATER_APP ||
        app->header.num_fields != 2 || app->header.refcount != 1)
        return false;
    rz_box_t delay_box = rz_object_get_field(app, 0);
    if (delay_box.kind != RZ_BOX_PTR || delay_box.as.obj == NULL)
        return false;
    rz_object_t *delay = delay_box.as.obj;
    if (rz_object_get_type(delay) != RZ_OBJECT ||
        rz_object_tag(delay) != RZ_TAG_DELAY ||
        delay->header.num_fields != 1 || delay->header.refcount != 1)
        return false;
    rz_box_t thunk_box = rz_object_get_field(delay, 0);
    if (thunk_box.kind != RZ_BOX_PTR || thunk_box.as.obj == NULL)
        return false;
    rz_object_t *thunk_obj = thunk_box.as.obj;
    if (rz_object_get_type(thunk_obj) != RZ_PARTIAL_APP ||
        thunk_obj->header.num_fields != 1 || thunk_obj->header.refcount != 1)
        return false;
    rz_function_t *thunk = rz_unbox_fun(thunk_box);
    if (rz_function_get_arity(thunk) != 2)
        return false;
    rz_fun *formula = rz_tail_replacement_formula(thunk->fun);
    if (formula == NULL)
        return false;
    rz_box_t capture = ARGS_OF(thunk)->args[0];
    if (capture.kind != RZ_BOX_INT)
        return false;
    rz_box_t tail_box = rz_object_get_field(app, 1);
    if (tail_box.kind != RZ_BOX_PTR || tail_box.as.obj == NULL)
        return false;
    rz_object_t *source_tail = tail_box.as.obj;
    if (rz_object_get_type(source_tail) != RZ_OBJECT ||
        rz_object_tag(source_tail) != RZ_TAG_LATER_TAIL ||
        source_tail->header.num_fields != 1 || source_tail->header.refcount != 1)
        return false;
    rz_box_t source_box = rz_object_get_field(source_tail, 0);
    if (source_box.kind != RZ_BOX_PTR || source_box.as.obj == NULL ||
        rz_object_get_type(source_box.as.obj) != RZ_SIGNAL ||
        rz_object_tag(source_box.as.obj) != 0 || source_box.as.obj->header.refcount <= 0)
        return false;
    rz_signal_t *source = (rz_signal_t *)source_box.as.obj;
    if (source == sig || source->prev == NULL || source->next == NULL ||
        !rz_signal_updated(source) || source->head.kind != RZ_BOX_INT)
        return false;

    /* The exact borrowed formula consumes no references and returns an Int.
       The existing root ownership is transferred to the destination unchanged. */
    rz_box_t head = formula(2, (rz_box_t[]){capture, source->head});
    *result = rz_destination_signal(dest, head, root);
    return true;
}
#endif

static void rz_heap_advance_current(rz_channel_t chan, rz_box_t v)''')
s = once(s, '''    RZ_HEAP_STAT(destination_attempts, +=, 1);
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    rz_box_t result;
    if (!rz_try_advance_root_delay_fusion''', '''    RZ_HEAP_STAT(destination_attempts, +=, 1);
    rz_box_t result;
#if RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)
    if (!rz_try_replace_root_tail(sig, &dest, &result))
#endif
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    if (!rz_try_advance_root_delay_fusion''')
s = once(s, '''    rz_box_t result = rz_advance_root_destination(tail, chan, v, &dest);''', '''    result = rz_advance_root_destination(tail, chan, v, &dest);''')
s = once(s, '''    rz_box_t result = rz_advance_destination(tail, chan, v, &dest);''', '''    result = rz_advance_destination(tail, chan, v, &dest);''')
rt.write_text(s)
s = g.read_text()
assert 'rizz_var164 = rz_call(rz_builtin_add, 2, (rz_box_t[]){rizz_global, rizz_row});' in s
s = once(s, '#include "rizzo.h"', '''#if defined(RZ_HEAP_TAIL_REPLACEMENT) && RZ_HEAP_TAIL_REPLACEMENT
#define RZ_TAIL_REPLACEMENT_METADATA 1
#endif
#include "rizzo.h"''')
s = once(s, 'rz_box_t rizz_map_SCALAR_CONTINUATION0(size_t _, rz_box_t* args);', '''rz_box_t rizz_map_SCALAR_CONTINUATION0(size_t _, rz_box_t* args);

#if RZ_HEAP_TAIL_REPLACEMENT
/* Disposable exact-workbook metadata, not compiler-generated certification. */
static rz_fun *rz_tail_replacement_formula(rz_fun *fn) {
    if (fn == rizz_map_SCALAR_CONTINUATION_THUNK0) return rizz_sheet_dependent_value;
    return NULL;
}
#endif''')
g.write_text(s)

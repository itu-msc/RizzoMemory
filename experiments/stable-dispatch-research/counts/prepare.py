#!/usr/bin/env python3
"""Copy the pinned B workbook to scratch, add counters, build native and Wasm."""
import hashlib
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

here = Path(__file__).resolve().parent
repo = here.parents[2]
archive = Path(sys.argv[1]).resolve()
out = Path(sys.argv[2]).resolve()
out.mkdir(exist_ok=False)
base = archive / 'ready-f1-b'
scan = archive / 'scan-f1-b'
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
assert sha(base/'web/.build/spreadsheet-counted.c') == '2ef19587ab158dd9b99535c797396a78d90ef07e9dff49e09dbeb18d075d2bc1'
assert sha(base/'src/runtime/heap.h') == '88ccbd5e4e21d3e953c031d48508cd57f4a22ad2eeee087ca7fd31641f56b91c'
paths = [*sorted((base/'src/runtime').glob('*.h')), base/'web/spreadsheet-host.c',
         base/'web/.build/spreadsheet-counted.c', base/'web/.build/spreadsheet.c',
         *sorted((base/'web/src/spreadsheet').glob('*.js'))]
for p in paths:
    assert sha(p) == sha(scan/p.relative_to(base)), p
    dst = out/p.relative_to(base)
    dst.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(p, dst)
shutil.copy2(base/'web/package.json', out/'web/package.json')
source = {str(p.relative_to(base)):sha(p) for p in paths}
runtime = out/'src/runtime'
added = []
def inc(field):
    if field not in added: added.append(field)
    return f'RZ_HEAP_STAT({field}, +=, 1);'
def replace(s, old, new):
    assert s.count(old) == 1, (old, s.count(old))
    return s.replace(old, new)

p = runtime/'heap.h'
s = p.read_text()
# Count root tick checks separately from recursive tick nodes and inner SYNC checks.
s = replace(s, '    if (!rz_ticked(tail, chan, v))\n        return;', f'''    {inc('root_tick_checks')}
    if (!rz_ticked(tail, chan, v))
    {{
        {inc('root_tick_rejects')}
        return;
    }}
    {inc('root_tick_accepts')}''')
s = replace(s, '        bool ticked1 = rz_ticked(v1, chan, v);', f"        RZ_HEAP_STAT(inner_tick_checks, +=, 2);\n        bool ticked1 = rz_ticked(v1, chan, v);")
added.append('inner_tick_checks')
# Limit edits to the implementation of tick, not its declaration.
tickstart = s.index('static bool rz_ticked(rz_object_t *later, rz_channel_t chan, rz_box_t v)\n{')
prefix, suffix = s[:tickstart], s[tickstart:]
marker = '    switch (rz_object_tag(later))'
suffix = suffix.replace(marker, f"    {inc('tick_nodes')}\n"+marker, 1)
for tag in ['NEVER','APP','WAIT','WATCH','TAIL','SYNC']:
    suffix = suffix.replace(f'    case RZ_TAG_LATER_{tag}:', f'    case RZ_TAG_LATER_{tag}:\n        {inc("tick_"+tag.lower())}', 1)
# The generic advance switch is the second Later switch.
advance = suffix.index('/** Advances a value')
suffix = suffix[:advance]+suffix[advance:].replace(marker, f"    {inc('advance_nodes')}\n"+marker,1)
s = prefix+suffix
s = replace(s, '    if (rz_object_tag(later) != RZ_TAG_LATER_APP)', f"    {inc('root_destination_entries')}\n    if (rz_object_tag(later) != RZ_TAG_LATER_APP)")
s = replace(s, '    if (!old_head_is_int ||', f"    {inc('retention_inspections')}\n    if (!old_head_is_int ||")
s = replace(s, '    rz_box_t head = formula(2,', f"    {inc('retention_hits')}\n    rz_box_t head = formula(2,")
s = replace(s, '    if (rz_object_get_type(later) != RZ_OBJECT ||\n        rz_object_tag(later) != RZ_TAG_LATER_APP', f"    {inc('root_fusion_inspections')}\n    if (rz_object_get_type(later) != RZ_OBJECT ||\n        rz_object_tag(later) != RZ_TAG_LATER_APP")
s = replace(s, '    rz_fun *target = rz_shared_root_target(thunk->fun, &formula);', f"    {inc('shared_target_lookups')}\n    rz_fun *target = rz_shared_root_target(thunk->fun, &formula);")
s = replace(s, '    /* Match the ownership order of forcing Delay,', f"    {inc('fusion_hits')}\n    /* Match the ownership order of forcing Delay,")
s = replace(s, '    rz_heap_seed(chan);', f"    {inc('seed_calls')}\n    rz_heap_seed(chan);")
s = replace(s, '    rz_heap_updating = true;', f"    {inc('heap_updates')}\n    rz_heap_updating = true;")
s = replace(s, 'static inline rz_box_t rz_advance_delayed(rz_box_t delayed) {', f"static inline rz_box_t rz_advance_delayed(rz_box_t delayed) {{\n    {inc('delay_dispatches')}")
p.write_text(s)

p = runtime/'heap_index.h'
s = p.read_text()
s = replace(s, '    unsigned mask = RZ_DEP_TAIL;\n    bool checked_watch = false;', f'''    {inc('notify_calls')}
    if (source->prev == &rz_heap_head)
        {inc('notify_first_source')}
    if (source->dependents == NULL)
        {inc('notify_empty')}
    unsigned mask = RZ_DEP_TAIL;
    bool checked_watch = false;''')
s = replace(s, '        RZ_HEAP_STAT(dependent_edge_visits, +=, 1);', f"        RZ_HEAP_STAT(dependent_edge_visits, +=, 1);\n        {inc('notify_order_tests')}\n        if (source->prev == &rz_heap_head)\n            {inc('notify_first_source_edges')}")
s = replace(s, '            continue;\n        if (edge->trigger.mask == RZ_DEP_WATCH', f"        {{\n            {inc('notify_order_rejects')}\n            continue;\n        }}\n        if (edge->trigger.mask == RZ_DEP_WATCH")
s = replace(s, '            checked_watch = true;', f"            {inc('notify_watch_tests')}\n            checked_watch = true;")
s = replace(s, '        if ((edge->trigger.mask & mask) != 0)', f"        {inc('notify_mask_tests')}\n        if ((edge->trigger.mask & mask) != 0)")
s = replace(s, '    for (rz_signal_t *sig = current->prev; sig->queue_pos == RZ_HEAP_UNINDEXED; sig = sig->prev)\n    {', f'''    {inc('survivor_calls')}
    for (rz_signal_t *sig = current->prev; sig->queue_pos == RZ_HEAP_UNINDEXED; sig = sig->prev)
    {{
        {inc('survivor_attaches')}''')
s = replace(s, '    int cmp = rz_heap_compare_triggers(edge->trigger, trigger);', f"    {inc('singleton_compares')}\n    int cmp = rz_heap_compare_triggers(edge->trigger, trigger);")
# Count actual queue order comparisons, preserving the short-circuit evaluation.
for expr in ['sig->order < rz_heap_queue[(pos - 1) / 2]->order',
             'rz_heap_queue[child + 1]->order < rz_heap_queue[child]->order',
             'sig->order <= rz_heap_queue[child]->order']:
    s = s.replace(expr, f"(RZ_HEAP_STAT(queue_order_compares, +=, 1), {expr})")
added.append('queue_order_compares')
s = replace(s, '    if (sig->queue_pos == 0)\n        return;', f"    if (sig->queue_pos == 0)\n        return;\n    {inc('queue_removes')}")
p.write_text(s)

p = runtime/'heap_blocks.h'
s = p.read_text()
s = replace(s, '    uint32_t previous = block->ready;\n    block->ready &=', f"    uint32_t previous = block->ready;\n    if (previous & (UINT32_C(1) << (sig->block_slot - 1)))\n        {inc('ready_bit_clears')}\n    block->ready &=")
s = replace(s, '    if (previous != 0 && block->ready == 0)\n        rz_heap_block_refresh_ready(block);', f"    if (previous != 0 && block->ready == 0)\n    {{\n        {inc('block_deactivations')}\n        rz_heap_block_refresh_ready(block);\n    }}")
s = replace(s, '    if (a->block == b->block)\n        return a->block_slot < b->block_slot;', f"    if (a->block == b->block)\n    {{\n        {inc('order_same_block')}\n        return a->block_slot < b->block_slot;\n    }}")
s = replace(s, '    return rz_heap_block_rank(a->block) <', f"    {inc('order_rank_pairs')}\n    return rz_heap_block_rank(a->block) <")
p.write_text(s)
p = runtime/'heap.h'
s = p.read_text()
s = replace(s, '} rz_heap_stats;', '\n'.join('    uint64_t '+f+';' for f in added)+'\n} rz_heap_stats;')
p.write_text(s)
fields = [f.strip() for group in re.findall(r'uint64_t ([^;]+);', re.search(r'static struct\s*\{(.*?)\}\s*rz_heap_stats;',s,re.S)[1]) for f in group.split(',')]
# Byte quantities are architecture-specific. Retain them in raw reports but not signature checks.
fields += ['workbook_nodes','workbook_attachments','steps','visits',*['formula_'+x for x in 'LRJSDC']]
(out/'fields.json').write_text(json.dumps(fields))
wrapper = '#include "spreadsheet-host.c"\nint32_t *count_data(void) {\n'
wrapper += 'static int32_t data[%d];\n'%len(fields)
expressions = ['rz_heap_stats.'+f for f in fields[:-10]]+['rz_heap_size','attachments','steps','scanned_nodes']+['formulas[COUNT_'+x+']' for x in 'LRJSDC']
assert len(expressions)==len(fields)
wrapper += '\n'.join(f'assert({v} <= INT32_MAX); data[{i}] = (int32_t){v};' for i,v in enumerate(expressions))
wrapper += '\nreturn data; }\n'
wrapper += '''
#ifndef __EMSCRIPTEN__
static void write_record(int effective, int rows) {
    int32_t n=effective;
    assert(fwrite(&n,4,1,stdout)==1);
    assert(fwrite(count_data(),4,sizeof(((int32_t[FIELD_COUNT]){0}))/4,stdout)==FIELD_COUNT);
    if (rows) assert(fwrite(sheet_collect(0,rows),4,rows*COLUMN_COUNT,stdout)==(size_t)rows*COLUMN_COUNT);
}
int main(void) {
    int rows,n;
    assert(scanf("%d", &rows)==1 && sheet_start(rows));
    write_record(0, rows);
    while (scanf("%d", &n)==1) {
        assert(n>=0 && n<=MAX_ACTIONS);
        for (int i=0;i<n;i++) assert(scanf("%d%d%d",&actions[i][0],&actions[i][1],&actions[i][2])==3);
        write_record(sheet_apply(n),rows);
    }
    sheet_dispose();
    write_record(0,0);
}
#endif
'''
(out/'driver.c').write_text(wrapper.replace('FIELD_COUNT',str(len(fields))))
manifest = {'archive':str(archive), 'inputs':source, 'commands':{}, 'artifacts':{},'scratchSources':{}}
for p in [*runtime.glob('*.h'),out/'driver.c',out/'fields.json']:
    manifest['scratchSources'][str(p.relative_to(out))]=sha(p)
emcc = '/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc'
ho = repo/'experiments/ho-auto-policy/ho-auto.h'
manifest['ho']=sha(ho)
manifest['originalEvidence'] = {str(p.relative_to(archive)):sha(p) for p in [
    archive/'prior-pins.sha256', archive/'node-verification.json',
    archive/'ready-f1-b.inputs.sha256', archive/'scan-f1-b.inputs.sha256',
    base/'mode.json',scan/'mode.json',
    base/'web/src/generated/spreadsheet-counted.wasm',scan/'web/src/generated/spreadsheet-counted.wasm',
    base/'web/src/generated/spreadsheet.wasm',scan/'web/src/generated/spreadsheet.wasm',
]}
manifest['toolchains'] = {t:subprocess.check_output([t,'--version'],text=True).splitlines()[0] for t in ['cc',emcc,'node']}
exports = ['sheet_start','sheet_tx_data','sheet_apply','sheet_collect','sheet_dispose','sheet_stats_data','sheet_scheduler_mode','sheet_experiment_flags','count_data']
for mode,sched,defer,stable in [('ready4',4,1,2),('delta',3,0,2),('scan',0,0,0)]:
    common = ['-O2','-include',str(ho),'-DRZ_HEAP_DESTINATION=1',f'-DRZ_HEAP_SCHEDULER={sched}',f'-DRZ_HEAP_DEFER_BLOCKS={defer}',f'-DRZ_HEAP_STABLE_TAIL={stable}','-DRZ_HEAP_CHANNEL_HEADS=0','-DRZ_HEAP_DELAY_FUSION=1','-DRZ_HEAP_TAIL_REPLACEMENT=1','-DSHEET_SCHEDULER_BUILD','-DSHEET_INSTRUMENT','-I',str(runtime),'-I',str(out/'web'),'-I',str(out/'web/.build'),str(out/'driver.c')]
    native = ['cc','-std=gnu11',*common,'-o',str(out/mode),'-lm']
    wasm = [emcc,*common,'--no-entry','-sMODULARIZE=1','-sEXPORT_ES6=1','-sENVIRONMENT=web','-sALLOW_MEMORY_GROWTH=1','-sABORTING_MALLOC=0','-sEXPORTED_RUNTIME_METHODS=HEAP32,HEAPU8','-sEXPORTED_FUNCTIONS='+','.join('_'+f for f in exports),'-o',str(out/(mode+'.mjs'))]
    for cmd in [native,wasm]:
        subprocess.run(cmd, check=True)
    manifest['commands'][mode]={'native':native,'wasm':wasm}
    manifest['artifacts'][mode]={n:sha(out/n) for n in [mode,mode+'.mjs',mode+'.wasm']}
(out/'manifest.json').write_text(json.dumps(manifest,indent=2)+'\n')

#!/usr/bin/env python3
"""Adapted from spreadsheet-dense-followup/allocations/profile.py. Count exact archive source, never time."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import sys

LOCAL = Path(__file__).resolve().parent
HERE = LOCAL.parent.parent / "continuation-allocation/counts"
sys.path.insert(0, str(HERE.parent.parent / 'research-candidate'))
from runner import instrument_runtime, generated, once

parser = argparse.ArgumentParser()
parser.add_argument('scratch', type=Path)
parser.add_argument('--archive', type=Path, required=True, help='Exact native/Wasm build inputs')
parser.add_argument('--profile', choices=['lean-scan','lean-ready','lean-delta'], required=True)
parser.add_argument('--cc', default='cc')
parser.add_argument('--destination', type=int, choices=[0,1], default=1)
parser.add_argument('--delay-fusion', type=int, choices=[0,1], default=0)

parser.add_argument('--tail', type=int, choices=[0,1], default=0)
parser.add_argument('--emcc', default='emcc')
args = parser.parse_args()
dst = args.scratch.resolve()
dst.mkdir(exist_ok=False)
def run(cmd, **kw):
    with (dst/'commands.txt').open('a') as f: print(repr([str(x) for x in cmd]), file=f)
    subprocess.run([str(x) for x in cmd], check=True, **kw)
source = args.archive.resolve()
shutil.copytree(source/'src/runtime', dst/'src/runtime')
(dst/'web').mkdir()
shutil.copy(source/'web/spreadsheet-host.c', dst/'web/spreadsheet-host.c')
shutil.copy(source/'web/spreadsheet.rizz', dst/'web/spreadsheet.rizz')
shutil.copy(source/'web/package.json', dst/'web/package.json')
shutil.copytree(source/'web/src/spreadsheet', dst/'web/src/spreadsheet')
raw = dst/'spreadsheet.c'
shutil.copy(source/'web/.build/spreadsheet.c', raw)
instrument_runtime(dst/'src/runtime',dst/'profile-runtime')
generated(raw,dst/'spreadsheet-counted.c')
locations = {}
def loc(label):
    i = len(locations)+1
    locations[str(i)] = label
    return i

# Annotate actual generated RHS source sites. Save original source line numbers.
# Only object allocation families inherit this context; scheduler storage does not.
p = dst/'spreadsheet-counted.c'
s = raw.read_text()
assert re.sub(r'(?m)^[ \t]*\+\+dp\.(?:parent_zero_writes|direct_shared_dec);[^\n]*\n', '', p.read_text()) == s
fn = ''
out = []
rc_contexts = {}
for n,line in enumerate(s.splitlines(),1):
    m = re.match(r'^rz_box_t (\w+)\(size_t.*\{\s*$',line)
    if m:
        fn=m[1]
        formulas = {'left':'L','right':'R','diamond':'J','selected':'S','dependent':'D','child':'C'}
        for k,v in formulas.items():
            if fn == f'rizz_sheet_{k}_value':
                line += f'\n    ++formulas[COUNT_{v}];'
    if line.startswith('    ') and re.search(r'\brz_(?:ctor_var|lift_c_fun|destination_signal|make_ptr_sig|apply\w*|refcount_\w+|call\w*)\(',line):
        i=loc(f'generated:{n}:{fn}: {line.strip()}')
        indent = re.match(r'^\s*',line)[0]
        if re.search(r'\brz_(?:ctor_var|lift_c_fun|destination_signal|make_ptr_sig)\(',line):
            m = re.match(r'^(\s*rz_box_t \w+ = )(.*);$',line)
            assert m, line
            line=m[1]+f'PROBE_EXPR({i}, ({m[2]}));'
        else:
            if re.match(r'^\s*rz_refcount_(?:inc|dec)_box\(',line):
                rc=loc(f'rc:generated:{n}:{fn}: {line.strip()}')
                line=indent+f'++site_hits[{i}]; profile_rc_context = {rc};\n'+line+'\n'+indent+'profile_rc_context = 0;'
            else:
                line=indent+f'++site_hits[{i}];\n'+line
    if re.search(r'(--rz_fused_owner_\d+->header.refcount;)',line):
        line='    ++dp.direct_shared_dec; ++dp.pointer_dec;\n'+line
    if re.search(r'rz_fused_owner_\d+->header.refcount = 0;',line):
        line='    ++dp.parent_zero_writes;\n'+line
    out.append(line)
p.write_text('\n'.join(out)+'\n')

# Instrument real runtime allocator sites, with generated-site context only for
# ctor/PAP/signal allocations. Context is set only while forming an object.
rt=dst/'profile-runtime'
for f in sorted(rt.glob('*.h')):
    if f.name in ('metrics.h','allocation.h'): continue
    out=[]
    original=(dst/'src/runtime'/f.name).read_text().splitlines()
    orig_malloc=[(i,l.strip()) for i,l in enumerate(original,1) if re.search(r'\brz_malloc\(|\)malloc\(',l)]
    j=0
    for line in f.read_text().splitlines():
        if re.search(r'\brz_malloc\(|\bdp_malloc\(',line):
            n,orig=orig_malloc[j]; j+=1
            i=loc(f'runtime:{f.name}:{n}: {orig}')
            inherit = f.name=='core.h' and ('rz_object_fields_t* obj =' in line or 'rz_function_t* fun =' in line) or f.name=='heap.h' and 'rz_signal_t *sig =' in line
            line=re.sub(r'\b(?:rz_malloc|dp_malloc)\(',f'profile_malloc({i}, {int(inherit)}, ',line)
        out.append(line)
    assert j==len(orig_malloc),(f,j,orig_malloc)
    f.write_text('\n'.join(out)+'\n')

extra={}
def add(f, old, new):
    p=rt/f
    p.write_text(once(p.read_text(),old,new))
def track(f,old,name,statement):
    i=loc('counter:'+name)
    extra[name]=i
    add(f,old,old+'\n    '+statement.replace('@',str(i)))
# Actual no-op box checks, not pointer counters minus box counters.
track('core.h','++dp.box_dec_calls;','noop_box_dec','if (rz_is_boxed(box) || !box.as.obj) ++site_hits[@];')
track('core.h','++dp.box_inc_calls;','noop_box_inc','if (rz_is_boxed(box) || !box.as.obj) ++site_hits[@];')
track('core.h','size_t fun_arity = rz_function_get_arity(fun);','apply_total','++site_hits[@];')
track('core.h','/* var-app-full */','apply_full','++site_hits[@];')
track('core.h','/* var-app-part */','apply_partial','++site_hits[@];')
track('core.h','size_t n = fun->_base.header.num_fields;\n        /* Alternatively \'rz_box_t args[n + 1]\' but that doesn work for all C-compilers */','apply_full_unique','if (fun->_base.header.refcount == 1) ++site_hits[@];')
track('core.h','rz_refcount_inc_box(args[i] = fun_free_args->args[i]);','apply_capture_copy','++site_hits[@];')
track('core.h','rz_refcount_inc_box(args[i] = fun_free_args->args[i]);','apply_capture_pointer_unique','if (fun->_base.header.refcount == 1 && args[i].kind == RZ_BOX_PTR && args[i].as.obj) ++site_hits[@];')
track('core.h','rz_refcount_inc_box(args[i] = fun_free_args->args[i]);','apply_capture_pointer','if (args[i].kind == RZ_BOX_PTR && args[i].as.obj) ++site_hits[@];')
track('core.h','fun_args->args[i] = free_vars[i];','lift_capture_store','++site_hits[@];')
track('core.h','rz_refcount_dec_box(fun_args->args[i]);','pap_capture_release','++site_hits[@];')
track('core.h','++dp.callback1_fallbacks;','retained_saturated_captured','if (f.kind == RZ_BOX_PTR && f.as.obj && f.as.obj->header.obj_type == RZ_PARTIAL_APP && f.as.obj->header.refcount > 0 && f.as.obj->header.num_fields > 0 && f.as.obj->header.tag == f.as.obj->header.num_fields+1) ++site_hits[@];')
track('heap.h','case RZ_TAG_LATER_TAIL:\n    {\n        rz_box_t l = rz_object_get_field(later, 0);','unique_later_tail','if (later->header.refcount == 1) ++site_hits[@];')
# Two textual occurrences (root HO and ordinary app); use the exact function segment.
p=rt/'heap.h'; s=p.read_text()
old='rz_box_t arg_later = rz_object_get_field(later, 1);'
i=loc('counter:unique_later_app'); extra['unique_later_app']=i
# The ordinary and HO application sites are historical. The isolated fusion
# implementation adds its own successful root application, if present.
has_fusion_hook = 'RZ_HEAP_DELAY_FUSION_HIT();' in s
assert s.count(old)==2+int(has_fusion_hook)
s=s.replace(old,old+f'\n    if (later->header.refcount == 1) ++site_hits[{i}];')
p.write_text(s)
track('heap.h','rz_object_t* thunk = rz_unbox_ptr(rz_object_get_field(ptr_delayed, 0));','unique_delay','if (ptr_delayed->header.refcount == 1) ++site_hits[@];')

if has_fusion_hook:
    extra['delay_fusion_hits']=loc('counter:delay_fusion_hits')
    fusion_body=re.search(r'static rz_fun \*rz_delay_fusion_target\(rz_fun \*fn\) \{(.*?)\n\}', raw.read_text(), re.S)
    assert fusion_body
    targets=sorted(set(re.findall(r'if \(fn == \w+\) return (\w+);', fusion_body[1])))
    assert targets, "Fusion runtime has a hook but generated metadata has no targets"
    # The declaration precedes the runtime hook; the definition follows the
    # compiler's generated declarations. Only successful checks call this.
    p=rt/'heap.h'
    s=p.read_text()
    s=once(s, 'static rz_fun *rz_delay_fusion_target(rz_fun *fn);',
            'static rz_fun *rz_delay_fusion_target(rz_fun *fn);\n'
            'static void profile_fusion_hit(rz_fun *target, rz_box_t capture);')
    p.write_text(s)
    p=dst/'spreadsheet-counted.c'
    s=p.read_text()
    code=['#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)',
          'static void profile_fusion_hit(rz_fun *target, rz_box_t capture) {',
          f"    ++site_hits[{extra['delay_fusion_hits']}];"]
    for target in targets:
        name='fusion_target:'+target
        extra[name]=loc('counter:'+name)
        ptr='fusion_pointer_capture:'+target
        extra[ptr]=loc('counter:'+ptr)
        code += [f'    if (target == {target}) {{',
                 f'        ++site_hits[{extra[name]}];',
                 f'        if (capture.kind == RZ_BOX_PTR && capture.as.obj) ++site_hits[{extra[ptr]}];',
                 '        return;', '    }']
    code += ['    assert(0);', '}', '#endif']
    p.write_text(s+'\n'+'\n'.join(code)+'\n')

# Every counted RC mutation also gets an attribution bucket. Direct generated
# inc/dec calls inherit their source site; runtime-owned mutations use their
# own actual write site. These sums must equal the aggregate RC metric.
p=rt/'core.h'
s=p.read_text()
for field in ('pointer_inc','pointer_dec','parent_zero_writes'):
    rc=loc('rc:runtime:core.h:'+field)
    old='++dp.'+field+';'
    if old in s:
        s=s.replace(old,old+f' profile_rc_write({rc});')
p.write_text(s)
p=dst/'spreadsheet-counted.c'
s=p.read_text()
for field in ('pointer_dec','parent_zero_writes'):
    old='++dp.'+field+';'
    if old in s:
        rc=loc('rc:generated:direct:'+field)
        s=s.replace(old,old+f' profile_rc_write({rc});')
p.write_text(s)
if 'RZ_HEAP_TAIL_REPLACEMENT_HIT();' in (rt/'heap.h').read_text():
    extra['tail_replacement_hits']=loc('counter:tail_replacement_hits')
p=rt/'metrics.h'
s=p.read_text()
s+=f'''
enum {{ SITE_COUNT = {len(locations)+1} }};
static uint64_t site_hits[SITE_COUNT], site_mallocs[SITE_COUNT], site_bytes[SITE_COUNT];
static int active_site, profile_rc_context;
static inline void profile_rc_write(int fallback) {{
    ++site_hits[profile_rc_context ? profile_rc_context : fallback];
}}
#define PROBE_EXPR(id, expr) ({{ int previous_site = active_site; active_site = (id); ++site_hits[id]; rz_box_t result = (expr); active_site = previous_site; result; }})
static void *profile_malloc(int id, int inherit, size_t bytes) {{
    if (inherit && active_site) id = active_site;
    ++site_mallocs[id]; site_bytes[id] += bytes;
    return dp_malloc(bytes);
}}
'''
if has_fusion_hook:
    s+="#define RZ_HEAP_DELAY_FUSION_HIT() profile_fusion_hit(target, ARGS_OF(thunk)->args[0])\n"
if 'tail_replacement_hits' in extra:
    s+=f"#define RZ_HEAP_TAIL_REPLACEMENT_HIT() (++site_hits[{extra['tail_replacement_hits']}])\n"
p.write_text(s)
# The historical host only collects its ordinary counters. Add read-only exports;
# no change to sheet_apply or to the event. Values read before and after event replay.
host=dst/'web/spreadsheet-host.c'
host.write_text(host.read_text()+'''
uint64_t *sheet_profile_metrics(void) { return (uint64_t *)&dp; }
uint64_t *sheet_profile_hits(void) { return site_hits; }
uint64_t *sheet_profile_mallocs(void) { return site_mallocs; }
uint64_t *sheet_profile_bytes(void) { return site_bytes; }
int32_t sheet_profile_ho(void) { return RZ_HEAP_DESTINATION_HO; }
int32_t sheet_profile_fusion(void) { return RZ_HEAP_DELAY_FUSION; }
''')
metrics=re.search(r'#define FIELDS\(X\) (.*?)#define DECLARE',p.read_text(),re.S)
metadata={'original_host_sha256':hashlib.sha256((source/'web/spreadsheet-host.c').read_bytes()).hexdigest(),
          'locations':locations,'extra':extra,'metrics':re.findall(r'X\((\w+)\)',metrics[1]),
          'source_archive':str(source), 'profile':args.profile, 'delay_fusion':args.delay_fusion, 'tail_replacement':args.tail, 'destination':args.destination,
          'runtime_sha256':{str(f.relative_to(source)):hashlib.sha256(f.read_bytes()).hexdigest()
                            for f in sorted((source/'src/runtime').rglob('*.h'))},
          'generated_sha256':hashlib.sha256(raw.read_bytes()).hexdigest(),
          'source_sha256':{str(f.relative_to(dst)):hashlib.sha256(f.read_bytes()).hexdigest() for f in [dst/'web/spreadsheet.rizz',dst/'web/spreadsheet-host.c',dst/'spreadsheet-counted.c']}}
(dst/'metadata.json').write_text(json.dumps(metadata,indent=2)+'\n')
shutil.copy(LOCAL/'replay.mjs',dst/'web/replay-profile.mjs')
exports='_sheet_start,_sheet_tx_data,_sheet_apply,_sheet_collect,_sheet_dispose,_sheet_stats_data,_sheet_scheduler_mode,_sheet_experiment_flags,_sheet_scheduler_stats_data,_sheet_destination_stats_data,_sheet_profile_metrics,_sheet_profile_hits,_sheet_profile_mallocs,_sheet_profile_bytes,_sheet_profile_ho,_sheet_profile_fusion'
scheduler,defer,stable = {'lean-scan':(0,0,0), 'lean-ready':(4,1,2), 'lean-delta':(3,0,2)}[args.profile]
target=dst/args.profile
target.mkdir()
flags=['-O2','-include',HERE.parent.parent/'ho-auto-policy/ho-auto.h',
       f'-DRZ_HEAP_SCHEDULER={scheduler}',f'-DRZ_HEAP_DESTINATION={args.destination}',
       f'-DRZ_HEAP_DEFER_BLOCKS={defer}',f'-DRZ_HEAP_STABLE_TAIL={stable}','-DRZ_HEAP_CHANNEL_HEADS=0',f'-DRZ_HEAP_DELAY_FUSION={args.delay_fusion}',f'-DRZ_HEAP_TAIL_REPLACEMENT={args.tail}',
       '-DSHEET_INSTRUMENT','-DSHEET_SCHEDULER_BUILD','-I',rt,'-I',dst]
run([args.emcc,*flags,'--no-entry',host,
     '-sMODULARIZE=1','-sEXPORT_ES6=1','-sENVIRONMENT=web','-sALLOW_MEMORY_GROWTH=1','-sABORTING_MALLOC=0',
     '-sEXPORTED_RUNTIME_METHODS=HEAP32,HEAPU8',f'-sEXPORTED_FUNCTIONS={exports}',
     '-o',target/'spreadsheet-counted.mjs'],cwd=dst)
run([args.cc,'-std=gnu11',*flags,'-DSHEET_PROFILE','-I',dst/'web',
     HERE.parent/'measurement/native.c','-o',target/'native-profile','-lm'],cwd=dst)
metadata['artifacts']={p.name:hashlib.sha256(p.read_bytes()).hexdigest() for p in target.iterdir()}
(dst/'metadata.json').write_text(json.dumps(metadata,indent=2)+'\n')

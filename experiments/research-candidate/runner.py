#!/usr/bin/env python3
"""Focused cross-revision actual application and managed HO comparison. Timing never compiles."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import statistics
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
CON = HERE.parent / "consolidated"
sys.path.insert(0, str(CON))
import bench as con
from profile import instrument_driver

CASES = {k: con.CASES[k] for k in ('sheet-sparse','sheet-dense','sheet-mixed','dashboard-sparse','dashboard-dense','list-heavy','list-unique','list-shared','todo','web-frp')}
CASES.update({'ho-list-sparse':['list',32,4064,64], 'ho-list-dense':['list',1024,0,64],
              'ho-adverse-scan':['map-scan',1024,0,64], 'ho-adverse-sparse':['map-scan',32,4064,64], 'ho-controls':['controls']})
CORE = tuple(k for k in CASES if not k.startswith('ho-'))
HO = tuple(k for k in CASES if k.startswith('ho-'))
KEY = ('list-unique','list-shared','list-heavy','dashboard-sparse','dashboard-dense','sheet-sparse','sheet-dense')
# name: pin, reuse, perceus, list, typed, scheduler, HO, selection
COMBINED = '4-defer-single-dest'
VARIANTS = {
 'published-scan': ('c299016',None,None,None,None,'0',None,CORE+HO),
 'published-ready': ('c299016',None,None,None,None,'4',None,CORE+HO),
 'combined-off': ('9faacb6','hybrid','off',None,None,COMBINED,None,CORE+HO),
 'combined-stores': ('9faacb6','hybrid','both-stores',None,None,COMBINED,None,CORE+HO),
 'candidate-off': ('966f97f','hybrid','off','both','off',COMBINED,'auto',CORE+HO),
 'candidate-stores': ('966f97f','hybrid','both-stores','both','off',COMBINED,'auto',CORE+HO),
 'candidate-no-ho': ('966f97f','hybrid','both-stores','both','off',COMBINED,'0',KEY+HO),
 'candidate-scan': ('966f97f','hybrid','both-stores','both','off','0-dest','auto',('dashboard-dense','sheet-dense','list-heavy')+HO),
 'candidate-delta': ('966f97f','hybrid','both-stores','both','off','3-single-dest','auto',('dashboard-sparse','sheet-sparse','sheet-mixed')),
 'list-ho-ready': ('5f34c8e','hybrid','both-stores','both','off','4-dest','auto',KEY+HO),
 'candidate-ready': ('966f97f','hybrid','both-stores','both','off','4-dest','auto',KEY+HO),
}
# Each comparison is a separate alternating adjacent pair. No cross-run pairing.
PAIRS = [('published-scan','candidate-stores'),('published-ready','candidate-stores'),
 ('combined-off','candidate-off'),('combined-stores','candidate-stores'),
 ('candidate-off','candidate-stores'),('candidate-no-ho','candidate-stores'),
 ('candidate-stores','candidate-scan'),('candidate-stores','candidate-delta'),
 ('list-ho-ready','candidate-ready')]
TIMING_CASES = KEY + tuple(k for k in HO if k != 'ho-controls')

def sha(p): return hashlib.sha256(Path(p).read_bytes()).hexdigest()
def hashes(p): return {str(f.relative_to(p)):sha(f) for f in sorted(p.rglob('*')) if f.is_file()}
def once(s,a,b):
    assert s.count(a)==1,(a,s.count(a))
    return s.replace(a,b)
def read(p):
    with (gzip.open(p,'rt') if str(p).endswith('.gz') else open(p)) as f: return json.load(f)
def save(p,r):
    with (gzip.open(p,'xt') if str(p).endswith('.gz') else open(p,'x')) as f: json.dump(r,f,indent=2); f.write('\n')

def instrument_runtime(src,d):
    shutil.copytree(src,d)
    shutil.copy(HERE/'metrics.h',d/'metrics.h')
    (d/'allocation.h').write_text('#pragma once\n#include "metrics.h"\n#define rz_malloc dp_malloc\n#define rz_free dp_free\n')
    core=d/'core.h'; s=core.read_text()
    for a,b in [
      ('if (obj) obj->header.refcount++;','if (obj) { ++dp.pointer_inc; if (obj->header.obj_type == RZ_PARTIAL_APP) ++dp.pap_inc; obj->header.refcount++; }'),
      ('rz_refcount_t new_count = --obj->header.refcount;','++dp.pointer_dec; if (obj->header.obj_type == RZ_PARTIAL_APP) ++dp.pap_dec;\n    rz_refcount_t new_count = --obj->header.refcount;'),
      ('static inline void rz_refcount_dec_box(rz_box_t box) {','static inline void rz_refcount_dec_box(rz_box_t box) {\n    ++dp.box_dec_calls;'),
      ('static inline void rz_refcount_inc_box(rz_box_t box) {','static inline void rz_refcount_inc_box(rz_box_t box) {\n    ++dp.box_inc_calls;'),
      ('rz_function_t* fun = (rz_function_t*) rz_malloc(size);','++dp.pap_alloc; dp.pap_bytes += size;\n    rz_function_t* fun = (rz_function_t*) rz_malloc(size);'),
      ('    rz_free(fun);','    ++dp.pap_free; rz_free(fun);')]: s=once(s,a,b)
    if 'obj->header.refcount = 0;' in s:
        s=once(s,'if (!keep_storage)\n        obj->header.refcount = 0;','if (!keep_storage) {\n        ++dp.parent_zero_writes; obj->header.refcount = 0;\n    }')
    for n in (1,2):
        pattern=f'static inline rz_box_t rz_apply{n}_retained('
        if pattern not in s: continue
        start=s.index(pattern); end=s.index('\n}',start)+2
        fn=s[start:end]
        fn=once(fn,'if (fn)\n        return fn(',f'if (fn) {{\n        ++dp.callback{n}_hits;\n        return fn(')
        fn=once(fn,'    rz_refcount_inc_box(f);',f'    }}\n    ++dp.callback{n}_fallbacks;\n    rz_refcount_inc_box(f);')
        s=s[:start]+fn+s[end:]
    core.write_text(s)
    heap=d/'heap.h'; s=heap.read_text()
    s=once(s,'rz_refcount_dec_box(sig->head);\n'+('#if RZ_HEAP_DESTINATION' if '#if RZ_HEAP_DESTINATION\n    rz_destination_t dest' in s else '    rz_box_t result = rz_advance(tail, chan, v);'),
              'rz_refcount_dec_box(sig->head);\n    ++dp.advances;\n'+('#if RZ_HEAP_DESTINATION' if '#if RZ_HEAP_DESTINATION\n    rz_destination_t dest' in s else '    rz_box_t result = rz_advance(tail, chan, v);'))
    if 'return rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);' in s:
        s=once(s,'return rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);','++dp.ho_forward; return rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);')
    heap.write_text(s)
    rizzo=d/'rizzo.h'; s=rizzo.read_text()
    for ty in ('rz_signal_list_t','rz_port_output_list_t'):
        s=once(s,f'({ty} *)malloc(',f'({ty} *)dp_malloc(')
        s=once(s,f'({ty} *)realloc(',f'({ty} *)dp_realloc(')
    rizzo.write_text(s)

def generated(src,dst):
    s=src.read_text()
    s,n=re.subn(r'(?m)^(\s*)(--rz_fused_owner_\d+->header\.refcount;)$',r'\1++dp.direct_shared_dec; ++dp.pointer_dec;\n\1\2',s)
    s,z=re.subn(r'(?m)^(\s*)(rz_fused_owner_\d+->header\.refcount = 0;)$',r'\1++dp.parent_zero_writes;\n\1\2',s)
    assert len(re.findall(r'->header\.refcount\s*=\s*0;',s))==z
    assert len(re.findall(r'--\w+->header\.refcount;',s))==n
    dst.write_text(s)
    return {'direct_shared_dec_sites':n,'direct_zero_write_sites':z,'ho_adapters': 'RZ_DESTINATION_HO_ADAPTERS' in s,
            'retained_callback_sites':len(re.findall(r'\brz_apply[12]_retained\(',s))}

CONFIG = r'''static void candidate_config(void) {
    printf(",\"configuration\":{\"scheduler\":%d", RZ_HEAP_SCHEDULER);
#ifdef RZ_HEAP_DESTINATION
    printf(",\"destination\":%d", RZ_HEAP_DESTINATION);
#endif
#ifdef RZ_HEAP_DEFER_BLOCKS
    printf(",\"defer_blocks\":%d", RZ_HEAP_DEFER_BLOCKS);
#endif
#ifdef RZ_HEAP_STABLE_TAIL
    printf(",\"stable_tail\":%d", RZ_HEAP_STABLE_TAIL);
#endif
#ifdef RZ_HEAP_CHANNEL_HEADS
    printf(",\"channel_heads\":%d", RZ_HEAP_CHANNEL_HEADS);
#endif
#ifdef RZ_HEAP_DESTINATION_HO
    printf(",\"ho\":%d", RZ_HEAP_DESTINATION_HO);
#endif
    printf("}");
}
'''
def snapshot(fields,managed=False):
    return r'''static void snapshot(const char *name) {
    printf(",\"%s\":{\"signals\":%zu", name, rz_heap_size);
#ifdef DP_PROFILE
    printf(",\"profile\":"); dp_print();
#ifdef RZ_HEAP_STATS
''' + ''.join(f'    printf(",\\\"{k}\\\":%" PRIu64, rz_heap_stats.{k});\n' for k in fields) + r'''#endif
#endif
    printf("}");
}
'''

def prepare_drivers(tmp, runtime):
    # Exact consolidated fixture/oracle; adapt only diagnostic output and includes.
    tmp.mkdir(); instrument_driver(ROOT,tmp)
    fields=['destination_attempts','destination_hits','scan_visits','candidate_visits','block_moves','block_splits','block_merges','delta_nodes','index_bytes']
    heap=(runtime/'heap.h').read_text()
    fields=[k for k in fields if re.search(r'\b'+k+r'\b',heap.split('} rz_heap_stats;')[0])]
    raw=(ROOT/'experiments/destination-passing/driver.c').read_text()
    start=raw.index('static void snapshot('); end=raw.index('#ifndef DP_DRIVER_MAIN',start)
    raw=raw[:start]+snapshot(fields)+raw[end:]
    # Two host output printers share identical format and argument lines.
    pattern=r'    printf\("[,]\\"configuration\\".*?RZ_HEAP_CHANNEL_HEADS\);'
    raw,n=re.subn(pattern,'    candidate_config();',raw,flags=re.S); assert n==1
    raw=raw.replace('static void snapshot(',CONFIG+'static void snapshot(',1)
    (tmp/'base-driver.c').write_text(raw)
    app=tmp/'app-driver.c'; s=app.read_text()
    s=once(s,f'#include "{ROOT}/experiments/destination-passing/driver.c"','#include "base-driver.c"')
    s,n=re.subn(pattern,'    candidate_config();',s,flags=re.S); assert n==1
    app.write_text(s)
    # Old host has diagnostic-only feature mask referring to absent defines.
    # Guard that function without changing actual sheet setup/apply/collect.
    host=tmp/'sheet-host.inc'; h=host.read_text()
    if 'destination_attempts' not in fields:
        h=once(h,'int32_t sheet_experiment_flags(void)','static int32_t sheet_experiment_flags_unavailable(void)')
        h=once(h,'return RZ_HEAP_DESTINATION | (RZ_HEAP_DEFER_BLOCKS << 1)\n        | (RZ_HEAP_STABLE_TAIL << 2) | (RZ_HEAP_CHANNEL_HEADS << 4);','return -1;')
    host.write_text(h)
    dh=(ROOT/'experiments/destination-higher-order/host.c').read_text()
    start=dh.index('static void snapshot('); end=dh.index('static void finish(',start)
    dh=dh[:start]+CONFIG+snapshot(fields)+dh[end:]
    dh=dh.replace('#ifndef DH_COUNT','#ifndef DP_PROFILE')
    dh=once(dh,'    snapshot("setup");','    candidate_config();\n    snapshot("setup");') if dh.count('    snapshot("setup");')==1 else dh.replace('    snapshot("setup");','    candidate_config();\n    snapshot("setup");')
    dh=once(dh,'    snapshot("teardown");\n    free(rz_global_output_signals);\n    free(rz_global_port_output_signals);\n    rz_heap_init();','''    rz_heap_init();
#ifdef DP_PROFILE
    dp_free(rz_global_output_signals); dp_free(rz_global_port_output_signals);
#else
    free(rz_global_output_signals); free(rz_global_port_output_signals);
#endif
    snapshot("teardown");''')
    (tmp/'ho-driver.c').write_text(dh)
    return fields

def same(a,b):
    for k in ('digest','event_digests','kind','active','idle','event_count'):
        assert a.get(k)==b.get(k),(k,a.get(k),b.get(k))
    for phase in ('setup','events','teardown'):
        assert a[phase]['signals']==b[phase]['signals'],phase

def validate(a,b,expected):
    same(a,b); assert a['configuration']==b['configuration']==expected,(a['configuration'],expected)
    assert a['teardown']['signals']==0
    c=a['teardown']['profile']['counts']; assert c['live_requested_bytes']==0 and c['malloc_calls']==c['free_calls'] and c['pap_alloc']==c['pap_free'],c
    assert c['malloc_requested_bytes']+c['realloc_new_bytes']==c['free_requested_bytes']+c['realloc_old_bytes']
    lo=a['setup']['profile']['counts']; hi=a['events']['profile']['counts']
    assert lo['peak_requested_bytes']<=hi['peak_requested_bytes']
    delta={k:hi[k]-lo[k] for k in hi if k not in ('peak_requested_bytes','live_requested_bytes')}
    delta['peak_requested_bytes']=hi['peak_requested_bytes']
    delta.update({k:a['events'][k]-a['setup'][k] for k in a['events'] if k not in ('signals','profile')})
    assert delta['pointer_dec']>=delta['direct_shared_dec']
    if 'destination_attempts' in delta:
        assert delta['destination_attempts']==delta['advances']*expected['destination']
        assert delta['destination_hits']<=delta['destination_attempts']
    return delta

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('mode',choices=('prepare','count','timing'))
    p.add_argument('--archives',type=Path); p.add_argument('--work',type=Path,required=True)
    p.add_argument('--output',type=Path,required=True); p.add_argument('--wasm',action='store_true')
    p.add_argument('--cpu',type=int,default=4); p.add_argument('--pairs',type=int,default=6)
    p.add_argument('--counts',type=Path); p.add_argument('--variant',action='append',choices=VARIANTS)
    p.add_argument('--case',action='append',choices=CASES)
    a=p.parse_args(); assert not a.output.exists(); assert a.cpu in os.sched_getaffinity(0)
    work=a.work.resolve(); target='wasm' if a.wasm else 'native'; commands=[]
    env={k:v for k,v in os.environ.items() if not k.startswith('RIZZO_')}
    def run(cmd,cwd=ROOT):
        cmd=list(map(str,cmd)); commands.append({'cwd':str(cwd),'argv':cmd})
        proc=subprocess.run(cmd,cwd=cwd,env=env,capture_output=True,text=True)
        if proc.returncode: raise RuntimeError(f'{shlex.join(cmd)}\n{proc.stderr}\n{proc.stdout[-4000:]}')
        return proc.stdout
    def replay(path,case):
        assert sha(path)==manifest['binaries'][str(path)]
        if a.wasm: assert sha(path.with_suffix('.wasm'))==manifest['binaries'][str(path.with_suffix('.wasm'))]
        return json.loads(run(['taskset','-c',a.cpu,*(['node'] if a.wasm else []),path,*CASES[case]]))
    variants=a.variant or list(VARIANTS); cases=a.case or list(CASES)
    if a.mode=='prepare':
        assert a.archives and not work.exists(); work.mkdir(parents=True)
        cc=shlex.split(os.getenv('EMCC','emcc') if a.wasm else os.getenv('CC','cc'))
        flags=['-O3','-std=c11']+(['-sENVIRONMENT=node','-sEXIT_RUNTIME=1','-sALLOW_MEMORY_GROWTH=1'] if a.wasm else [])
        src,input_hashes=con.source(); (work/'app.rizz').write_text(src)
        shutil.copy(HERE.parent/'destination-higher-order/model.rizz',work/'ho.rizz')
        manifest={'target':target,'revision':run(['git','rev-parse','HEAD']).strip(),'build_manifest_sha256':sha(a.archives/'build-reference.json'),
                  'cc':run([*cc,'--version']),'node':run(['node','--version']).strip() if a.wasm else None,
                  'ocaml':run(['opam','exec','--','ocamlc','-version']).strip(),'dune':run(['opam','exec','--','dune','--version']).strip(),
                  'source_sha256':{'app':sha(work/'app.rizz'),'ho':sha(work/'ho.rizz')},'inputs':input_hashes,'flags':flags,
                  'runner_sha256':sha(__file__),'metrics_sha256':sha(HERE/'metrics.h'),'references':{},'generated':{},'binaries':{},'variants':{},'commands':commands}
        for v in variants:
            pin,reuse,perceus,lp,typed,mode,ho,selected=VARIANTS[v]
            selected=[k for k in selected if k in cases]
            if not selected: continue
            archive=(a.archives/pin).resolve(); runtime=archive/'src/runtime'; exe=archive/'_build/default/src/bin/main.exe'; ref=work/pin
            if not ref.exists():
                ref.mkdir(); instrument_runtime(runtime,ref/'runtime'); diag=prepare_drivers(ref/'drivers',runtime)
                manifest['references'][pin]={'commit':run(['git','rev-parse',pin]).strip(),'compiler':str(exe),'compiler_sha256':sha(exe),'stdlib':hashes(archive/'src/stdlib'), 'runtime':hashes(runtime),'profile_runtime':hashes(ref/'runtime'),'driver':hashes(ref/'drivers'),'diagnostic_fields':diag}
            mode_flags=con.dp.mode_flags(mode); expected=dict(zip(('scheduler','destination','defer_blocks','stable_tail','channel_heads'),map(lambda x:int(x.split('=')[1]),mode_flags)))
            if pin=='c299016': mode_flags=mode_flags[:1]; expected={'scheduler':expected['scheduler']}
            if ho is not None:
                mode_flags+=['-include',str(HERE.parent/'ho-auto-policy/ho-auto.h')]
                if ho=='0': mode_flags+=['-DRZ_HEAP_DESTINATION_HO=0']
                expected['ho']=int(ho=='auto' and expected['scheduler']==4 and expected['destination']==1)
            cflags=[] if reuse is None else ['--reuse-mode',reuse,'--perceus',perceus]
            if lp is not None: cflags+=['--list-performance',lp,'--typed-backend',typed]
            manifest['variants'][v]={'pin':pin,'compiler_flags':cflags,'runtime_flags':mode_flags,'configuration':expected,'cases':selected}
            for group in ('app','ho'):
                if not any(k.startswith('ho-')==(group=='ho') for k in selected): continue
                policy=ref/f'{reuse}-{perceus}-{lp}-{typed}-{group}'; counted=policy/'counted'
                if not policy.exists():
                    policy.mkdir(); counted.mkdir()
                    run([exe,*cflags,'--overwrite-stdpath',archive/'src/stdlib',work/f'{group}.rizz','-o',policy/'model'],archive)
                    meta=generated(policy/'model.c',counted/'model.c'); manifest['generated'][str(policy)]=dict(meta,plain=sha(policy/'model.c'),counted=sha(counted/'model.c'))
                driver=ref/'drivers'/f'{group}-driver.c'
                for count in (False,True):
                    binary=work/(f'{v}-{group}-'+('counted' if count else 'plain')+('.cjs' if a.wasm else ''))
                    run([*cc,*flags,*mode_flags,*(['-DDP_PROFILE','-DRZ_HEAP_STATS'] if count else []),f'-I{ref/"runtime" if count else runtime}',f'-I{counted if count else policy}',f'-I{CON}',f'-I{ref/"drivers"}',driver,'-o',binary,'-lm'])
                    manifest['binaries'][str(binary)]=sha(binary)
                    if a.wasm: manifest['binaries'][str(binary.with_suffix('.wasm'))]=sha(binary.with_suffix('.wasm'))
                print(v,group,'prepared',flush=True)
        save(a.output,manifest); return
    manifest=read(work/'manifest.json'); assert manifest['target']==target
    def binary(v,c,count): return work/(f'{v}-'+('ho' if c.startswith('ho-') else 'app')+'-'+('counted' if count else 'plain')+('.cjs' if a.wasm else ''))
    result={'target':target,'manifest_sha256':sha(work/'manifest.json'),'cpu':a.cpu,'commands':commands,'rows':{}}
    if a.mode=='count':
        historical=read(CON/'results'/('wasm-counts.json.gz' if a.wasm else 'native-counts.json.gz'))
        for c in cases:
            rows=result['rows'][c]={}
            for v in variants:
                cfg=manifest['variants'].get(v)
                if cfg is None or c not in cfg['cases']: continue
                x=replay(binary(v,c,True),c); y=replay(binary(v,c,False),c)
                delta=validate(x,y,cfg['configuration'])
                for old in rows.values(): same(x,old['counted'])
                row={'counted':x,'plain':y,'event_delta':delta}; rows[v]=row
                if c in CORE and v in ('combined-off','combined-stores'):
                    label=f'hybrid/{"off" if v=="combined-off" else "both-stores"}/{COMBINED}'
                    prior=historical['cases'].get(c,{}).get(label)
                    if prior:
                        old=prior['profile']; same(x,old)
                        keys=('malloc_calls','malloc_requested_bytes','pointer_inc','pointer_dec','box_inc_calls','box_dec_calls','parent_zero_writes','advances')
                        mismatches={k:[old['event_delta'][k],delta[k]] for k in keys if old['event_delta'][k]!=delta[k]}
                        assert not mismatches,(c,v,mismatches)
                        assert old['events']['profile']['counts']['peak_requested_bytes']==delta['peak_requested_bytes']
                        row['archived_control']={'archive':'consolidated','variant':label,'matched':list(keys)+['digest','signals','peak_requested_bytes']}
                print(c,v,'PASS',flush=True)
        save(a.output,result); return
    assert a.counts and a.pairs>=2 and a.pairs%2==0
    counts=read(a.counts); assert counts['manifest_sha256']==result['manifest_sha256'] and counts['target']==target
    for c in (a.case or TIMING_CASES):
        rows=counts['rows'].get(c,{})
        for left,right in PAIRS:
            if left not in rows or right not in rows or left not in variants or right not in variants: continue
            samples={left:[],right:[]}; orders=[]
            for rep in range(a.pairs):
                order=[left,right] if rep%2==0 else [right,left]; orders.append(order)
                for v in order:
                    trial=replay(binary(v,c,False),c); same(trial,rows[v]['counted'])
                    assert trial['configuration']==manifest['variants'][v]['configuration'] and trial['step_ns']>0
                    samples[v].append({'step_ns':trial['step_ns'],'event_ns':trial.get('event_ns')})
            ratios=[r['step_ns']/l['step_ns'] for l,r in zip(samples[left],samples[right])]
            result['rows'].setdefault(c,{})[f'{left}={right}']={'orders':orders,'samples':samples,'median_ratio':statistics.median(ratios),'ratios':ratios}
            print(c,left,right,statistics.median(ratios),flush=True)
    save(a.output,result)

if __name__=='__main__': main()

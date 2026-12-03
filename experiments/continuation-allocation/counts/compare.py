#!/usr/bin/env python3
"""Compare exact event counters, with line-number changes normalized for pin checks."""
import hashlib
import json
from pathlib import Path
import re
import sys

HERE = Path(__file__).resolve().parent
scratch = Path(sys.argv[1]).resolve()
old = json.loads((HERE.parent.parent / 'spreadsheet-dense-followup/allocations/results.json').read_text())
metrics = ['malloc_calls','malloc_requested_bytes','pap_alloc','pap_bytes','rc_mutations',
           'pointer_inc','pointer_dec','parent_zero_writes','advances','free_calls','free_requested_bytes',
           'pap_free','live_requested_bytes','realloc_calls','realloc_old_bytes','realloc_new_bytes']
def load(mode, target):
    path = scratch/mode/f'{target}-counts.json'
    raw = json.loads(path.read_text())
    meta = raw['metadata']
    return meta, raw['cases'] if target == 'native' else raw['variants'][meta['profile']]
def norm(label):
    return re.sub(r'^(generated|runtime:[^:]+):\d+:', r'\1:',label)
def sites(meta, case, normalized=False, only_alloc=False):
    pairs = {}
    for key, record in case['sites'].items():
        if only_alloc and not record['mallocs']:
            continue
        name = meta['locations'][key]
        name = norm(name) if normalized else name
        entry = pairs.setdefault(name, dict.fromkeys(['hits','mallocs','bytes'],0))
        for field, val in record.items():
            entry[field] += val
    return pairs
def delta(a,b):
    return {key:a.get(key,0)-b.get(key,0) for key in sorted(a.keys() | b.keys())}
def compare_work(a,b,target):
    if target == 'wasm':
        for f in ['batches','actions','effective','sha256','statsDelta','destination','indexDelta','resetBatches','disposed']:
            assert a[f] == b[f], (f,a[f],b[f])
    else:
        for f in ['verifiedBatches','verifiedResetBatches','disposed']:
            assert a['raw'][f] == b['raw'][f]
        for f in ['before','after','afterDispose']:
            assert a['raw'][f]['stats']==b['raw'][f]['stats']
def allocations(meta,case):
    return {k:{f:v[f] for f in ('mallocs','bytes')} for k,v in sites(meta,case,True,True).items()}
out={'compiler_sha256':(scratch/'compiler.sha256').read_text().splitlines(),
     'environment':(scratch/'environment.txt').read_text(), 'inputs':{}, 'profiles':{}}
for mode in ['pinned','current']:
    out['inputs'][mode]=(scratch/mode/'source.sha256').read_text().splitlines()
for profile in ['lean-scan','lean-ready','lean-delta','no-dest']:
    out['profiles'][profile]={}
    for target in ['wasm','native']:
        mo,off=load(f'current-{profile}-0',target)
        mn,on=load(f'current-{profile}-1',target)
        assert mo['generated_sha256']==mn['generated_sha256']
        assert mo['runtime_sha256']==mn['runtime_sha256']
        assert mo['source_sha256']==mn['source_sha256']
        assert mo['locations']==mn['locations']
        pin=None
        if profile!='no-dest':
            mp,pin=load(f'pinned-{profile}-0',target)
        rec={}
        for case,a in off.items():
            b=on[case]
            compare_work(a,b,target)
            if pin is not None:
                c=pin[case]
                compare_work(c,a,target)
                # Peak is a cumulative high water mark, not an event count.
                assert {k:v for k,v in c['metrics'].items() if k!='peak_requested_bytes'} == {k:v for k,v in a['metrics'].items() if k!='peak_requested_bytes'}
                assert allocations(mp,c)==allocations(mo,a)
                if target=='wasm' and profile in ('lean-ready','lean-scan') and case in ['1280/dense','1280/sparse','1280/switch']:
                    history=old['variants']['lean-ready4' if profile=='lean-ready' else 'candidate-scan'][case.split('/')[1]]
                    for k in ['batches','actions','effective','sha256','statsDelta','destination','indexDelta','extra']:
                        assert c[k]==history[k],(profile,case,k,c[k],history[k])
                    assert all(c['metrics'][k]==history['metrics'][k] for k in c['metrics'] if k!='peak_requested_bytes')
                    assert allocations(mp,c)==allocations(old['metadata'],history)
            sav=delta(a['metrics'],b['metrics'])
            # All changed allocation sites must be one of the certified fresh PAPs.
            sa,sb=[sites(meta,r,False) for meta,r in [(mo,a),(mn,b)]]
            change={}
            for label in sorted(sa.keys() | sb.keys()):
                d=delta(sa.get(label,{}),sb.get(label,{}))
                if d.get('mallocs') or d.get('bytes'):
                    assert 'rz_lift_c_fun(' in label and ':rizz_thunk_' in label and d['mallocs']>0, (case,label,d)
                    change[label]=d
            hit=lambda r,name: r.get('counter:'+name,{}).get('hits',0)
            hits=hit(sb,'delay_fusion_hits')
            assert hit(sa,'delay_fusion_hits')==0 and hits>0
            hits_by_target={name.split(':',1)[1]:hit(sb,name) for name in mn['extra'] if name.startswith('fusion_target:')}
            pointer_by_target={name.split(':',1)[1]:hit(sb,name) for name in mn['extra'] if name.startswith('fusion_pointer_capture:')}
            assert sum(hits_by_target.values())==hits
            assert sum(d['mallocs'] for d in change.values())==hits
            for label,d in change.items():
                target_name=label.split('rz_lift_c_fun(')[1].split(',')[0]
                assert d['mallocs']==hits_by_target[target_name]
            assert sav['malloc_calls']==sav['pap_alloc']==hits
            assert sav['malloc_requested_bytes']==sav['pap_bytes']==sum(d['bytes'] for d in change.values())
            assert sav['rc_mutations']==hits+2*sum(pointer_by_target.values())
            assert sav['pointer_inc']==sum(pointer_by_target.values())
            assert sav['pointer_dec']==hits+sum(pointer_by_target.values())
            assert sav['parent_zero_writes']==sav['advances']==0
            assert sav['free_calls']==hits and sav['free_requested_bytes']==sav['malloc_requested_bytes']
            assert sav['live_requested_bytes']==sav['realloc_calls']==0
            # The two fresh PAP sites disappear. All other source-site
            # allocation counts and requested bytes, including fallback work, agree.
            rec[case]={'off':{k:a['metrics'][k] for k in metrics},'on':{k:b['metrics'][k] for k in metrics},
                       'saved':{k:sav[k] for k in metrics},'hits':hits_by_target,
                       'pointer_capture_hits':pointer_by_target,'unfused_root_advances':a['metrics']['advances']-hits,
                       'changed_allocation_sites':change,
                       'unchanged_site_allocations':{label:{key:val[key] for key in ['mallocs','bytes']} for label,val in sa.items() if label not in change and val['mallocs']},
                       'verification':({k:a[k] for k in ['sha256','batches','effective','resetBatches','statsDelta','destination','indexDelta','disposed']} if target=='wasm'
                                       else {k:a['raw'][k] for k in ['verifiedBatches','verifiedResetBatches','disposed']})}
        out['profiles'][profile][target]={'off_artifacts':mo['artifacts'],'on_artifacts':mn['artifacts'],'cases':rec}
        if pin is not None:
            out['profiles'][profile][target]['pinned_artifacts']=mp['artifacts']
        else:
            assert profile=='no-dest'
for p in out['profiles'].values():
    for case,w in p['wasm']['cases'].items():
        n=p['native']['cases'][case]
        assert n['hits']==w['hits'] and n['saved']['rc_mutations']==w['saved']['rc_mutations']
        assert n['saved']['malloc_calls']==w['saved']['malloc_calls']
out['fixtures']={p.name:hashlib.sha256(p.read_bytes()).hexdigest() for p in sorted((scratch/'fixtures').iterdir())}
out['raw_sha256']={str(p.relative_to(scratch)):hashlib.sha256(p.read_bytes()).hexdigest()
                   for p in sorted(scratch.glob('*/*-counts.json'))}
print(json.dumps(out,indent=2))

#!/usr/bin/env python3
"""Assert exact count and oracle equivalence, and pin all timing artifacts."""
import hashlib
import json
from pathlib import Path
import re
import sys

s=Path(sys.argv[1]).resolve()
prior=Path('/tmp/rizzo-tail-automatic.MVgMNq')
load=lambda p: json.loads(p.read_text())
sha=lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
modes=(s/'modes.txt').read_text().splitlines()
assert len(modes)==11
assert sha(prior/'compiler.exe')=='26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769'
assert sha(prior/'new/web/.build/spreadsheet.c')=='e88375ef6a23735cdf1703a46001046a3808c13697094be5fa2d767a9b39f039'
assert sha(prior/'new/src/runtime/heap.h')=='5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc'
native=load(s/'native-verification.json')
assert native['fixtures']==load(prior/'native-verification.json')['fixtures']
assert len(native['cases'])==10
for name,h in native['fixtures'].items(): assert sha(s/'fixtures'/name)==h
node=load(s/'node-verification.json')
oracle='99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e'
for kind,results in node.items():
    assert set(results)==set(modes)|{'js'}
    for mode,r in results.items():
        assert (r['events'],r['lifetimes'],r['sha256'])==(970,20,oracle)
        if mode!='js':
            name='spreadsheet' if kind=='production' else 'spreadsheet-counted'
            assert r['artifact']==sha(s/mode/'web/src/generated'/f'{name}.wasm')
for case in native['cases']:
    assert set(case['results'])==set(modes)
    for m,r in case['results'].items():
        assert r['production']==r['counted'] and r['production']['disposed']
        assert r==case['results'][m.rsplit('-',1)[0]+'-t1']
report={'scratch':str(s),'prior':str(prior),'commit':'07cd28629c216d8244e5d52abdb98ba15a521766',
        'oracle':oracle,'node_events_per_artifact':970,'node_lifetimes_per_artifact':20,
        'native_cases_per_artifact':10,'builds':{},'comparisons':[]}
for m in modes:
    a=s/m
    manifest=(prior if m.endswith(('-t0','-t1')) else s)/f'{m}.inputs.sha256'
    for line in manifest.read_text().splitlines():
        digest,name=line.split('  ',1)
        assert sha(a/name)==digest
    for name,h in native['builds'][m]['binaries'].items():
        assert sha(s/'native'/m/name)==h
    for name in ('web/spreadsheet.rizz','web/spreadsheet-host.c'):
        assert sha(a/name)==sha(prior/'new'/name)
    for f in (prior/'new/src/runtime').glob('*.h'):
        if f.name!='heap.h' or m.endswith(('-t0','-t1')):
            assert sha(a/'src/runtime'/f.name)==sha(f)
    if not m.endswith('-b'):
        assert sha(a/'web/.build/spreadsheet.c')==sha(prior/'new/web/.build/spreadsheet.c')
    report['builds'][m]={'native':native['builds'][m]['binaries'],
                         'generated_c':sha(a/'web/.build/spreadsheet.c'),
                         'heap_h':sha(a/'src/runtime/heap.h'),
                         'wasm':{f.name:{'sha256':sha(f),'bytes':f.stat().st_size}
                                 for f in sorted((a/'web/src/generated').glob('spreadsheet*'))},
                         'native_production_bytes':(s/'native'/m/'production').stat().st_size}
    if m.endswith(('-a','-b')):
        assert (s/f'graph-{m}.log').read_text().count('graph=verified')==6
assert len((s/'shared-global-native.jsonl').read_text().splitlines())==44
assert set(load(s/'shared-global-node.json'))==set(modes)

def data(m,target):
    p=load(s/f'profile-{m}'/f'{target}-counts.json')
    meta=p['metadata']
    assert meta['generated_sha256']==sha(s/m/'web/.build/spreadsheet.c')
    for name,h in meta['runtime_sha256'].items(): assert sha(s/m/name)==h
    for name,h in meta['artifacts'].items():
        assert sha(s/f'profile-{m}'/meta['profile']/name)==h
    cases=p['cases'] if target=='native' else p['variants'][meta['profile']]
    for c in cases.values():
        assert sum(v['hits'] for k,v in c['sites'].items() if meta['locations'][k].startswith('rc:'))==c['metrics']['rc_mutations']
        assert sum(v['mallocs'] for v in c['sites'].values())==c['metrics']['malloc_calls']
        assert (c['raw'] if target=='native' else c)['disposed']
    return meta,cases

for prefix,variants in [('ready-f1',['a','b']),('ready-f0',['a']),('scan-f1',['a','b'])]:
    for t in ['native','wasm']:
        ma,off=data(prefix+'-t0',t)
        mb,on=data(prefix+'-t1',t)
        other=[data(prefix+'-'+x,t) for x in variants]
        # Source line numbers move in B's generated table and runtime. IDs
        # still refer to exactly the same sites, in exactly the same order.
        normalize=lambda m: {k:re.sub(r'(?<=:)\d+(?=:)','LINE',v) for k,v in m['locations'].items()}
        for mc,cases in other:
            assert normalize(mb)==normalize(mc)
            assert on==cases,(prefix,t,mc['source_archive'])
        for k,r in on.items():
            rows,scenario=k.split('/')
            n=13*int(rows) if scenario=='dense' else 0
            allocs,rcs=(5,13) if prefix.endswith('f0') else (4,12)
            old,new=off[k]['metrics'],r['metrics']
            assert old['malloc_calls']-new['malloc_calls']==allocs*n
            assert old['free_calls']-new['free_calls']==allocs*n
            assert old['rc_mutations']-new['rc_mutations']==rcs*n
            i=str(mb['extra']['tail_replacement_hits'])
            assert r['sites'].get(i,{'hits':0})['hits']==n
            assert off[k]['sites'].get(str(ma['extra']['tail_replacement_hits']),{'hits':0})['hits']==0
            if not n: assert off[k]==r
            if k=='1280/dense':
                assert (old['malloc_calls'],old['rc_mutations'],new['malloc_calls'],new['rc_mutations']) == (
                    (83252,216528,52,208) if prefix.endswith('f0') else (66599,199849,39,169))
            report['comparisons'].append({'pair':prefix,'target':t,'case':k,'variants':variants,
                 'old_allocations':old['malloc_calls'],'new_allocations':new['malloc_calls'],
                 'old_rc_writes':old['rc_mutations'],'new_rc_writes':new['rc_mutations'],'hits':n,
                 'full_count_record_equal_to_original_tail_on':True})
print(json.dumps(report,indent=2))

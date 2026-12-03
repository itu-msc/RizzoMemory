#!/usr/bin/env python3
"""Assert matrix predictions, setup, per-site accounting and oracle work."""
from pathlib import Path
import hashlib
import json
import sys

s=Path(sys.argv[1]).resolve()
prior=Path('/tmp/rizzo-continuation-measurement.hmBCwL/archive')
sha=lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
load=lambda p: json.loads(p.read_text())
modes=(s/'modes.txt').read_text().splitlines()
assert len(modes)==8
assert sha(s/'compiler.exe')=='26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769'
assert sha(s/'new/src/runtime/heap.h')=='5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc'
for m in modes:
    p=s/m
    for name in ('web/spreadsheet.rizz','web/spreadsheet-host.c'):
        assert sha(p/name)==sha(s/'product-ready'/name)
    if m.startswith('product-'):
        src=prior/('lean-'+m.split('-')[1])
    else:
        src=s/'new'
    assert sha(p/'web/.build/spreadsheet.c')==sha(src/'web/.build/spreadsheet.c')
    for h in (src/'src/runtime').glob('*.h'):
        assert sha(h)==sha(p/'src/runtime'/h.name)
    for line in (s/f'{m}.inputs.sha256').read_text().splitlines():
        digest,filename=line.split('  ',1)
        assert sha(p/filename)==digest
native=load(s/'native-verification.json')
assert len(native['cases'])==10
assert native['fixtures']==load(prior/'native-baseline-verification.json')['fixtures']
for file,digest in native['fixtures'].items():
    assert sha(s/'fixtures'/file)==digest
for case in native['cases']:
    assert set(case['results'])==set(modes)
    for m, kinds in case['results'].items():
        assert kinds['production']==kinds['counted']
        assert kinds['production']['disposed']
    for m in modes:
        for kind,digest in native['builds'][m]['binaries'].items():
            assert sha(s/'native'/m/kind)==digest
node=load(s/'node-verification.json')
for kind, results in node.items():
    assert set(results)==set(modes)|{'js'}
    for r in results.values():
        assert (r['events'],r['lifetimes'])==(970,20)
        assert r['sha256']==results['js']['sha256']
assert (s/'shared-global-node.json').is_file()
assert len((s/'shared-global-native.jsonl').read_text().splitlines())==32
for mode in modes:
    if not mode.startswith('product-'):
        assert (s/f'graph-{mode}.log').read_text().count('graph=verified')==6

def case_data(m,target):
    p=load(s/f'profile-{m}'/f'{target}-counts.json')
    meta=p['metadata']
    assert meta['generated_sha256']==sha(s/m/'web/.build/spreadsheet.c')
    for name,h in meta['runtime_sha256'].items():
        assert sha(s/m/name)==h
    for name,h in meta['artifacts'].items():
        assert sha(s/f'profile-{m}'/meta['profile']/name)==h
    return meta,p['cases'] if target=='native' else p['variants'][meta['profile']]

def read_sites(meta,r):
    return {meta['locations'][k]:v for k,v in r['sites'].items()}

def check_rc(meta,r,t):
    assert sum(v['hits'] for k,v in read_sites(meta,r).items() if k.startswith('rc:'))==r['metrics']['rc_mutations']
    before=r['raw']['before'] if t=='native' else r['setup']
    hits=sum(before['hits'][int(k)] for k,v in meta['locations'].items() if v.startswith('rc:'))
    if t=='native':
        counts=dict(zip(meta['metrics'],before['metrics']))
        assert hits==sum(counts[k] for k in ('pointer_inc','pointer_dec','parent_zero_writes'))
    else:
        assert hits==before['metrics']['rc_mutations']

expected={'ready-f1':(4,12),'scan-f1':(4,12),'ready-f0':(5,13)}
changed_metrics={'malloc_calls','malloc_requested_bytes','free_calls','free_requested_bytes',
                 'pointer_inc','pointer_dec','box_inc_calls','box_dec_calls','pap_inc','pap_dec','pap_alloc','pap_free','pap_bytes','rc_mutations'}
changed_counters={'delay_fusion_hits','fusion_target:rizz_map_SCALAR_CONTINUATION0','lift_capture_store',
                  'noop_box_dec','noop_box_inc','pap_capture_release','tail_replacement_hits','unique_later_app',
                  'unique_later_tail','apply_capture_copy','apply_full','apply_full_unique','apply_total'}
report={'compiler_sha256':sha(s/'compiler.exe'),'generated_sha256':sha(s/'new/web/.build/spreadsheet.c'),
        'node_oracle_sha256':node['production']['js']['sha256'],'comparisons':[]}
for t in ('native','wasm'):
    for m in modes:
        meta,cases=case_data(m,t)
        for k,r in cases.items():
            check_rc(meta,r,t)
            if m.startswith('product-') and k=='1280/dense':
                assert r['metrics']['malloc_calls']==83252 and r['metrics']['rc_mutations']==316368
    for prefix,(allocs,rcs) in expected.items():
        ma,a=case_data(prefix+'-t0',t)
        mb,b=case_data(prefix+'-t1',t)
        mp,product=case_data('product-scan' if prefix.startswith('scan') else 'product-ready',t)
        assert ma['locations']==mb['locations']
        for k,ra in a.items():
            rb=b[k]
            rows,scenario=k.split('/')
            n=13*int(rows) if scenario=='dense' else 0
            old,new=ra['metrics'],rb['metrics']
            assert old['malloc_calls']-new['malloc_calls']==allocs*n
            assert old['free_calls']-new['free_calls']==allocs*n
            assert old['rc_mutations']-new['rc_mutations']==rcs*n
            assert all(old[f]==new[f] for f in old if f not in changed_metrics)
            if t=='native':
                assert ra['raw']['before']==rb['raw']['before']
                for point in ('before','after','afterDispose'):
                    assert ra['raw'][point]['stats']==rb['raw'][point]['stats']
                    index=ma['metrics'].index('live_requested_bytes')
                    assert ra['raw'][point]['metrics'][index]==rb['raw'][point]['metrics'][index]
            else:
                for field in ('setup','sha256','statsDelta','destination','indexDelta','batches','effective','disposed','liveRequestedBytes','resetBatches'):
                    assert ra[field]==rb[field],(prefix,t,k,field)
            sa,sb=read_sites(ma,ra),read_sites(mb,rb)
            zero={'hits':0,'mallocs':0,'bytes':0}
            assert sa.get('counter:tail_replacement_hits',zero)['hits']==0
            assert sb.get('counter:tail_replacement_hits',zero)['hits']==n
            removed={}
            for loc in sa.keys()|sb.keys():
                va,vb=sa.get(loc,zero),sb.get(loc,zero)
                if va==vb: continue
                assert n, (prefix,t,k,loc)
                if va['mallocs']!=vb['mallocs']:
                    assert 'rizz_map_SCALAR_CONTINUATION' in loc and va['mallocs']-vb['mallocs']==n
                    removed[loc]=n
                elif loc.startswith('generated:'):
                    assert 'rizz_map_SCALAR_CONTINUATION' in loc
                elif loc.startswith('rc:'):
                    assert loc in ('rc:runtime:core.h:pointer_inc','rc:runtime:core.h:pointer_dec')
                elif loc.startswith('counter:'):
                    assert loc.removeprefix('counter:') in changed_counters,(prefix,t,k,loc)
                else:
                    raise AssertionError((prefix,t,k,loc))
            assert len(removed)==(allocs if n else 0)
            if not n: assert old==new
            if k=='1280/dense':
                assert (old['malloc_calls'],old['rc_mutations'],new['malloc_calls'],new['rc_mutations'])==(
                    (66599,199849,39,169) if prefix.endswith('f1') else (83252,216528,52,208))
            report['comparisons'].append({'pair':prefix,'target':t,'case':k,
                'product_allocations':product[k]['metrics']['malloc_calls'],'product_rc_writes':product[k]['metrics']['rc_mutations'],
                'old_allocations':old['malloc_calls'],'new_allocations':new['malloc_calls'],
                'old_rc_writes':old['rc_mutations'],'new_rc_writes':new['rc_mutations'],
                'hits':n,'removed_sites':removed})
print(json.dumps(report,indent=2))

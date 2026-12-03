#!/usr/bin/env python3
"""Check exact oracle, count, graph, and artifact equivalence against cumulative B."""
import hashlib
import json
from pathlib import Path
import re
import sys

s = Path(sys.argv[1]).resolve()
prior = Path('/tmp/rizzo-tail-overhead.agnsXw')
load = lambda p: json.loads(p.read_text())
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
modes = (s/'modes.txt').read_text().splitlines()
assert modes == [f'{sched}-f1-{v}' for sched in ('ready','scan','delta') for v in ('b','direct')]
oracle = '99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e'
native = load(s/'native-verification.json')
node = load(s/'node-verification.json')
assert native['fixtures'] == load(prior/'native-verification.json')['fixtures']
assert len(native['cases']) == 10
for name,h in native['fixtures'].items():
    assert sha(s/'fixtures'/name) == h
for case in native['cases']:
    for sched in ('ready','scan','delta'):
        a,b = (case['results'][f'{sched}-f1-{v}'] for v in ('b','direct'))
        assert a == b and a['production'] == a['counted'] and a['production']['disposed']
for kind, results in node.items():
    assert set(results) == set(modes)|{'js'}
    for m,r in results.items():
        assert (r['events'],r['lifetimes'],r['sha256']) == (970,20,oracle)
        if m != 'js':
            stem = 'spreadsheet' if kind == 'production' else 'spreadsheet-counted'
            assert r['artifact'] == sha(s/m/'web/src/generated'/f'{stem}.wasm')
    for sched in ('ready','scan','delta'):
        a,b = (results[f'{sched}-f1-{v}'] for v in ('b','direct'))
        assert {k:v for k,v in a.items() if k!='artifact'} == {k:v for k,v in b.items() if k!='artifact'}

report = {'scratch': str(s), 'cumulative_B': str(prior), 'oracle': oracle,
          'native_cases_per_artifact': 10, 'node_events_per_artifact': 970,
          'node_lifetimes_per_artifact': 20, 'builds':{}, 'comparisons':[], 'graph':[]}
for mode in modes:
    a = s/mode
    original = prior/('scan-f1-b' if mode.startswith('scan') else 'ready-f1-b')
    for line in (s/f'{mode}.inputs.sha256').read_text().splitlines():
        digest,name = line.split('  ',1)
        assert sha(a/name) == digest
        if not name.startswith('web/src/generated/') and name!='src/runtime/heap.h':
            assert sha(a/name) == sha(original/name)
    if mode.endswith('-b'):
        assert sha(a/'src/runtime/heap.h') == sha(original/'src/runtime/heap.h')
    for name,h in native['builds'][mode]['binaries'].items():
        assert sha(s/'native'/mode/name) == h
    report['builds'][mode] = {
        'generated_c':sha(a/'web/.build/spreadsheet.c'),
        'heap_h':sha(a/'src/runtime/heap.h'),
        'native': {f.name: {'sha256':sha(f),'bytes':f.stat().st_size}
                   for f in sorted((s/'native'/mode).iterdir()) if f.name in ('production','counted')},
        'wasm': {f.name: {'sha256':sha(f),'bytes':f.stat().st_size}
                 for f in sorted((a/'web/src/generated').glob('spreadsheet*'))}}
    for suffix in ('.log','.wasm.log'):
        assert (s/f'graph-{mode}{suffix}').read_text().count('graph=verified') == 6
for mode in ('candidate-f1-direct','auto-f1-direct'):
    assert (s/f'graph-{mode}.log').read_text().count('graph=verified') == 6
assert len((s/'shared-global-native.jsonl').read_text().splitlines()) == 24
global_node = load(s/'shared-global-node.json')
assert set(global_node) == set(modes)
for sched in ('ready','scan','delta'):
    a,b = (global_node[f'{sched}-f1-{v}'] for v in ('b','direct'))
    assert a == b

def counts(mode,target,profile):
    p = load(s/f'profile-{mode}'/f'{target}-counts.json')
    meta = p['metadata']
    assert meta['generated_sha256'] == sha(s/mode/'web/.build/spreadsheet.c')
    for name,h in meta['runtime_sha256'].items():
        assert sha(s/mode/name) == h
    for name,h in meta['artifacts'].items():
        assert sha(s/f'profile-{mode}'/profile/name) == h
    cases = p['cases'] if target=='native' else p['variants'][profile]
    for c in cases.values():
        assert sum(v['hits'] for k,v in c['sites'].items() if meta['locations'][k].startswith('rc:')) == c['metrics']['rc_mutations']
        assert sum(v['mallocs'] for v in c['sites'].values()) == c['metrics']['malloc_calls']
        assert (c['raw'] if target=='native' else c)['disposed']
    return meta,cases

for sched in ('ready','scan','delta'):
    for target in ('native','wasm'):
        ma,base = counts(f'{sched}-f1-b',target,'lean-'+sched)
        mb,direct = counts(f'{sched}-f1-direct',target,'lean-'+sched)
        norm = lambda m: {k:re.sub(r'(?<=:)\d+(?=:)','LINE',v) for k,v in m['locations'].items()}
        assert norm(ma)==norm(mb)
        for key,r in base.items():
            rows,scenario = key.split('/')
            n = 13*int(rows) if scenario=='dense' else 0
            q = direct[key]
            i = str(ma['extra']['tail_replacement_hits'])
            for x in (r,q):
                assert x['sites'].get(i,{'hits':0})['hits'] == n
            if target == 'native':
                assert r == q
            else:
                assert {k:v for k,v in r.items() if k!='destination'} == {k:v for k,v in q.items() if k!='destination'}
                assert all(r['destination'][k] - q['destination'][k] == n for k in ('attempts','hits'))
            report['comparisons'].append({'scheduler':sched,'target':target,'case':key,'retention_hits':n,
                'allocations':q['metrics']['malloc_calls'],'rc_mutations':q['metrics']['rc_mutations'],
                'all_count_records_equal_except_actual_destination_operations':True})

def events(mode,suffix):
    return [dict((k,int(v)) for k,v in (part.split('=') for part in line.split()[1:]))
            for line in (s/f'graph-{mode}{suffix}').read_text().splitlines() if line.startswith('event ')]
for sched in ('ready','scan','delta'):
    for suffix in ('.log','.wasm.log'):
        a,b = (events(f'{sched}-f1-{v}',suffix) for v in ('b','direct'))
        assert len(a)==len(b)==48
        total=0
        for old,new in zip(a,b,strict=True):
            n=new.pop('retained_direct_publications')
            refresh=new.pop('retained_refresh_skips')
            survivor=new.pop('retained_survivor_skips')
            assert n==old['rows']*old['effective']
            assert refresh==survivor==(0 if sched=='scan' else n)
            total+=n
            for k in ('destination_attempts','destination_hits'):
                assert old[k]-new[k]==n
            for k in ('delta_attempts','delta_refreshes','delta_stable_hits','stable_tail_checks','stable_tail_skips'):
                assert old[k]-new[k]==refresh
            assert old['stable_tail_nodes']-new['stable_tail_nodes']==2*refresh
            changed={'destination_attempts','destination_hits','delta_attempts','delta_refreshes','delta_stable_hits',
                     'stable_tail_checks','stable_tail_skips','stable_tail_nodes'}
            assert {k:v for k,v in old.items() if k not in changed} == {k:v for k,v in new.items() if k not in changed}
        report['graph'].append({'scheduler':sched,'target':'wasm' if suffix.startswith('.wasm') else 'native',
                                'events':len(a),'direct_publications':total,
                                'descriptor_refresh_skips':0 if sched=='scan' else total,
                                'survivor_attach_skips':0 if sched=='scan' else total})
print(json.dumps(report,indent=2))

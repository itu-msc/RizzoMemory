#!/usr/bin/env python3
"""Compare exact allocation sites and oracle work; no timing."""
import hashlib
import json
from collections import Counter
from pathlib import Path
import re
import sys

root = Path(sys.argv[1]).resolve()
base = Path('/tmp/rizzo-scalar-automatic.gWXlg0')
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
compiler = base/'_build/default/src/bin/main.exe'
assert sha(compiler) == '1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb'
modes = [prefix+mode for prefix in ('','scan-') for mode in ('original-off','automatic-off','replacement-off')]
for mode in modes:
    p = root/mode
    original = base/('original-off' if 'original' in mode else 'automatic-off')
    for name in ('web/spreadsheet.rizz','web/spreadsheet-host.c','final-rc.txt'):
        assert sha(p/name) == sha(original/name)
    for h in sorted((original/'src/runtime').glob('*.h')):
        if 'replacement' in mode and h.name == 'heap.h':
            continue
        assert sha(h) == sha(p/'src/runtime'/h.name)
    if 'replacement' not in mode:
        assert sha(p/'web/.build/spreadsheet.c') == sha(original/'web/.build/spreadsheet.c')
    else:
        # Metadata additions are the only generated C difference.
        c = (p/'web/.build/spreadsheet.c').read_text()
        c = re.sub(r'#if defined\(RZ_HEAP_TAIL_REPLACEMENT\).*?#endif\n','',c,flags=re.S,count=1)
        c = re.sub(r'\n#if RZ_HEAP_TAIL_REPLACEMENT\n/\* Disposable.*?#endif\n','',c,flags=re.S,count=1)
        assert c == (original/'web/.build/spreadsheet.c').read_text()
node = json.loads((root/'node-verification.json').read_text())
for kind, variants in node.items():
    assert set(variants) == set(modes)|{'js'}
    for record in variants.values():
        assert record['events'] == 970 and record['lifetimes'] == 20
        assert record['sha256'] == variants['js']['sha256']
native = json.loads((root/'native-verification.json').read_text())
assert len(native['cases']) == 10
for case in native['cases']:
    assert set(case['results']) == set(modes)
    for kinds in case['results'].values():
        assert all(r['disposed'] for r in kinds.values())
def site_counts(meta, record, target, setup=False):
    locations = meta['locations']
    counts = Counter()
    for i,label in locations.items():
        if setup:
            raw = record['raw']['before'] if target == 'native' else record['setup']
            value = raw['mallocs'][int(i)]
            nbytes = raw['bytes'][int(i)]
        else:
            values = record['sites'].get(i,{})
            value,nbytes = values.get('mallocs',0),values.get('bytes',0)
        if value:
            # Added metadata and guard move line numbers, not site identities.
            key = re.sub(r'^(generated:|runtime:[^:]+:)\d+:',r'\1',label)
            counts[key] += value
            counts[key+' [bytes]'] += nbytes
    return counts
report = {'compiler_sha256':sha(compiler),'node_oracle_sha256':node['production']['js']['sha256'],
          'cases':[]}
for prefix in ('','scan-'):
    scheduler = 'lean-ready' if not prefix else 'lean-scan'
    for target in ('native','wasm'):
        profiles = [json.loads((root/f'profile-{prefix}{mode}/{target}-counts.json').read_text())
                    for mode in ('original-off','automatic-off','replacement-off')]
        cases = [p['cases'] if target=='native' else p['variants'][scheduler] for p in profiles]
        for key in cases[0]:
            a,b,c = [x[key] for x in cases]
            rows,scenario = key.split('/')
            rows=int(rows)
            n=13*rows if scenario=='dense' else 0
            for old,new in zip((a,b),(b,c)):
                if target == 'native':
                    for point in ('before','after','afterDispose'):
                        assert old['raw'][point]['stats'] == new['raw'][point]['stats'], (key,target,point)
                else:
                    for field in ('sha256','statsDelta','destination','indexDelta','batches','effective','disposed'):
                        if field == 'disposed' and old is a:
                            continue # original retains different program objects at setup
                        assert old[field] == new[field], (key,target,field)
            assert b['metrics']['malloc_calls'] - c['metrics']['malloc_calls'] == 4*n
            assert b['metrics']['rc_mutations'] - c['metrics']['rc_mutations'] == 12*n
            assert b['metrics']['free_calls'] - c['metrics']['free_calls'] == 4*n
            assert b['metrics']['advances'] == c['metrics']['advances']
            meta_b,meta_c = [p['metadata'] for p in profiles[1:]]
            assert site_counts(meta_b,b,target,True) == site_counts(meta_c,c,target,True), (key,target,'setup')
            sites_b,sites_c = site_counts(meta_b,b,target),site_counts(meta_c,c,target)
            assert not sites_c-sites_b
            removed = sites_b-sites_c
            real_removed={k:v for k,v in removed.items() if not k.endswith('[bytes]')}
            assert len(real_removed) == (4 if n else 0)
            assert all('rizz_map_SCALAR_CONTINUATION0:' in k and v==n for k,v in real_removed.items())
            if target=='native':
                for point in ('before','after','afterDispose'):
                    index=meta_b['metrics'].index('live_requested_bytes')
                    assert b['raw'][point]['metrics'][index] == c['raw'][point]['metrics'][index]
            else:
                assert b['liveRequestedBytes'] == c['liveRequestedBytes']
            if not n:
                assert b['metrics'] == c['metrics']
            elif rows==1280:
                assert c['metrics']['malloc_calls'] == 39 and c['metrics']['rc_mutations'] == 169
            report['cases'].append({'scheduler':scheduler,'target':target,'case':key,
                'original_allocations':a['metrics']['malloc_calls'],
                'automatic_allocations':b['metrics']['malloc_calls'],
                'replacement_allocations':c['metrics']['malloc_calls'],
                'original_rc_writes':a['metrics']['rc_mutations'],
                'automatic_rc_writes':b['metrics']['rc_mutations'],
                'replacement_rc_writes':c['metrics']['rc_mutations'],
                'removed_sites':real_removed})
print(json.dumps(report,indent=2))

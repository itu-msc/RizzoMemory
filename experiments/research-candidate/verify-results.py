#!/usr/bin/env python3
"""Check reproduced archived inputs and native/Node count agreement."""
import gzip
import hashlib
import json
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
RES = HERE / 'results'
CON = HERE.parent / 'consolidated' / 'results'

def read(p):
    with (gzip.open(p,'rt') if str(p).endswith('.gz') else open(p)) as f:
        return json.load(f)

def sha(p):
    return hashlib.sha256(p.read_bytes()).hexdigest()

def target(name):
    manifest=read(RES/f'{name}-manifest.json')
    run=read(RES/f'{name}-counts.json.gz')
    assert run['manifest_sha256']==sha(RES/f'{name}-manifest.json')
    assert manifest['runner_sha256']==sha(HERE/'runner.py')
    assert manifest['metrics_sha256']==sha(HERE/'metrics.h')
    history=read(CON/f'{name}-counts.json.gz')
    assert manifest['source_sha256']['app']==history['combined_source_sha256']
    for policy in ('off','both-stores'):
        gen=next(g for k,g in manifest['generated'].items() if '/9faacb6/' in k and k.endswith(f'hybrid-{policy}-None-None-app'))
        assert gen['plain']==history['generated'][f'hybrid-{policy}']['sha256']
    # Historical HO fixture tracks all event digests, regardless of policy.
    prior=read(HERE.parent/'destination-higher-order/counts.json')['results']
    names={'ho-list-sparse':'list-sparse','ho-list-dense':'list-dense',
        'ho-adverse-scan':'map-scan-dense','ho-adverse-sparse':'map-scan-sparse','ho-controls':'controls'}
    total=0; reproduced=0; ho=0
    for case,rows in run['rows'].items():
        for v,row in rows.items():
            total+=1; reproduced+='archived_control' in row
            if case in names:
                a=row['counted']; b=prior[f's0-{names[case]}']['off']
                assert a['digest']==b['digest'] and a.get('event_digests')==b.get('event_digests'),(case,v)
                for ph in ('setup','events','teardown'):
                    assert a[ph]['signals']==b[ph]['heap_signals']
                ho+=1
    print(f'{name}: {total} counted/plain rows; {reproduced} archived consolidated count controls; {ho} archived managed HO trace controls; exact consolidated fixture and generated hybrid endpoint hashes')
    return run

native=target('native')
if '--native-only' in sys.argv: sys.exit(0)
wasm=target('wasm')
# All comparable logical operations must match. Sizes/peak bytes are ABI-dependent.
keys=('malloc_calls','free_calls','realloc_calls','pointer_inc','pointer_dec','parent_zero_writes',
      'box_inc_calls','box_dec_calls','direct_shared_dec','pap_inc','pap_dec','pap_alloc','pap_free',
      'advances','callback1_hits','callback1_fallbacks','callback2_hits','callback2_fallbacks','ho_forward',
      'rc_mutations','destination_attempts','destination_hits','scan_visits','candidate_visits',
      'block_moves','block_splits','block_merges','delta_nodes')
matched=0
for case,rows in wasm['rows'].items():
    for v,w in rows.items():
        n=native['rows'][case][v]
        assert n['counted']['digest']==w['counted']['digest']
        assert n['counted'].get('event_digests')==w['counted'].get('event_digests')
        assert n['counted']['configuration']==w['counted']['configuration']
        for ph in ('setup','events','teardown'):
            assert n['counted'][ph]['signals']==w['counted'][ph]['signals']
        for key in keys:
            assert n['event_delta'].get(key)==w['event_delta'].get(key),(case,v,key,n['event_delta'].get(key),w['event_delta'].get(key))
        matched+=1
print(f'{matched} native/Node logical count and trace comparisons exact; requested memory sizes target-specific')

#!/usr/bin/env python3
"""Check artifact-bound native/Node operation counts and emit dense summary."""
from pathlib import Path
import sys
import json
import hashlib
scratch = Path(sys.argv[1])
modes = (Path(__file__).resolve().parent/'modes.txt').read_text().splitlines()
native = json.loads((scratch/'native-verification.json').read_text())
node = json.loads((scratch/'verification.json').read_text())
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
summary = {}
for mode in modes:
    b = native['builds'][mode]
    fields = b['counterFields']
    assert fields == node['counted'][mode]['counterFields']
    for kind, digest in b['binaries'].items():
        assert sha(scratch/'native'/mode/kind) == digest
    results = {(r['rows'],r['scenario']):r for r in node['counted'][mode]['runtimeStats']}
    counts = {}
    for c in native['cases']:
        n = c['results'][mode]
        rows, scenario = c['fixture'].removesuffix('.bin').split('-',1)
        result = results[int(rows),scenario]
        assert n['production']['verifiedBatches'] == n['counted']['verifiedBatches'] == len(result['snapshots'])-1
        assert n['production']['verifiedResetBatches'] == n['counted']['verifiedResetBatches']
        assert n['production']['disposed'] and n['counted']['disposed']
        # The host and engine use identical fixture operations, but native
        # pointer size can change byte gauges. Compare semantic counts separately.
        for field in ('candidate_visits','scan_visits','dependent_edge_visits','order_steps','tree_steps','enqueues','block_activations', *[f for f in fields if f.startswith('activation_') or f=='shortcut_tests']):
            i = fields.index(field)
            values = [snap[i]-n['counted']['runtimeStats'][0][i] for snap in n['counted']['runtimeStats']]
            assert values == [snap[i]-result['snapshots'][0][i] for snap in result['snapshots']], (mode, rows, scenario, field)
        for f in ('live_edges','block_count'):
            i=fields.index(f)
            assert n['counted']['disposedRuntimeStats'][i] == result['disposed'][i] == 0
        counts[(rows,scenario)] = {f:result['snapshots'][-1][i]-result['snapshots'][0][i]
                                    for i,f in enumerate(fields)
                                    if f in ('order_steps','tree_steps','block_activations','candidate_visits') or f.startswith('activation_') or f=='shortcut_tests'}
    summary[mode] = {'/'.join(k):v for k,v in counts.items()}
(scratch/'count-summary.json').write_text(json.dumps(summary,indent=2)+'\n')
print('Native and Node semantic counters agree across all workbooks.')

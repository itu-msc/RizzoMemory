#!/usr/bin/env python3
"""Recompute statistics from archived timing bytes; never run a benchmark."""
import argparse
import csv
import gzip
import hashlib
import json
import math
from pathlib import Path
import statistics
import tarfile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent.parent
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--output-dir", type=Path, required=True)
out = parser.parse_args().output_dir
ORDERS = ['forward', 'reverse']
SCENARIOS = ['dense', 'sparse', 'switch', 'churn', 'diamond']
CASES = [(r, s) for r in (128, 1280) for s in SCENARIOS]
MODES = ['ready-f1-t0', 'ready-f1-t1', 'ready-f0-t0', 'ready-f0-t1',
         'scan-f1-t0', 'scan-f1-t1', 'ready-f1-a', 'ready-f1-b',
         'ready-f0-a', 'scan-f1-a', 'scan-f1-b']
GATES = ['tail-off', 'gate-off', 'gate-on']
sha = lambda b: hashlib.sha256(b).hexdigest()
def read_tar(t, name):
    return t.extractfile(name).read()
def checksums(data):
    return {name.removeprefix('./'): h for h, name in
            (line.split(maxsplit=1) for line in data.decode().splitlines())}
def rotate(modes, i):
    i %= len(modes)
    return modes[i:] + modes[:i]
def summary(samples):
    assert len(samples) == 21 and all(math.isfinite(x) and x >= 0 for x in samples)
    return {'median': statistics.median(samples), 'p95': sorted(samples)[19]}
def js_summary(samples, n_batches):
    for sample in samples:
        assert len(sample['batches']) == n_batches
        for key in ('core', 'bridge', 'total'):
            assert math.isclose(sample[key], sum(b[key] for b in sample['batches']), abs_tol=1e-10)
        assert math.isclose(sample['total'], sample['core'] + sample['bridge'], abs_tol=1e-10)
    return {key: summary([s[key] for s in samples]) for key in ('core', 'bridge', 'total', 'outer')}

raw = tarfile.open(HERE / 'raw-timing.tar.gz', 'r:gz')
rawhashes = checksums((HERE / 'raw-timing.sha256').read_bytes())
assert {m.name for m in raw.getmembers() if m.isfile()} == set(rawhashes)
for name, digest in rawhashes.items():
    assert sha(read_tar(raw, name)) == digest
assert not any(m.isfile() and m.name.startswith('gate/') for m in raw.getmembers())
for name, digest in checksums(read_tar(raw, 'gate-retry/SHA256SUMS')).items():
    assert rawhashes['gate-retry/' + name] == digest

feas = tarfile.open(ROOT / 'feasibility/evidence.tar.gz', 'r:gz')
gate_archive = tarfile.open(ROOT / 'locality/gate-artifacts.tar.gz', 'r:gz')
check = json.loads((ROOT / 'feasibility/check.json').read_bytes())
assert check == json.loads(read_tar(feas, 'check.json'))
nodeproof = json.loads(read_tar(feas, 'node-verification.json'))
gateproof_bytes = gzip.decompress((ROOT / 'locality/node-verification.json.gz').read_bytes())
gateproof = json.loads(gateproof_bytes)
manifest_bytes = (ROOT / 'locality/manifest.json').read_bytes()
manifest = json.loads(manifest_bytes)
assert manifest_bytes == read_tar(gate_archive, 'manifest.json')
for kind, digest in manifest['native'].items():
    assert sha(read_tar(gate_archive, 'ready-f1-t1/' + kind)) == digest
assert sha(read_tar(gate_archive, 'ready-f1-t1/native-verification.json')) == manifest['sourceInputs']['native-verification.json']
assert manifest['artifacts'] == gateproof['artifacts']
for name, digest in manifest['artifacts']['gate'].items():
    assert sha(read_tar(gate_archive, 'ready-f1-t1/web/src/generated/' + name)) == digest
for name, digest in manifest['artifacts']['tail-off'].items():
    assert sha(read_tar(feas, 'ready-f1-t0/web/src/generated/' + name)) == digest
assert sha(manifest_bytes) == gateproof['manifestSHA']
for mode in MODES:
    for kind, digest in check['builds'][mode]['native'].items():
        assert sha(read_tar(feas, f'native/{mode}/{kind}')) == digest
    for name, entry in check['builds'][mode]['wasm'].items():
        data = read_tar(feas, f'{mode}/web/src/generated/{name}')
        assert sha(data) == entry['sha256'] and len(data) == entry['bytes']
for name, result in nodeproof['production'].items():
    assert result['sha256'] == check['oracle']
    assert (result['events'], result['lifetimes']) == (970, 20)
    if name != 'js':
        assert result['artifact'] == check['builds'][name]['wasm']['spreadsheet.wasm']['sha256']

summaries = {}
fixtures, plans = None, gateproof['plans']
for order in ORDERS:
    modes = MODES if order == 'forward' else MODES[::-1]
    n = json.loads(read_tar(raw, f'feasibility/{order}/native.json'))
    j = json.loads(read_tar(raw, f'feasibility/{order}/node.json'))
    assert n['phase'] == 'time'
    if fixtures is None:
        fixtures = n['fixtures']
    assert n['fixtures'] == fixtures
    assert list(n['builds']) == modes
    for mode in modes:
        assert n['builds'][mode]['binaries'] == check['builds'][mode]['native']
        proof = read_tar(feas, f'native/{mode}/verification.json')
        assert sha(proof) == n['verification'][mode]
        proof = json.loads(proof)
        assert proof['fixtures'] == fixtures
        assert proof['builds'][mode] == n['builds'][mode]
        assert len(proof['cases']) == 10
        for i, case in enumerate(proof['cases']):
            assert case['fixture'] == f'{CASES[i][0]}-{CASES[i][1]}.bin'
            for result in case['results'].values():
                assert result['disposed']
                assert result['verifiedBatches'] == len(plans[i]['trace'])
                assert result['verifiedResetBatches'] == len(plans[i]['reset'])
        for part in ('mjs', 'wasm'):
            assert j['metadata']['artifacts'][mode][part] == check['builds'][mode]['wasm'][f'spreadsheet.{part}']['sha256']
    assert j['metadata']['names'] == ['js'] + modes
    assert (j['metadata']['warmSamples'], j['metadata']['coldSamples'], j['metadata']['preconditionReplays']) == (21, 0, 3)
    assert j['metadata']['seed'] == gateproof['seed']
    assert len(n['cases']) == len(j['cases']) == 10
    for i, (rows, scenario) in enumerate(CASES):
        nc, jc, plan = n['cases'][i], j['cases'][i], plans[i]
        assert nc['fixture'] == f'{rows}-{scenario}.bin'
        assert nc['order'] == rotate(modes, i)
        assert (jc['rows'], jc['scenario']) == (rows, scenario)
        assert jc['trace'] == plan['trace'] and jc['reset'] == plan['reset']
        for mode in modes:
            result = nc['results'][mode]['production']
            assert result['disposed'] and set(nc['results'][mode]) == {'production'}
            assert (result['scheduler'], result['flags']) == (n['builds'][mode]['scheduler'], n['builds'][mode]['flags'])
            for s in result['samples']:
                assert s['coreNs'] == sum(s['batchNs']) and len(s['batchNs']) == len(plan['trace'])
            stats = summary([s['coreNs'] / 1e6 for s in result['samples']])
            assert stats == result['summaryMs']
            summaries['native', order, rows, scenario, mode] = {'core': stats}
        for mode in ['js'] + modes:
            result = jc['engines'][mode]
            assert result['cold'] == {'samples': [], 'summary': {}}
            stats = js_summary(result['warm']['samples'], len(plan['trace']))
            assert stats == result['warm']['summary']
            summaries['node', order, rows, scenario, mode] = stats

for order in ORDERS:
    for life in ['fresh', 'reused']:
        g = json.loads(read_tar(raw, f'gate-retry/{order}-{life}.json'))
        for key in ('manifestSHA', 'artifacts', 'traceSHA', 'frontendHashes', 'seed', 'plans'):
            assert g[key] == gateproof[key]
        assert g['verificationSHA'] == sha(gateproof_bytes)
        assert (g['order'], g['lifecycle'], g['warmSamples'], g['preconditionReplays']) == (order, life, 21, 3)
        assert len(g['records']) == len(plans) == 10
        for i, (rows, scenario) in enumerate(CASES):
            record = g['records'][i]
            assert (record['rows'], record['scenario']) == (rows, scenario)
            assert record['order'] == rotate(GATES if order == 'forward' else GATES[::-1], i)
            digests = set()
            for report in gateproof['reports'].values():
                assert (report[i]['rows'], report[i]['scenario']) == (rows, scenario)
                for mode in GATES:
                    proof = report[i]['modes'][mode]
                    digests.add(proof['oracleDigest'])
                    assert len(proof['records']) == 24
                    for replay, item in enumerate(proof['records']):
                        assert item == dict(replay=replay, resetBatches=len(plans[i]['reset']),
                                            traceBatches=len(plans[i]['trace']), capacity=16908288)
            assert len(digests) == 1
            for mode in GATES:
                m = record['modes'][mode]
                assert all(m[k] == 16908288 for k in ('beforeSetup', 'afterSetup', 'finalCapacity', 'disposedCapacity'))
                summaries['gate-' + life, order, rows, scenario, mode] = js_summary(m['records'], len(plans[i]['trace']))

# Every ratio uses a same-order, same-size, same-workload denominator.
records = []
def add(target, order, rows, scenario, mode, baseline, baseline_target=None):
    base_target = baseline_target or target
    for metric, stats in summaries[target, order, rows, scenario, mode].items():
        ctrl = summaries[base_target, order, rows, scenario, baseline][metric]
        for stat, numerator in stats.items():
            denominator = ctrl[stat]
            records.append(dict(target=target, baseline_target=base_target, order=order,
                rows=rows, scenario=scenario, mode=mode, baseline=baseline, metric=metric,
                statistic=stat, numerator_ms=numerator, denominator_ms=denominator,
                ratio=numerator / denominator))
for order in ORDERS:
    for rows, scenario in CASES:
        for target in ['native', 'node']:
            for group, variants in [('ready-f1', ['t1', 'a', 'b']),
                                    ('ready-f0', ['t1', 'a']), ('scan-f1', ['t1', 'a', 'b'])]:
                for variant in variants:
                    add(target, order, rows, scenario, f'{group}-{variant}', f'{group}-t0')
                    if variant != 't1':
                        add(target, order, rows, scenario, f'{group}-{variant}', f'{group}-t1')
        for life in ['fresh', 'reused']:
            target = 'gate-' + life
            for mode, baseline in [('gate-on', 'gate-off'), ('gate-off', 'tail-off'), ('gate-on', 'tail-off')]:
                add(target, order, rows, scenario, mode, baseline)
        for mode in GATES:
            add('gate-reused', order, rows, scenario, mode, mode, 'gate-fresh')

out.mkdir(parents=True, exist_ok=False)
with (out / 'ratios.csv').open('x', newline='') as f:
    w = csv.DictWriter(f, fieldnames=list(records[0]))
    w.writeheader()
    w.writerows(records)

print(f'Raw hashes: {len(rawhashes)} exact files, gate retry manifest agrees.')
print('Verified native 11 modes x 10 cases x 2 orders; Node 12 engines x 10 cases x 2 orders.')
print('Gate: 3 modes x 10 cases x 2 orders x 2 lifecycles; all capacity fields 16908288.')
print('All reports have 21 samples per engine/case; batch sums and supplied summaries agree.')
print('Artifact and archival oracle proof hashes agree; gate 2,880 full verification iterations match.')
print(f'Wrote {len(records)} ratios. Core comparisons follow (median of ratios, range, number >1).')
groups = {}
for r in records:
    if r['metric'] != 'core': continue
    key = (r['target'], r['baseline_target'], r['mode'], r['baseline'],
           'dense' if r['scenario'] == 'dense' else 'non-dense', r['statistic'])
    groups.setdefault(key, []).append(r['ratio'])
for k, v in groups.items():
    print(' | '.join(k), f'| {statistics.median(v):.4f} [{min(v):.4f}, {max(v):.4f}] {sum(x>1 for x in v)}/{len(v)}')

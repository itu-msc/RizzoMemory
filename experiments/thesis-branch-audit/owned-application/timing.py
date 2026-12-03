#!/usr/bin/env python3
"""Optional parent-operated serial benchmark. This study does not run it."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess

CASES = {
    'dashboard-sparse':['dashboard',256,32,256],
    'dashboard-dense':['dashboard',256,1,256],
    'ho-list-sparse':['list',32,4064,64],
    'ho-list-dense':['list',1024,0,64],
    'ho-adverse-scan':['map-scan',1024,0,64],
}
def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('work',type=Path)
    p.add_argument('--evidence',type=Path,default=Path(__file__).with_name('counts.json.gz'))
    p.add_argument('--cpu',type=int,required=True)
    p.add_argument('--pairs',type=int,default=8)
    p.add_argument('--policy',choices=('default','lean'),default='lean')
    p.add_argument('--case',choices=CASES,action='append')
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args()
    assert not a.output.exists() and a.pairs>=2 and a.pairs%2==0
    assert a.cpu in os.sched_getaffinity(0)
    with gzip.open(a.evidence,'rt') as f: evidence=json.load(f)
    work=a.work.resolve()
    report={'cpu':a.cpu,'pairs':a.pairs,'policy':a.policy,
            'evidence_sha256':hashlib.sha256(a.evidence.read_bytes()).hexdigest(),'rows':{}}
    for case in a.case or CASES:
        group='ho' if case.startswith('ho-') else 'app'
        row=evidence['applications'][f'{a.policy}/{case}']
        binaries=[work/f'{a.policy}-{group}-0-{i}' for i in range(2)]
        for b in binaries:
            assert hashlib.sha256(b.read_bytes()).hexdigest()==evidence['hashes'][str(b)]
        samples=[[],[]]
        order=[]
        for rep in range(a.pairs):
            order.append([rep%2,1-rep%2])
            for i in order[-1]:
                output=json.loads(subprocess.check_output(['taskset','-c',str(a.cpu),str(binaries[i]),*map(str,CASES[case])]))
                reference=row[str(bool(i))]
                for k in ('digest','event_digests','configuration','kind','active','idle','event_count'):
                    assert output.get(k)==reference.get(k),(case,i,k)
                for k in ('setup','events','teardown'):
                    assert output[k]['signals']==reference[k]['signals']
                assert output['step_ns']>0
                samples[i].append(output['step_ns'])
        ratios=[b/a for a,b in zip(*samples)]
        report['rows'][case]={'baseline_ns':samples[0],'transfer_ns':samples[1],'order':order,'ratios':ratios,'median_ratio':statistics.median(ratios),
                              'binaries':[{'path':str(b),'sha256':evidence['hashes'][str(b)]} for b in binaries]}
    a.output.write_text(json.dumps(report,indent=2)+'\n')

if __name__=='__main__': main()

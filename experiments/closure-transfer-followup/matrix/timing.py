#!/usr/bin/env python3
"""Serial, adjacent baseline comparison. Does not compile; checks every execution."""
import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import statistics
import subprocess

HERE = Path(__file__).resolve().parent
CASES = {
    'dashboard-sparse': ('app',['dashboard',256,32,256]),
    'dashboard-dense': ('app',['dashboard',256,1,256]),
    'list-heavy': ('app',['heavy',256,0,128]),
    'ho-list-sparse': ('ho',['list',32,4064,64]),
    'ho-list-dense': ('ho',['list',1024,0,64]),
    'ho-adverse-scan': ('ho',['map-scan',1024,0,64]),
    'ho-adverse-sparse': ('ho',['map-scan',32,4064,64]),
    'capture': ('capture',[]),
    'pure-structures': ('pure-structures',[]),
}
CONFIGS = ('default','ready-off','ready-callback','ready-transfer','ready-both',
           'scan-both','dest-both','ready-both-ho0')
DESIGNS = ('blanket','captured','retained')

def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def check(output, ref, case):
    if case in ('capture','pure-structures'):
        # The repeated host checks every one of its expected strings.
        ns=int(output)
    else:
        x=json.loads(output)
        for field in ('kind','configuration','active','idle','event_count','digest','event_digests'):
            assert x.get(field)==ref.get(field),(case,field)
        for phase in ('setup','events','teardown'):
            assert x[phase]['signals']==ref[phase]['signals'],(case,phase)
        ns=x['step_ns']
    assert ns>0,(case,ns)
    return ns

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('work',type=Path); p.add_argument('--evidence',type=Path,default=HERE/'counts.json.gz')
    p.add_argument('--cpu',type=int,required=True); p.add_argument('--pairs',type=int,default=8)
    p.add_argument('--config',choices=CONFIGS,action='append')
    p.add_argument('--case',choices=CASES,action='append')
    p.add_argument('--design',choices=DESIGNS,action='append')
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args()
    assert a.cpu in os.sched_getaffinity(0)
    assert a.pairs>=2 and a.pairs%2==0 and not a.output.exists()
    with gzip.open(a.evidence,'rt') as f: evidence=json.load(f)
    env={k:v for k,v in os.environ.items() if not k.startswith(('RIZZO_','RZ_HEAP_'))}
    report=dict(cpu=a.cpu,pairs=a.pairs,evidence_sha256=sha(a.evidence),runner_sha256=sha(Path(__file__)),rows={})
    work=a.work.resolve()
    for config in dict.fromkeys(a.config or ('default','ready-both')):
        for case in dict.fromkeys(a.case or CASES):
            key=f'{config}/{case}'
            if key not in evidence['rows']:
                assert not a.case,(key,'no prepared row')
                continue
            group,args=CASES[case]
            for design in dict.fromkeys(a.design or DESIGNS):
                labels=('baseline',design)
                bins=[work/f'{config}-{group}-{d}-0' for d in labels]
                hashes=[sha(b) for b in bins]
                for b,digest in zip(bins,hashes):
                    assert digest==evidence['manifest']['binaries'][str(b)],b
                order=[]; samples=[[],[]]
                for rep in range(a.pairs):
                    order.append([rep%2,1-rep%2])
                    for i in order[-1]:
                        result=subprocess.run(['taskset','-c',str(a.cpu),str(bins[i]),*map(str,args)],
                                              env=env,capture_output=True,check=True,timeout=180)
                        assert not result.stderr,result.stderr
                        samples[i].append(check(result.stdout,evidence['rows'][key][labels[i]],case))
                ratios=[b/base for base,b in zip(*samples)]
                report['rows'][f'{key}/{design}']=dict(baseline_ns=samples[0],variant_ns=samples[1],
                    ratios=ratios,median_ratio=statistics.median(ratios),order=order,
                    binaries=[dict(path=str(b),sha256=digest) for b,digest in zip(bins,hashes)])
                print(key,design,statistics.median(ratios),flush=True)
    assert report['rows']
    with a.output.open('x') as f: json.dump(report,f,indent=2); f.write('\n')

if __name__=='__main__': main()

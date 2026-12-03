#!/usr/bin/env python3
import hashlib, json, os, pathlib, subprocess, sys
root=pathlib.Path(__file__).resolve().parent
mode=sys.argv[1]
assert mode in ('verify','time')
if mode=='time': assert os.environ.get('CONTINUATION_QUIET_WINDOW')=='confirmed'
manifest=json.loads((root/'manifest.json').read_text())
sha=lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
for f,h in manifest['files'].items(): assert sha(root/f)==h,f
out=pathlib.Path(sys.argv[2]).resolve()
assert not out.exists()
if mode=='time':
    report=json.loads((root/'verification.json').read_text())
    assert report['manifest']==sha(root/'manifest.json')
    assert len(report['cases'])==10
cases={}
reps=int(os.environ.get('PHASE_REPS','200'))
samples=int(os.environ.get('PHASE_SAMPLES','5'))
def native(name,f,args):
    with f.open('rb') as fd:
        return json.loads(subprocess.check_output([str(root/name),*args],stdin=fd))
def node(name,f,args,flags=()):
    return json.loads(subprocess.check_output(['node',*flags,str(root/'node.mjs'),name,str(f),*args]))
selected=os.environ.get('PHASE_CASES','').split(',')
for f in sorted((root/'fixtures').glob('*.bin')):
    if mode=='time' and selected!=[''] and f.stem not in selected: continue
    r={}
    if mode=='verify':
        for v in ['baseline','markers','counts']: r[v]=native(v,f,['verify'])
        for v in ['js','js-counted','wasm','wasm-named','wasm-optimized']: r[v]=node(v,f,['verify'])
        for k in ['verifiedBatches','verifiedResetBatches','disposed']:
            assert len({v[k] for v in r.values()})==1,k
        assert all((r[v]['scheduler'],r[v]['flags'])==(4,11) for v in ['baseline','markers','counts'])
        assert r['counts']['counts'][4]==r['js-counted']['counts']['formulaValue']
    else:
        args=[str(reps),str(samples)]
        for v,interval in [('baseline',0),('markers',0),('markers',100),('markers',257)]:
            r[f'{v}-{interval}']=native(v,f,['time',*args,str(interval)])
        for v,flags in [('js',()),('js',('--no-turbo-inlining',)),('wasm',()),('wasm-named',()),('wasm-optimized',())]:
            tag=v+('-noinline' if flags else '')
            r[tag+'-control']=node(v,f,['time',*args],flags)
            if v!='wasm':
                for interval in [100,257]:
                    r[tag+f'-profile-{interval}']=node(v,f,['profile',*args,str(interval)],flags)
    cases[f.name]=r
    print(f.name, file=sys.stderr,flush=True)
with out.open('x') as fd: json.dump({'manifest':sha(root/'manifest.json'),'mode':mode,'cases':cases},fd,indent=2)

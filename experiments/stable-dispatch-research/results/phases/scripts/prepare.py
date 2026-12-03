#!/usr/bin/env python3
"""Build isolated native phase probes and named Wasm sampling variant."""
import hashlib, json, pathlib, re, shutil, subprocess, sys
P = pathlib.Path
here = P(__file__).resolve().parent
repo = here.parents[2]
old = P('/tmp/rizzo-tail-overhead.agnsXw')
source = old/'ready-f1-b'
out = P(sys.argv[1]).resolve()
out.mkdir()
sha = lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
prior = json.loads((old/'native/ready-f1-b/build.json').read_text())
for f,h in prior['inputs'].items():
    assert sha(source/f)==h, f
ho = repo/'experiments/ho-auto-policy/ho-auto.h'
assert sha(ho)==prior['hoSha256']
driver = repo/'experiments/continuation-allocation/measurement/native.c'
assert sha(driver)==prior['driverSha256']
fixtures = json.loads((old/'native-verification.json').read_text())['fixtures']
(out/'fixtures').mkdir()
for f,h in fixtures.items():
    assert sha(old/'fixtures'/f)==h
    shutil.copy2(old/'fixtures'/f,out/'fixtures'/f)
# Category definitions. The nearest scope wins, even in notification/refresh.
sites = {
 'src/runtime/heap.h': {'rz_heap_advance_current':'DISPATCH'},
 'src/runtime/heap_index.h': {'rz_heap_seed':'QUEUE','rz_heap_notify':'NOTIFY','rz_heap_delta_update':'REFRESH'},
 'src/runtime/heap_blocks.h': {f' rz_heap_block_{s}'.strip():'QUEUE' for s in ['enqueue','pop','before','insert','remove','clear','dequeue']},
 'web/spreadsheet-host.c': {'set_attachment':'DISPATCH'},
 'web/.build/spreadsheet.c': {f'rizz_sheet_{s}_value':'FORMULA' for s in ['left','right','diamond','selected','dependent','child']},
}
# Match definitions only, not prototypes or callers.
def instrument(p, funcs, wasm):
    s=p.read_text()
    for fn, cat in funcs.items():
        pattern = r'(?m)^([^\n;{}]*\b'+fn+r'\([^;{}]*?\)\s*\{)'
        def sub(m):
            return ('__attribute__((noinline)) '+m[1]) if wasm else (m[1]+'\n    PHASE_SCOPE('+cat+');')
        s,n=re.subn(pattern,sub,s)
        assert n==1,(p,fn,n)
    p.write_text(s)
common = ['-O2','-include',str(ho),'-DRZ_HEAP_SCHEDULER=4','-DRZ_HEAP_DESTINATION=1','-DRZ_HEAP_DEFER_BLOCKS=1','-DRZ_HEAP_STABLE_TAIL=2','-DRZ_HEAP_CHANNEL_HEADS=0','-DRZ_HEAP_DELAY_FUSION=1','-DRZ_HEAP_TAIL_REPLACEMENT=1','-DSHEET_SCHEDULER_BUILD']
commands={}
for variant in ['native','wasm','wasm-optimized']:
    root=out/variant
    for f in prior['inputs']:
        p=root/f
        p.parent.mkdir(parents=True,exist_ok=True)
        shutil.copy2(source/f,p)
    for f,funcs in sites.items():
        if variant!='wasm-optimized': instrument(root/f,funcs,variant=='wasm')
    includes = ['-I',str(root/'web'),'-I',str(root/'src/runtime'),'-I',str(root/'web/.build')]
    if variant=='native':
        (root/"driver-common.h").write_text(driver.read_text().split("int main(int argc, char **argv)")[0])
        includes += ["-I",str(root)]
        for name,mode in [('baseline',0),('markers',1),('counts',2)]:
            cmd=['cc','-std=gnu11',*common,*includes,'-I',str(here),'-DPHASE_MODE='+str(mode),str(here/'native.c'),'-o',str(out/name),'-lm']
            subprocess.run(cmd,check=True)
            commands[name]=cmd
    else:
        emcc='/tmp/rizzo-web.hFZAnf/emsdk-4.0.10/upstream/emscripten/emcc'
        exports='_sheet_start,_sheet_tx_data,_sheet_apply,_sheet_collect,_sheet_dispose,_sheet_stats_data,_sheet_scheduler_mode,_sheet_experiment_flags'
        cmd=[emcc,*common,*includes,'-g2','--no-entry',str(root/'web/spreadsheet-host.c'),'-sMODULARIZE=1','-sEXPORT_ES6=1','-sENVIRONMENT=web','-sALLOW_MEMORY_GROWTH=1','-sABORTING_MALLOC=0','-sEXPORTED_RUNTIME_METHODS=HEAP32,HEAPU8','-sEXPORTED_FUNCTIONS='+exports,'-o',str(out/('named.mjs' if variant=='wasm' else 'optimized.mjs'))]
        subprocess.run(cmd,check=True)
        commands[variant]=cmd
for name in ['spreadsheet.mjs','spreadsheet.wasm']:
    p=source/'web/src/generated'/name
    shutil.copy2(p,out/name)
js=out/'js'
js.mkdir()
js_inputs={}
for f in ['js-engine.js','store.js','workbook.js','wasm-engine.js']:
    p=source/'web/src/spreadsheet'/f
    js_inputs[f]=sha(p)
    shutil.copy2(p,js/f)
(js/'package.json').write_text('{"type":"module"}\n')
s=(js/'js-engine.js').read_text()
for fn in ['formulaValue','enqueueDependents','recompute','storeValue','propagate','applyAction','addEdge','removeEdge']:
    pattern=r'(function '+fn+r'\([^)]*\) \{)'
    s,n=re.subn(pattern,r'\1\n  ++phaseCounts.'+fn+';',s)
    assert n==1,fn
s='export const phaseCounts = '+json.dumps({f:0 for f in ['formulaValue','enqueueDependents','recompute','storeValue','propagate','applyAction','addEdge','removeEdge']})+';\n'+s
s=s.replace('const node = edges[slot];','++phaseCounts.edgeVisits;\n    const node = edges[slot];').replace('queued[node] = 1;','++phaseCounts.enqueues;\n    queued[node] = 1;')
s=s.replace('"removeEdge": 0','"removeEdge": 0, "edgeVisits": 0, "enqueues": 0')
(js/'counted.js').write_text(s)
for f in ['node.mjs','run.py']:
    shutil.copy2(here/f,out/f)
manifest={'baseCommit':'74ca09f','source':str(source),'sourceHashes':prior['inputs'],'jsSourceHashes':js_inputs,'hoHash':sha(ho),'sites':sites,'commands':commands,'files':{str(p.relative_to(out)):sha(p) for p in sorted(out.rglob('*')) if p.is_file()}}
(out/'manifest.json').write_text(json.dumps(manifest,indent=2)+'\n')

#!/usr/bin/env python3
"""Pinned historical fork, original branch, and branch helper-only opt-out."""
import gzip
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

HERE=Path(__file__).resolve().parent
EXP=HERE.parents[1]
WORK=Path(sys.argv[1]).resolve()
OUTPUT=Path(sys.argv[2]).resolve()
if OUTPUT.exists():
    raise FileExistsError(OUTPUT)
if not WORK.is_dir() or any(WORK.iterdir()):
    raise ValueError('historical replay requires a fresh empty work directory')
PINS=('f474acc','d9701d9','10c131d')
def sha(path): return hashlib.sha256(path.read_bytes()).hexdigest()
def run(args,cwd=WORK):
    args=list(map(str,args))
    p=subprocess.run(args,cwd=cwd,capture_output=True,timeout=180,check=True)
    evidence['commands'].append({'argv':args,'cwd':str(cwd),'stdout':p.stdout.decode(),'stderr':p.stderr.decode()})
    return p.stdout
evidence={'commands':[],'pins':{},'rows':{}}
expected=''.join(f'p3:{7+i}\n' for i in range(9)).encode()
metrics=(EXP/'research-candidate/metrics.h').read_text()
metrics=metrics.replace('X(advances) \\', 'X(advances) X(owned_unique) X(owned_captures) X(owned_managed) \\')
assert 'X(owned_unique)' in metrics
for pin in PINS:
    archive=WORK/pin
    if not archive.exists():
        archive.mkdir()
        with subprocess.Popen(['git','archive',pin],cwd=HERE,stdout=subprocess.PIPE) as p:
            subprocess.run(['tar','-x','-C',archive],stdin=p.stdout,check=True)
            assert p.wait()==0
    exe=archive/'_build/default/src/bin/main.exe'
    if not exe.exists(): run(['opam','exec','--','dune','build','src/bin/main.exe'],archive)
    evidence['pins'][pin]={'commit':run(['git','rev-parse',pin],HERE).decode().strip(),'compiler_sha256':sha(exe)}
    model=WORK/f'historical-model-{pin}'; model.mkdir()
    run([exe,'--overwrite-stdpath',archive/'src/stdlib',HERE/'historical.rizz','-o',model/'model'],archive)
    evidence['pins'][pin]['model_sha256']=sha(model/'model.c')
    for mode in ('plain','counted','optout') if pin!='f474acc' else ('plain','counted'):
        runtime=archive/'src/runtime'
        if mode!='plain':
            dest=WORK/f'historical-runtime-{pin}-{mode}'
            shutil.copytree(runtime,dest); runtime=dest
            (runtime/'metrics.h').write_text(metrics)
            (runtime/'allocation.h').write_text('#pragma once\n#include "metrics.h"\n#define rz_malloc dp_malloc\n#define rz_free dp_free\n')
            core=runtime/'core.h'; s=core.read_text()
            s=s.replace('if (obj) obj->header.refcount++;','if (obj) { ++dp.pointer_inc; if (obj->header.obj_type == RZ_PARTIAL_APP) ++dp.pap_inc; obj->header.refcount++; }')
            s=s.replace('rz_refcount_t new_count = --obj->header.refcount;','++dp.pointer_dec; if (obj->header.obj_type == RZ_PARTIAL_APP) ++dp.pap_dec;\n    rz_refcount_t new_count = --obj->header.refcount;')
            for sym in ('inc','dec'):
                s=s.replace(f'static inline void rz_refcount_{sym}_box(rz_box_t box) {{',f'static inline void rz_refcount_{sym}_box(rz_box_t box) {{\n    ++dp.box_{sym}_calls;')
            s=s.replace('    rz_function_t* fun = (rz_function_t*) rz_malloc(sizeof(rz_function_t) + num_free_vars * sizeof(rz_box_t));','    ++dp.pap_alloc; dp.pap_bytes += sizeof(rz_function_t) + num_free_vars * sizeof(rz_box_t);\n    rz_function_t* fun = (rz_function_t*) rz_malloc(sizeof(rz_function_t) + num_free_vars * sizeof(rz_box_t));')
            s=s.replace('rz_free(fun);','++dp.pap_free; rz_free(fun);')
            if pin!='f474acc':
                start=s.index('static inline rz_box_t rz_apply1_owned('); end=s.index('\n}',start)
                f=s[start:end]
                point='    if(fun_arity == n + 1) {'
                assert f.count(point)==1
                instrumentation='''    ++dp.owned_unique; dp.owned_captures += n;
    for (size_t i=0; i<n; ++i) {
        rz_box_t box = fun_free_args->args[i];
        dp.owned_managed += !rz_is_boxed(box) && box.as.obj != NULL;
    }
'''
                f=f.replace(point,instrumentation+point)
                if mode=='optout':
                    f=f.replace(point,'    return rz_apply1(fun_obj,arg);\n'+point)
                s=s[:start]+f+s[end:]
            core.write_text(s)
        binary=WORK/f'historical-{pin}-{mode}'
        run(['cc','-std=gnu11','-O3',*(['-DDP_PROFILE'] if mode!='plain' else []),'-I',runtime,'-I',model,HERE/'historical.c','-o',binary,'-lm'])
        out=run([binary])
        semantic=out.split(b'@resource ')[0]
        assert semantic==expected,(pin,mode,semantic)
        row={'binary_sha256':sha(binary),'semantic_stdout':semantic.decode(),'runtime_core_sha256':sha(runtime/'core.h')}
        if mode!='plain':
            row['counts']=json.loads(out.split(b'@resource ')[1])['counts']
        evidence['rows'][f'{pin}/{mode}']=row
        print(pin,mode,row.get('counts'),flush=True)
    if pin!='f474acc':
        a=evidence['rows'][f'{pin}/optout']['counts']; b=evidence['rows'][f'{pin}/counted']['counts']
        assert a['owned_unique']==b['owned_unique'] and a['owned_managed']==b['owned_managed']
        assert a['rc_mutations']-b['rc_mutations']==2*b['owned_managed']+b['owned_unique']
        assert a['box_inc_calls']-b['box_inc_calls']==a['box_dec_calls']-b['box_dec_calls']==b['owned_captures']
        assert a['malloc_calls']==b['malloc_calls']
with gzip.open(OUTPUT,'xt') as f: json.dump(evidence,f,indent=2)

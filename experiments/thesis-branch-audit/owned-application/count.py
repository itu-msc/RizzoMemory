#!/usr/bin/env python3
"""Counts-only, pinned compiler and disposable runtime experiment."""
import gzip
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
EXP = HERE.parents[1]
sys.path.insert(0, str(EXP / 'profile-correctness'))
import run as correctness
candidate = correctness.candidate
ARCHIVE = Path(sys.argv[1]).resolve() / '966f97f'
WORK = Path(sys.argv[2]).resolve()
OUTPUT = Path(sys.argv[3]).resolve()
if OUTPUT.exists():
    raise FileExistsError(OUTPUT)
WORK.mkdir()
env = {k:v for k,v in os.environ.items() if not k.startswith(('RIZZO_', 'RZ_HEAP_'))}
commands = []
results = {'commands':commands,'cases':{},'applications':{},'hashes':{}}
def run(args, cwd=WORK):
    args = list(map(str,args))
    p = subprocess.run(args,cwd=cwd,env=env,capture_output=True,check=False,timeout=180)
    commands.append(dict(argv=args,cwd=str(cwd),returncode=p.returncode,stderr=p.stderr.decode(errors='replace')))
    if p.returncode:
        raise RuntimeError((args,p.stderr.decode(errors='replace'),p.stdout.decode(errors='replace')[-4000:]))
    return p.stdout

hist = r'''
/* One histogram bin per observed (unique, saturated, captures, managed). */
static struct { unsigned unique, saturated, captures, managed; uint64_t calls; } hist[1024];
static unsigned hist_size;
static void hist_record(unsigned unique, unsigned sat, unsigned n, unsigned managed) {
    unsigned i=0;
    for (; i<hist_size; ++i)
        if (hist[i].unique==unique && hist[i].saturated==sat &&
            hist[i].captures==n && hist[i].managed==managed) break;
    if (i==hist_size) {
        assert(i<sizeof(hist)/sizeof(hist[0]));
        hist[i].unique=unique; hist[i].saturated=sat;
        hist[i].captures=n; hist[i].managed=managed; ++hist_size;
    }
    ++hist[i].calls;
}
static void hist_print(void) {
    printf(",\"apply_histogram\":[");
    for (unsigned i=0; i<hist_size; ++i) {
        printf("%s[%u,%u,%u,%u,%" PRIu64 "]", i?",":"",
            hist[i].unique,hist[i].saturated,hist[i].captures,hist[i].managed,hist[i].calls);
    }
    printf("]");
}
'''
def modify(d, counted, transfer):
    p=d/'core.h'; s=p.read_text()
    start=s.index('    rz_function_t* fun = (rz_function_t*)fun_obj;',s.index('static inline rz_box_t rz_apply1_destination'))
    end=s.index('\n}',start)
    f=s[start:end]
    add = ''
    if transfer or counted:
        add += '    const bool unique = fun_obj->header.refcount == 1;\n'
    if counted:
        add += '''    const size_t captures = fun->_base.header.num_fields;
    unsigned managed = 0;
    for (size_t i = 0; i < captures; i++) {
        rz_box_t box = ARGS_OF(fun)->args[i];
        managed += !rz_is_boxed(box) && box.as.obj != NULL;
    }
    hist_record(unique, fun_arity == captures + 1, captures, managed);
'''
    f=f.replace('    if(fun_arity ==',add+'    if(fun_arity ==',1)
    if transfer:
        f=f.replace('            rz_refcount_inc_box(args[i] = fun_free_args->args[i]);','            args[i] = fun_free_args->args[i];\n            if (!unique) rz_refcount_inc_box(args[i]);')
        f=f.replace('            rz_refcount_inc_box(arg);','            if (!unique) rz_refcount_inc_box(arg);')
        free='if (unique) { '+('++dp.pap_free; ' if counted else '')+'rz_free(fun); } else rz_refcount_dec(fun_obj);'
        assert f.count('rz_refcount_dec(fun_obj);')==2
        f=f.replace('rz_refcount_dec(fun_obj);',free)
    p.write_text(s[:start]+f+s[end:])
    if counted:
        m=d/'metrics.h'; s=m.read_text()
        s=s.replace('static void dp_print(void) {',hist+'\nstatic void dp_print(void) {')
        s=s.replace('    printf("}}");','    printf("}"); hist_print(); printf("}");')
        m.write_text(s)
def check_delta(a,b):
    ac=a['counts']; bc=b['counts']
    h=lambda v: sorted(v['apply_histogram'])
    assert h(a)==h(b),(h(a),h(b))
    unique=sum(c for u,s,n,m,c in h(a) if u)
    managed=sum(m*c for u,s,n,m,c in h(a) if u)
    captures=sum(n*c for u,s,n,m,c in h(a) if u)
    for k,expected in [('pointer_inc',managed),('pointer_dec',managed+unique),('pap_dec',unique),('rc_mutations',2*managed+unique),('box_inc_calls',captures),('box_dec_calls',captures)]:
        # Captured PAPs also reduce pap_dec. Other pointer inc/dec counts are exact.
        if k=='pap_dec': assert ac[k]-bc[k]>=expected
        else: assert ac[k]-bc[k]==expected,(k,ac[k],bc[k],expected)
    for k in ['malloc_calls','malloc_requested_bytes','free_calls','free_requested_bytes','pap_alloc','pap_free','live_requested_bytes']:
        assert ac[k]==bc[k],(k,ac[k],bc[k])
    return {'unique':unique,'managed_captures':managed,'captures':captures,'rc_saved':2*managed+unique,'shared':sum(c for u,s,n,m,c in h(a) if not u)}
def counts(snaps):
    return snaps[-1]['profile']

try:
    runtimes={}
    for counted in (False,True):
        for transfer in (False,True):
            d=WORK/f'runtime-{int(counted)}-{int(transfer)}'
            if counted: candidate.instrument_runtime(ARCHIVE/'src/runtime',d)
            else: shutil.copytree(ARCHIVE/'src/runtime',d)
            modify(d,counted,transfer)
            runtimes[counted,transfer]=d
            results['hashes'][str(d)]=candidate.hashes(d)
    exe=ARCHIVE/'_build/default/src/bin/main.exe'
    results['compiler_sha256']=candidate.sha(exe)
    results['pin']=run(['git','rev-parse','966f97f'],HERE).decode().strip()
    shutil.copyfile(EXP/'profile-correctness/corpus.h',WORK/'corpus.h')
    source_cases={case:EXP/'profile-correctness/fixtures'/case for case in ('pure-int','pure-string','pure-structures','reactive-history','reactive-switch','output_ho')}
    source_cases['capture']=HERE/'capture'
    for policy,variant in [('default','candidate-default'),('lean','lean-ready')]:
        _, opts, flags, config=correctness.VARIANTS[variant]
        for case,source in source_cases.items():
            source=source.resolve()
            model=WORK/f'{policy}-{case}'; model.mkdir()
            run([exe,*opts,'--overwrite-stdpath',ARCHIVE/'src/stdlib',str(source)+'.rizz','-o',model/'model'],ARCHIVE)
            (model/'counted').mkdir()
            candidate.generated(model/'model.c',model/'counted/model.c')
            results['hashes'][str(model/'model.c')]=candidate.sha(model/'model.c')
            row={}
            for transfer in (False,True):
                for counted in (False,True):
                    binary=WORK/f'{policy}-{case}-{int(counted)}-{int(transfer)}'
                    run(['cc','-O3','-std=gnu11',*flags,*(['-DDP_PROFILE','-DRZ_HEAP_STATS'] if counted else []),'-I',runtimes[counted,transfer],'-I',model/'counted' if counted else model,'-I',WORK,str(source)+'.c','-o',binary,'-lm'])
                    results['hashes'][str(binary)]=candidate.sha(binary)
                    output=run([binary])
                    semantic,snaps=correctness.split_stdout(output,counted)
                    assert semantic==Path(str(source)+'.expected').read_bytes(),(case,policy,transfer,counted)
                    if counted:
                        correctness.check_resources(snaps,config)
                        row[str(transfer)]=snaps
            row['delta']=check_delta(counts(row['False']),counts(row['True']))
            results['cases'][f'{policy}/{case}']=row
            print(policy,case,row['delta'],flush=True)
    # Actual dashboard and managed higher-order drivers carry independent value
    # assertions in addition to archived trace comparisons.
    drivers=WORK/'drivers'; candidate.prepare_drivers(drivers,ARCHIVE/'src/runtime')
    app_src,_=candidate.con.source(); (WORK/'app.rizz').write_text(app_src)
    shutil.copy(EXP/'destination-higher-order/model.rizz',WORK/'ho.rizz')
    selected=['dashboard-sparse','dashboard-dense','ho-list-sparse','ho-list-dense','ho-adverse-scan','ho-controls']
    for policy,variant in [('default','candidate-default'),('lean','lean-ready')]:
        _,opts,flags,config=correctness.VARIANTS[variant]
        for group in ('app','ho'):
            model=WORK/f'{policy}-{group}'; model.mkdir()
            run([exe,*opts,'--overwrite-stdpath',ARCHIVE/'src/stdlib',WORK/f'{group}.rizz','-o',model/'model'],ARCHIVE)
            (model/'counted').mkdir(); candidate.generated(model/'model.c',model/'counted/model.c')
            results['hashes'][str(model/'model.c')]=candidate.sha(model/'model.c')
            binaries={}
            for transfer in (False,True):
                for counted in (False,True):
                    binary=WORK/f'{policy}-{group}-{int(counted)}-{int(transfer)}'
                    run(['cc','-O3','-std=c11',*flags,*(['-DDP_PROFILE','-DRZ_HEAP_STATS'] if counted else []),'-I',runtimes[counted,transfer],'-I',model/'counted' if counted else model,'-I',candidate.CON,'-I',drivers,drivers/f'{group}-driver.c','-o',binary,'-lm'])
                    results['hashes'][str(binary)]=candidate.sha(binary); binaries[counted,transfer]=binary
            for case in selected:
                if case.startswith('ho-')!=(group=='ho'): continue
                row={}
                for transfer in (False,True):
                    x=json.loads(run([binaries[True,transfer],*candidate.CASES[case]]))
                    y=json.loads(run([binaries[False,transfer],*candidate.CASES[case]]))
                    candidate.validate(x,y,config)
                    row[str(transfer)]=x
                candidate.same(row['False'],row['True'])
                row['delta']=check_delta(row['False']['teardown']['profile'],row['True']['teardown']['profile'])
                results['applications'][f'{policy}/{case}']=row
                print(policy,case,row['delta'],flush=True)
finally:
    with gzip.open(OUTPUT,'xt') as f: json.dump(results,f,indent=2)

#!/usr/bin/env python3
"""Prepare/count focused native matrix, without running any timed executable."""
import argparse
import ast
import concurrent.futures
import csv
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
AUDIT = EXP / 'thesis-branch-audit/owned-application'
sys.path.insert(0, str(EXP / 'profile-correctness'))
import run as correctness
candidate = correctness.candidate
PIN = '966f97f9eb490d6582877c2b299e084f88e9c874'
COMPILER_SHA = 'b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798'
DESIGNS = ('baseline', 'blanket', 'captured', 'retained')
CASES = {
    'app': ('dashboard-sparse','dashboard-dense','list-heavy'),
    'ho': ('ho-list-sparse','ho-list-dense','ho-adverse-scan','ho-adverse-sparse','ho-controls'),
    'capture': ('capture',),
    'pure-structures': ('pure-structures',),
}
# Runtime scan without destination, scan with destination, ready with and without
# HO. Keep reuse, Perceus, typed and ready settings fixed in the factor contrasts.
READY = (4,1,1,2,0,1)
def cfg(runtime, lp):
    return correctness.profile(runtime, ('hybrid','off',lp,'off'), auto=False)
CONFIGS = {
    'default': correctness.VARIANTS['candidate-default'],
    'ready-off': cfg(READY,'off'),
    'ready-callback': cfg(READY,'callback'),
    'ready-transfer': cfg(READY,'transfer'),
    'ready-both': cfg(READY,'both'),
    'scan-both': cfg((0,0,0,0,0,0),'both'),
    'dest-both': cfg((0,1,0,0,0,0),'both'),
    'ready-both-ho0': cfg((4,1,1,2,0,0),'both'),
}
# Reuse the prior exact histogram and modification code, not top-level execution.
tree = ast.parse((AUDIT/'count.py').read_text())
nodes = [node for node in tree.body if
         (isinstance(node,ast.Assign) and any(isinstance(t,ast.Name) and t.id=='hist' for t in node.targets))
         or (isinstance(node,ast.FunctionDef) and node.name=='modify')]
assert len(nodes)==2
exec(compile(ast.Module(body=nodes,type_ignores=[]),str(AUDIT/'count.py'),'exec'))

def narrow(d, counted, design):
    p=d/'core.h'; s=p.read_text()
    start=s.index('    rz_function_t* fun = (rz_function_t*)fun_obj;',s.index('static inline rz_box_t rz_apply1_destination'))
    end=s.index('\n}',start)
    body=s[start:end]
    if design == 'captured':
        # Keep the actual uniqueness histogram unchanged. The transfer
        # predicate excludes empty closures. Explicitly separate copy loops.
        if counted:
            i=body.index('    if(fun_arity ==')
            body=body[:i]+ '    const bool transfer = unique && captures != 0;\n'+body[i:]
        else:
            body=body.replace('const bool unique = fun_obj->header.refcount == 1;',
                'const bool transfer = fun->_base.header.num_fields != 0 && fun_obj->header.refcount == 1;')
        for old,new in [
            ('''        for(int i = 0; i < n; i++) {
            args[i] = fun_free_args->args[i];
            if (!unique) rz_refcount_inc_box(args[i]);
        }''','''        if (transfer) {
            for(int i = 0; i < n; i++) args[i] = fun_free_args->args[i];
        } else {
            for(int i = 0; i < n; i++) rz_refcount_inc_box(args[i] = fun_free_args->args[i]);
        }'''),
            ('''        for(int i = 0; i < n; i++) {
            rz_box_t arg = copy_free_args->args[i] = fun_free_args->args[i];
            if (!unique) rz_refcount_inc_box(arg);
        }''','''        if (transfer) {
            for(int i = 0; i < n; i++) copy_free_args->args[i] = fun_free_args->args[i];
        } else {
            for(int i = 0; i < n; i++) {
                rz_box_t arg = copy_free_args->args[i] = fun_free_args->args[i];
                rz_refcount_inc_box(arg);
            }
        }''')]:
            body=candidate.once(body,old,new)
        assert body.count('if (unique)')==2
        body=body.replace('if (unique)','if (transfer)')
        s=s[:start]+body+s[end:]
    elif design == 'retained':
        # The fallback acquired another reference, and the caller keeps
        # the original reference. Only the first application is known shared.
        if counted:
            body=body.replace('    hist_record(unique,', '    assert(!known_shared || !unique);\n    hist_record(unique,')
            body=body.replace('    if(fun_arity ==','    const bool transfer = !known_shared && unique;\n    if(fun_arity ==',1)
        else:
            body=body.replace('const bool unique = fun_obj->header.refcount == 1;',
                              'const bool transfer = !known_shared && fun_obj->header.refcount == 1;')
        body=body.replace('if (unique)', 'if (transfer)').replace('if (!unique)', 'if (!transfer)')
        s=s[:start]+body+s[end:]
        s=candidate.once(s,'rz_apply1_destination(rz_object_t* fun_obj, rz_box_t arg, rz_destination_t *dest) {',
            'rz_apply1_impl(rz_object_t* fun_obj, rz_box_t arg, rz_destination_t *dest, bool known_shared) {')
        s=candidate.once(s,'rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {\n#endif',
            'rz_apply1_impl(rz_object_t* fun_obj, rz_box_t arg, bool known_shared) {\n#endif')
        old='''#if RZ_HEAP_DESTINATION
static inline rz_box_t rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_destination(fun_obj, arg, NULL);
}
#endif'''
        new='''#if RZ_HEAP_DESTINATION
static inline rz_box_t rz_apply1_destination(rz_object_t* fun_obj, rz_box_t arg, rz_destination_t *dest) {
    return rz_apply1_impl(fun_obj, arg, dest, false);
}
static inline rz_box_t rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_destination(fun_obj, arg, NULL);
}
static inline rz_box_t rz_apply1_known_shared(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_impl(fun_obj, arg, NULL, true);
}
#else
static inline rz_box_t rz_apply1(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_impl(fun_obj, arg, false);
}
static inline rz_box_t rz_apply1_known_shared(rz_object_t* fun_obj, rz_box_t arg) {
    return rz_apply1_impl(fun_obj, arg, true);
}
#endif'''
        s=candidate.once(s,old,new)
        s=candidate.once(s,'return rz_apply1(rz_unbox_ptr(f), a);','return rz_apply1_known_shared(rz_unbox_ptr(f), a);')
        s=candidate.once(s,'rz_box_t p = rz_apply1(rz_unbox_ptr(f), a);','rz_box_t p = rz_apply1_known_shared(rz_unbox_ptr(f), a);')
    else:
        raise ValueError(design)
    p.write_text(s)

def compare(base, other, design):
    a,b=base['counts'],other['counts']
    h=sorted(base['apply_histogram'])
    assert h==sorted(other['apply_histogram'])
    transfer=[(u,s,n,m,c) for u,s,n,m,c in h if u and
              (design in ('blanket','retained') or (design=='captured' and n))]
    uniq=sum(c for u,s,n,m,c in transfer)
    cap=sum(n*c for u,s,n,m,c in transfer)
    ptr=sum(m*c for u,s,n,m,c in transfer)
    for k,expected in [('pointer_inc',ptr),('pointer_dec',ptr+uniq),
                       ('rc_mutations',2*ptr+uniq),('box_inc_calls',cap),('box_dec_calls',cap)]:
        assert a[k]-b[k]==expected,(design,k,a[k],b[k],expected)
    for k in ('malloc_calls','malloc_requested_bytes','free_calls','free_requested_bytes',
              'pap_alloc','pap_free','live_requested_bytes','parent_zero_writes',
              'callback1_hits','callback1_fallbacks','callback2_hits','callback2_fallbacks','ho_forward'):
        assert a[k]==b[k],(design,k,a[k],b[k])
    return dict(rc=a['rc_mutations'],variant_rc=b['rc_mutations'],saved=2*ptr+uniq,
                transferred_shells=uniq,transferred_captures=cap,transferred_ptr=ptr,
                calls=sum(c for u,s,n,m,c in h),unique=sum(c for u,s,n,m,c in h if u),
                unique_empty=sum(c for u,s,n,m,c in h if u and not n),
                unique_nonempty_sat=sum(c for u,s,n,m,c in h if u and n and s),
                unique_nonempty_partial=sum(c for u,s,n,m,c in h if u and n and not s),
                shared_empty=sum(c for u,s,n,m,c in h if not u and not n),
                retained_fallbacks=a['callback1_fallbacks']+a['callback2_fallbacks'],
                callback_hits=a['callback1_hits']+a['callback2_hits'],
                ho_forward=a['ho_forward'],pap_alloc=a['pap_alloc'])

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('archives',type=Path); p.add_argument('work',type=Path); p.add_argument('output',type=Path)
    p.add_argument('--jobs',type=int,default=4)
    a=p.parse_args()
    work=a.work.resolve(); work.mkdir()
    out=a.output.resolve(); assert not out.exists()
    archive=a.archives.resolve()/'966f97f'
    runtime=archive/'src/runtime'; exe=archive/'_build/default/src/bin/main.exe'
    assert candidate.sha(exe)==COMPILER_SHA
    ref=candidate.read(a.archives/'build-reference.json')['references']['966f97f']
    assert ref['commit']==PIN and ref['compiler_sha256']==COMPILER_SHA
    old=candidate.read(AUDIT/'counts.json.gz')
    assert old['pin']==PIN and old['compiler_sha256']==COMPILER_SHA
    env={k:v for k,v in os.environ.items() if not k.startswith(('RIZZO_','RZ_HEAP_'))}
    commands=[]
    def run(argv,cwd=work):
        cmd=list(map(str,argv)); result=subprocess.run(cmd,cwd=cwd,env=env,capture_output=True,timeout=240)
        commands.append(dict(argv=cmd,cwd=str(cwd),returncode=result.returncode,stderr=result.stderr.decode(errors='replace')))
        if result.returncode:
            raise RuntimeError((cmd,result.stderr.decode(errors='replace'),result.stdout.decode(errors='replace')[-4000:]))
        return result.stdout

    manifest=dict(pin=PIN,compiler_sha256=COMPILER_SHA,archive_reference_sha256=candidate.sha(a.archives/'build-reference.json'),
                  prior_count_sha256=candidate.sha(AUDIT/'counts.json.gz'),archive_runtime=candidate.hashes(runtime),
                  stdlib=candidate.hashes(archive/'src/stdlib'),compiler=str(exe),cc=run(['cc','--version']).decode(),
                  inputs={},runtimes={},generated={},binaries={},configs={},commands=commands)
    for f in (HERE/'count.py',HERE/'pure.c',AUDIT/'count.py',EXP/'research-candidate/runner.py',
              EXP/'research-candidate/metrics.h',EXP/'profile-correctness/run.py',
              EXP/'profile-correctness/corpus.h',EXP/'ho-auto-policy/ho-auto.h'):
        manifest['inputs'][str(f)]=candidate.sha(f)
    runtimes={}
    for design in DESIGNS:
        for count in (False,True):
            d=work/f'runtime-{design}-{int(count)}'
            if count: candidate.instrument_runtime(runtime,d)
            else: shutil.copytree(runtime,d)
            modify(d,count,design!='baseline')
            # Require bit-identical reproduction of the prior counted and plain
            # runtime before applying any new transformation.
            old_key=f'/tmp/rizzo-owned-count.RLtZQq/runtime-{int(count)}-{int(design!="baseline")}'
            assert candidate.hashes(d)==old['hashes'][old_key],(design,count)
            if design in ('captured','retained'): narrow(d,count,design)
            manifest['runtimes'][str(d)]=candidate.hashes(d); runtimes[design,count]=d
    drivers=work/'drivers'; candidate.prepare_drivers(drivers,runtime)
    manifest['drivers']=candidate.hashes(drivers)
    shutil.copyfile(EXP/'profile-correctness/corpus.h',work/'corpus.h')
    app,app_inputs=candidate.con.source(); (work/'app.rizz').write_text(app)
    manifest['app_inputs']=app_inputs
    shutil.copyfile(EXP/'destination-higher-order/model.rizz',work/'ho.rizz')
    expected={}
    for name,source in [('capture',AUDIT/'capture'),('pure-structures',EXP/'profile-correctness/fixtures/pure-structures')]:
        shutil.copyfile(str(source)+'.rizz',work/f'{name}.rizz')
        lines=Path(str(source)+'.expected').read_text().splitlines(); assert len(lines)==8
        expected[name]=work/f'expected-{name}'
        expected[name].mkdir()
        (expected[name]/'expected.h').write_text('static const char *expected[] = {\n'+',\n'.join(json.dumps(x) for x in lines)+'\n};\n')
        manifest['inputs'][str(source)+'.expected']=candidate.sha(str(source)+'.expected')

    jobs=[]; models={}
    for config,(_,opts,flags,expected_cfg) in CONFIGS.items():
        manifest['configs'][config]=dict(opts=opts,flags=flags,configuration=expected_cfg)
        for group in CASES:
            if group in expected and config not in ('default','ready-both'): continue
            key=tuple(opts),group
            if key not in models:
                model=work/f'model-{config}-{group}'; model.mkdir(); (model/'counted').mkdir()
                run([exe,*opts,'--overwrite-stdpath',archive/'src/stdlib',work/f'{group}.rizz','-o',model/'model'],archive)
                meta=candidate.generated(model/'model.c',model/'counted/model.c')
                manifest['generated'][str(model)]=dict(meta,source=candidate.sha(work/f'{group}.rizz'),
                    plain=candidate.sha(model/'model.c'),counted=candidate.sha(model/'counted/model.c'))
                models[key]=model
            model=models[key]
            for design in DESIGNS:
                for count in (True,False):
                    binary=work/f'{config}-{group}-{design}-{int(count)}'
                    extra=['-I',work,'-I',expected[group],HERE/'pure.c'] if group in expected else [
                        '-I',candidate.CON,'-I',drivers,drivers/f'{group}-driver.c']
                    cmd=['cc','-O3','-std=gnu11' if group in expected else '-std=c11',*flags,
                        *(['-DDP_PROFILE','-DRZ_HEAP_STATS'] if count else []),
                        '-I',runtimes[design,count],'-I',model/'counted' if count else model,*extra,'-o',binary,'-lm']
                    jobs.append((binary,cmd))
    def build(job):
        binary,cmd=job; run(cmd); return str(binary),candidate.sha(binary)
    with concurrent.futures.ThreadPoolExecutor(max_workers=a.jobs) as pool:
        for i,(binary,sha) in enumerate(pool.map(build,jobs),1):
            manifest['binaries'][binary]=sha
            if i%8==0: print('built',i,'/',len(jobs),flush=True)
    print('ALL BUILDS FINISHED',flush=True)

    rows={}; summary=[]
    for config,(_,opts,flags,expected_cfg) in CONFIGS.items():
        for group,cases in CASES.items():
            if group in expected and config not in ('default','ready-both'): continue
            for case in cases:
                key=f'{config}/{case}'; row=rows[key]={}
                for design in DESIGNS:
                    binary=work/f'{config}-{group}-{design}-1'
                    raw=run([binary,*candidate.CASES[case]] if group not in expected else [binary])
                    if group in expected:
                        semantic,snaps=correctness.split_stdout(raw,True)
                        assert semantic==b'ok\n'; correctness.check_resources(snaps,expected_cfg)
                        result=dict(kind=case,configuration=expected_cfg,**{s['name']:s for s in snaps})
                    else:
                        result=json.loads(raw)
                        # Counted hosts must never take timing samples. Validate
                        # the independent host oracle and teardown here; plain
                        # equivalence is checked before timing is accepted.
                        assert result.get('step_ns',0)==0
                        candidate.validate(result,result,expected_cfg)
                        if design!='baseline': candidate.same(row['baseline'],result)
                    row[design]=result
                    for phase in ('events','teardown'):
                        delta=compare(row['baseline'][phase]['profile'],result[phase]['profile'],design)
                        summary.append(dict(config=config,case=case,phase=phase,design=design,**delta))
                print('counted',key,[(d,compare(row['baseline']['teardown']['profile'],row[d]['teardown']['profile'],d)['saved']) for d in DESIGNS],flush=True)
    # Cross-configuration oracle equivalence.
    for group,cases in CASES.items():
        if group in expected: continue
        for case in cases:
            for config in CONFIGS:
                candidate.same(rows[f'default/{case}']['baseline'],rows[f'{config}/{case}']['baseline'])
    result=dict(manifest=manifest,rows=rows,summary=summary)
    candidate.save(out,result)
    csvfile=out.with_name(out.name.removesuffix('.json.gz')+'.csv')
    with csvfile.open('x') as f:
        w=csv.DictWriter(f,fieldnames=list(summary[0])); w.writeheader(); w.writerows(summary)
    print(f'FINISHED {len(rows)} rows, {len(jobs)} binaries, {len(summary)} summaries',flush=True)

if __name__=='__main__': main()

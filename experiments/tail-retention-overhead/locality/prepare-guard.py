"""Prepare/verify disposable same-binary gate control. No timing."""
import hashlib, json, os, pathlib, shlex, shutil, subprocess, sys
S=pathlib.Path(sys.argv[1]).resolve()
root=pathlib.Path(sys.argv[2]).resolve()
root.mkdir()
sha=lambda p:hashlib.sha256(p.read_bytes()).hexdigest()
manifest_out={}
for mode in ('ready-f1-t1',):
    old=S/mode
    target=root/mode
    shutil.copytree(old,target,ignore=shutil.ignore_patterns('node_modules','dist','*.wasm','*.mjs'))
    p=target/'src/runtime/heap.h'
    s=p.read_text()
    oldcall='    rz_fun *replacement_formula = rz_check_root_tail_replacement(sig, replacement_args);'
    assert s.count(oldcall)==1
    s=s.replace('static rz_fun *rz_tail_replacement_formula(rz_fun *fn);','static rz_fun *rz_tail_replacement_formula(rz_fun *fn);\nstatic volatile int rz_research_tail_gate = 1;',1)
    s=s.replace(oldcall,'''    int gate = rz_research_tail_gate;
    rz_fun *replacement_formula = gate == 0 ? NULL : rz_check_root_tail_replacement(sig, replacement_args);
''')
    p.write_text(s)
    host=target/'web/spreadsheet-host.c'
    host.write_text(host.read_text()+'\n#include <assert.h>\nvoid sheet_research_tail_gate(int gate) { assert(gate >= 0 && gate <= 1); rz_research_tail_gate = gate; }\n')
    # The same native artifact reads gate before setup. The original verification/timing
    # driver otherwise remains intact. This changes the executable; do not equate
    # its code layout to the original t1 artifact.
    manifest=json.loads((S/'native'/mode/'build.json').read_text())
    native_source=pathlib.Path(manifest['commands']['production'][-4])
    assert native_source.name=='native.c',manifest['commands']['production']
    original=native_source.read_text()
    oldline='    CHECK(sheet_start(rows));'
    assert original.count(oldline)==1
    driver=target/'native-gate.c'
    driver.write_text(original.replace(oldline,'    const char *gate = getenv("RZ_RESEARCH_TAIL_GATE");\n    sheet_research_tail_gate(gate ? atoi(gate) : 1);\n'+oldline))
    commands={}
    for kind,cmd in manifest['commands'].items():
        cmd=[str(x).replace(str(old),str(target)) for x in cmd]
        cmd[0]='cc'
        cmd.insert(1,'-DRZ_HEAP_TAIL_REPLACEMENT=1')
        cmd[cmd.index(str(native_source))]=str(driver)
        cmd[cmd.index('-o')+1]=str(target/kind)
        commands[kind]=cmd
        subprocess.run(cmd,check=True)
    wasm_commands=[]
    for line in (S/(mode+'.args')).read_text().splitlines():
        cmd=shlex.split(line)
        i=next(i for i,v in enumerate(cmd) if v.startswith('-sEXPORTED_FUNCTIONS='))
        cmd[i]+=',_sheet_research_tail_gate'
        wasm_commands.append(cmd)
        subprocess.run(cmd,cwd=target,check=True)
    (target/'commands.json').write_text(json.dumps({'native':commands,'wasm':wasm_commands},indent=2))
    native_verification=[]
    for gate in range(2):
        for kind in commands:
            for fixture in sorted((S/'fixtures').glob('*.bin')):
                with fixture.open('rb') as f:
                    result=json.loads(subprocess.check_output([target/kind,'verify'],stdin=f,env={**os.environ,'RZ_RESEARCH_TAIL_GATE':str(gate)}))
                assert result['disposed']
                assert (result['scheduler'],result['flags'])==(4,11)
                native_verification.append({'gate':gate,'kind':kind,'fixture':fixture.name,'fixtureSha256':sha(fixture),'result':result})
    print(mode,'native gate verification passed')

    (target/'native-verification.json').write_text(json.dumps(native_verification,indent=2)+'\n')
    generated=target/'web/src/generated'
    original=S/'ready-f1-t0/web/src/generated'
    manifest_out={'sourceArchive':str(S),'sourceInputs':{str(p.relative_to(target)):sha(p) for p in [target/'src/runtime/heap.h',target/'web/spreadsheet-host.c',target/'web/.build/spreadsheet.c',target/'web/.build/spreadsheet-counted.c',driver,target/'commands.json',target/'native-verification.json']},'native':{k:sha(target/k) for k in commands},'artifacts':{}}
    for label,dir in [('gate',generated),('tail-off',original)]:
        manifest_out['artifacts'][label]={p.name:sha(p) for p in sorted(dir.glob('spreadsheet*.mjs'))+sorted(dir.glob('spreadsheet*.wasm'))}
(root/'manifest.json').write_text(json.dumps(manifest_out,indent=2)+'\n')

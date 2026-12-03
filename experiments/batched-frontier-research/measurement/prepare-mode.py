#!/usr/bin/env python3
"""Create a disposable, verified-artifact-bound mode from the publication inputs.

The original compiler-generated C, native driver and web model stay unchanged.
Only the counted host gains an accessor for the runtime's full existing stat struct.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess

HERE = Path(__file__).resolve().parent
EXPERIMENTS = HERE.parent.parent
PUBLICATION = EXPERIMENTS / 'research-publication/benchmark'
APPROVED = Path('/tmp/rizzo-publication-web.3q6hz3/archive')
def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()

def run(cmd, **kw):
    subprocess.run(cmd, check=True, **kw)

def dump(path, value):
    with path.open('x') as f:
        json.dump(value, f, indent=2)
        f.write('\n')

p = argparse.ArgumentParser()
p.add_argument('scratch', type=Path)
p.add_argument('mode')
p.add_argument('profile', choices=['integrated-dense','integrated-ready'])
p.add_argument('--patch', type=Path)
p.add_argument('--define', action='append', default=[])
a = p.parse_args()
scratch = a.scratch.resolve()
target = scratch / a.mode
base = APPROVED / a.profile
if target.exists():
    raise FileExistsError(target)
if not a.mode.startswith(a.profile + '-'):
    raise ValueError('Mode names must bind the profile and experiment variant')
if a.patch:
    a.patch = a.patch.resolve()
    assert a.patch.is_file()
# Verify source baseline and exact approved compiler before using the archive.
run(['sha256sum', '-c', str(APPROVED / 'compilers.sha256')], cwd=APPROVED)
run(['sha256sum', '-c', str(APPROVED / (a.profile+'.sha256'))], cwd=base/'web')
shutil.copytree(base, target, symlinks=True)
if a.patch:
    run(['patch', '-p1', '--batch', '--forward', '-i', str(a.patch)], cwd=target)
web = target/'web'
native = scratch/'native'/a.mode
native.mkdir(parents=True)
# Create counted-only accessor with all available RZ_HEAP_STATS fields, in exact
# source order. Use pairs of 32-bit words so no counter can saturate or truncate.
heap = (target/'src/runtime/heap.h').read_text()
struct = re.search(r'static struct\s*\{(.*?)\}\s*rz_heap_stats;', heap, re.S).group(1)
fields = []
for declaration in re.findall(r'uint64_t\s+([^;]+);', struct):
    fields.extend(k.strip() for k in declaration.split(','))
assert fields and all(re.fullmatch(r'\w+',k) for k in fields) and len(set(fields)) == len(fields)
extra = []
if a.patch:
    extra = sorted(set(re.findall(r'RZ_HEAP_FRONTIER_COUNT\((\w+)\)', a.patch.read_text())) - {'field'})
all_fields = fields + extra
dump(target/'counter-fields.json', all_fields)
wrapper = web/'frontier-counted-host.c'
prelude = ''
reset = ''
if extra:
    prelude = ('#include <stdint.h>\n#include <string.h>\n'
        'static struct { uint64_t ' + ', '.join(extra) + '; } frontier_stats;\n'
        '#define RZ_HEAP_FRONTIER_COUNT(field) (++frontier_stats.field)\n'
        '#define sheet_start frontier_inner_start\n')
    reset = ('#undef sheet_start\n'
        'int32_t sheet_start(int32_t rows) { memset(&frontier_stats, 0, sizeof(frontier_stats)); return frontier_inner_start(rows); }\n')
references = ['rz_heap_stats.'+x for x in fields] + ['frontier_stats.'+x for x in extra]
fields = all_fields
wrapper.write_text(prelude + '#include "spreadsheet-host.c"\n#ifdef SHEET_INSTRUMENT\n' + reset +
    'uint32_t *sheet_frontier_stats_data(void) {\n'
    f'    static uint32_t data[{2*len(fields)}];\n' +
    ''.join(f'    data[{2*i}] = (uint32_t){f};\n'
            f'    data[{2*i+1}] = (uint32_t)({f} >> 32);\n'
            for i,f in enumerate(references)) + '    return data;\n}\n#endif\n')
driver = native/'counted-driver.c'
source = (PUBLICATION/'native.c').read_text()
assert source.count('    if (verify) {') == 1
source = source.replace('    if (verify) {', '''    if (verify) {
        printf("\\"runtimeStats\\":[");
        print_frontier_stats();''')
assert source.count('            check_cells(trace[i].expected);') == 1
source = source.replace('            check_cells(trace[i].expected);','''            check_cells(trace[i].expected);
            printf(",");
            print_frontier_stats();''')
assert source.count('        for (int32_t i = 0; i < r; ++i) {') == 1
source = source.replace('        for (int32_t i = 0; i < r; ++i) {','''        printf("],\\"verifiedResetRuntimeStats\\":[");
        print_frontier_stats();
        for (int32_t i = 0; i < r; ++i) {''')
assert source.count('            check_cells(reset[i].expected);') == 1
source = source.replace('            check_cells(reset[i].expected);','''            check_cells(reset[i].expected);
            printf(",");
            print_frontier_stats();''')
source = source.replace('        printf("\\"verifiedBatches', '        printf("],");\n        printf("\\"verifiedBatches')
source = source.replace('    dispose_checked();','    dispose_checked();\n    printf(",\\"disposedRuntimeStats\\":");\n    print_frontier_stats();')
printstats = '''static void print_frontier_stats(void) {
    const uint32_t *data = sheet_frontier_stats_data();
    printf("[");
    for (unsigned i = 0; i < FRONTIER_FIELDS; ++i)
        printf("%s%" PRIu64, i ? "," : "", ((uint64_t)data[2*i+1] << 32) | data[2*i]);
    printf("]");
}
'''
source = source.replace('#include "spreadsheet-host.c"', '#include "frontier-counted-host.c"\n#define FRONTIER_FIELDS '+str(len(fields))+'\n'+printstats)
driver.write_text(source)
defs = ['-D'+x for x in a.define]
# Reuse exact commands, compilation flags and already verified generated C from
# accepted publication. Recompile the exact spreadsheet C, not a stand-in.
wasm_commands = {}
lines = (APPROVED/(a.profile+'.args')).read_text().splitlines()
for line in lines:
    cmd = shlex.split(line)
    if not cmd or 'web/spreadsheet-host.c' not in cmd or '-dM' in cmd:
        continue
    kind = 'counted' if '-DSHEET_INSTRUMENT' in cmd else 'production'
    if kind == 'counted':
        cmd[cmd.index('web/spreadsheet-host.c')] = 'web/frontier-counted-host.c'
        cmd = [c+',_sheet_frontier_stats_data' if c.startswith('-sEXPORTED_FUNCTIONS=') else c for c in cmd]
    cmd[1:1] = defs
    run(cmd, cwd=target)
    wasm_commands[kind] = cmd
assert set(wasm_commands) == {'production','counted'}
# Record the exact original production identity for the unmodified controls.
if not a.patch and not a.define:
    for suffix in ['mjs','wasm']:
        assert sha(web/'src/generated'/f'spreadsheet.{suffix}') == sha(base/'web/src/generated'/f'spreadsheet.{suffix}')
# Build actual frontend with the selected module. Non-spreadsheet pages keep the
# original approved artifacts; they are not used by this experiment.
run([str(web/'node_modules/.bin/vite'),'build'], cwd=web)
native_base = json.loads((APPROVED/'native'/a.profile/'build.json').read_text())
native_commands = {}
for kind, original in native_base['commands'].items():
    cmd = [c.replace(str(base), str(target)).replace(str(APPROVED/'native'/a.profile), str(native)) for c in original]
    cmd[1:1] = defs
    if kind == 'counted':
        cmd[cmd.index(str(PUBLICATION/'native.c'))] = str(driver)
    run(cmd)
    native_commands[kind] = cmd
build = dict(native_base)
build.update(source=str(target), inputs={str(p.relative_to(target)):sha(p) for p in
    [web/'spreadsheet-host.c',web/'frontier-counted-host.c',web/'.build/spreadsheet.c',web/'.build/spreadsheet-counted.c', *sorted((target/'src/runtime').glob('*.h'))]},
    commands=native_commands, binaries={kind:sha(native/kind) for kind in native_commands}, countedDriverSha256=sha(driver),
    counterFields=fields, profile=a.profile, defines=defs, patchSha256=sha(a.patch) if a.patch else None)
dump(native/'build.json',build)
dump(target/'build.json',dict(profile=a.profile, originalArchive=str(base), commands=wasm_commands,
    defines=defs, patchSha256=sha(a.patch) if a.patch else None, compilerSha256=sha(APPROVED/'integrated-ready/_build/default/src/bin/main.exe'),
    generatedC={f:sha(web/'.build'/f) for f in ['spreadsheet.c','spreadsheet-counted.c']}, hostWrapperSha256=sha(wrapper),
    counterFields=fields, nativeBuild=sha(native/'build.json')))
with (scratch/(a.mode+'.sha256')).open('x') as f:
    for directory in ['.build','src/generated','dist']:
        for path in sorted((web/directory).rglob('*')):
            if path.is_file():
                f.write(f'{sha(path)}  {path.relative_to(web)}\n')
print('Prepared',a.mode)

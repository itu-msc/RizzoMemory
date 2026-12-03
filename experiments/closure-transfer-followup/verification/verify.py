#!/usr/bin/env python3
"""Verify the exact matrix runtime variants with ordinary generated fixtures."""
import argparse
from collections import Counter
import concurrent.futures
import gzip
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / 'matrix'))
import count as matrix
from reference import validate_reference

candidate = matrix.candidate
correctness = matrix.correctness
EXP = matrix.EXP
FIXTURES = EXP / 'profile-correctness/fixtures'
PROFILES = ('default', 'ready-both')
CASES = ('capture', 'pure-structures', 'pure-string', 'reactive-history',
         'reactive-switch', 'output_ho', 'ho-controls')
SAN_ENV = {'ASAN_OPTIONS': 'detect_leaks=1:halt_on_error=1',
           'UBSAN_OPTIONS': 'halt_on_error=1:print_stacktrace=1'}
# Byte sizes legitimately differ on native and wasm32. Compare all other counters.
LOGICAL = ('rc_mutations', 'pointer_inc', 'pointer_dec', 'box_inc_calls',
           'box_dec_calls', 'parent_zero_writes', 'direct_shared_dec', 'pap_inc',
           'pap_dec', 'pap_alloc', 'pap_free', 'advances', 'callback1_hits',
           'callback1_fallbacks', 'callback2_hits', 'callback2_fallbacks',
           'ho_forward', 'malloc_calls', 'free_calls', 'realloc_calls')
DEST = ('destination_attempts', 'destination_hits')


def hist(profile):
    return Counter({tuple(row[:4]): row[4] for row in profile['apply_histogram']})


def same_profile(actual, expected, repeats=1, setup=None, byte_counts=False):
    a, b = actual['counts'], expected['counts']
    keys = LOGICAL if not byte_counts else tuple(k for k in a if k != 'peak_requested_bytes')
    for k in keys:
        origin = setup['counts'][k] if setup else 0
        assert origin + (a[k] - origin) * repeats == b[k], (k, a[k], b[k], repeats)
    assert Counter({k: n * repeats for k, n in hist(actual).items()}) == hist(expected)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('archives', type=Path)
    p.add_argument('work', type=Path)
    p.add_argument('output', type=Path)
    p.add_argument('--jobs', type=int, default=4)
    args = p.parse_args()
    archives, work, output = (x.resolve() for x in (args.archives, args.work, args.output))
    assert not output.exists()
    work.mkdir()
    env = {k: v for k, v in os.environ.items() if not k.startswith(('RIZZO_', 'RZ_HEAP_'))}
    records = dict(status='running', work=str(work), commands=[], inputs={}, reference={},
                   runtimes={}, generated={}, drivers={}, binaries={}, rows={}, comparisons={})
    def run(argv, cwd=work, overrides=None):
        cmd = list(map(str, argv))
        rec = dict(argv=cmd, cwd=str(cwd), environment_overrides=overrides or {})
        records['commands'].append(rec)
        proc = subprocess.run(cmd, cwd=cwd, env=env | (overrides or {}),
                              capture_output=True, timeout=240)
        rec.update(returncode=proc.returncode, stdout=proc.stdout.decode(errors='replace'),
                   stderr=proc.stderr.decode(errors='replace'))
        if proc.returncode:
            raise RuntimeError((cmd, proc.returncode, rec['stderr'], rec['stdout'][-1000:]))
        return proc.stdout

    try:
        archive = archives / '966f97f'
        runtime = archive / 'src/runtime'
        exe = archive / '_build/default/src/bin/main.exe'
        records['reference'] = validate_reference(archives, candidate.read(archives / 'build-reference.json'), '966f97f')
        assert records['reference']['compiler_sha256'] == matrix.COMPILER_SHA
        assert records['reference']['commit'] == matrix.PIN
        evidence = matrix.HERE / 'counts.json.gz'
        counted = candidate.read(evidence)
        old = candidate.read(matrix.AUDIT / 'counts.json.gz')
        assert old['pin'] == matrix.PIN and old['compiler_sha256'] == matrix.COMPILER_SHA
        assert counted['manifest']['pin'] == matrix.PIN and counted['manifest']['compiler_sha256'] == matrix.COMPILER_SHA
        for f in (Path(__file__), matrix.HERE / 'count.py', evidence,
                  matrix.AUDIT / 'count.py', matrix.AUDIT / 'counts.json.gz',
                  EXP / 'profile-correctness/corpus.h', EXP / 'profile-correctness/reference.py',
                  EXP / 'profile-correctness/run.py', EXP / 'research-candidate/runner.py',
                  EXP / 'research-candidate/metrics.h', EXP / 'ho-auto-policy/ho-auto.h',
                  archives / 'build-reference.json'):
            records['inputs'][str(f)] = candidate.sha(f)
        native = shlex.split(os.getenv('CC', 'cc'))
        wasm = shlex.split(os.getenv('EMCC', 'emcc'))
        for cmd in (native, wasm, ['node']):
            run([*cmd, '--version'])

        runtimes = {}
        for design in matrix.DESIGNS:
            for instr in (False, True):
                name = f'runtime-{design}-{int(instr)}'
                path = work / name
                if instr:
                    candidate.instrument_runtime(runtime, path)
                else:
                    shutil.copytree(runtime, path)
                matrix.modify(path, instr, design != 'baseline')
                old_key = f'/tmp/rizzo-owned-count.RLtZQq/runtime-{int(instr)}-{int(design != "baseline")}'
                assert candidate.hashes(path) == old['hashes'][old_key]
                if design in ('captured', 'retained'):
                    matrix.narrow(path, instr, design)
                expected, = [v for k, v in counted['manifest']['runtimes'].items() if Path(k).name == name]
                assert candidate.hashes(path) == expected, name
                records['runtimes'][name] = expected
                runtimes[design, instr] = path

        drivers = work / 'drivers'
        candidate.prepare_drivers(drivers, runtime)
        assert candidate.hashes(drivers) == counted['manifest']['drivers']
        records['drivers'] = candidate.hashes(drivers)
        shutil.copyfile(EXP / 'profile-correctness/corpus.h', work / 'corpus.h')
        sources = {}
        for case in CASES:
            stem = matrix.AUDIT / 'capture' if case == 'capture' else FIXTURES / case
            if case == 'ho-controls':
                sources[case] = (EXP / 'destination-higher-order/model.rizz', drivers / 'ho-driver.c', None)
            else:
                sources[case] = tuple(Path(str(stem) + ext) for ext in ('.rizz', '.c', '.expected'))
            for f in sources[case]:
                if f:
                    records['inputs'][str(f)] = candidate.sha(f)

        # Independent expected digest for the existing control driver.
        # The host checks each signal value and updated bit before mixing it.
        digest = 14695981039346656037
        for value in (0, 0, 0, 42, 1, 42, 0, 42, 2, 1, 0, 42):
            digest = ((digest ^ value) * 1099511628211) % (1 << 64)
        expected_digest = f'{digest:016x}'
        jobs = []
        for profile in PROFILES:
            _, opts, flags, config = matrix.CONFIGS[profile]
            for case in CASES:
                source, host, expected = sources[case]
                model = work / f'model-{profile}-{case}'
                model.mkdir()
                (model / 'counted').mkdir()
                run([exe, *opts, '--overwrite-stdpath', archive / 'src/stdlib',
                     source, '-o', model / 'model'], archive)
                meta = candidate.generated(model / 'model.c', model / 'counted/model.c')
                records['generated'][model.name] = dict(meta, plain=candidate.sha(model / 'model.c'),
                                                  counted=candidate.sha(model / 'counted/model.c'))
                if case in ('capture', 'pure-structures', 'ho-controls'):
                    group = 'ho' if case == 'ho-controls' else case
                    expected_model, = [v for k, v in counted['manifest']['generated'].items()
                                       if Path(k).name == f'model-{profile}-{group}']
                    assert records['generated'][model.name]['plain'] == expected_model['plain']
                    assert records['generated'][model.name]['counted'] == expected_model['counted']
                for design in matrix.DESIGNS:
                    for target in ('sanitize', 'wasm'):
                        for instr in (False, True):
                            name = f'{profile}-{case}-{design}-{target}-{int(instr)}'
                            binary = work / (name + ('.cjs' if target == 'wasm' else ''))
                            mode = ['-O0', '-g', '-fno-omit-frame-pointer',
                                    '-fsanitize=address,undefined', '-fno-sanitize-recover=all',
                                    '-no-pie'] if target == 'sanitize' else [
                                        '-O1', '-sENVIRONMENT=node', '-sEXIT_RUNTIME=1',
                                        '-sALLOW_MEMORY_GROWTH=1']
                            cmd = [*(native if target == 'sanitize' else wasm), '-std=gnu11', *mode,
                                   *flags, *(['-DDP_PROFILE', '-DRZ_HEAP_STATS'] if instr else []),
                                   '-I', runtimes[design, instr], '-I', model / 'counted' if instr else model,
                                   '-I', work, host, '-o', binary, '-lm']
                            jobs.append((profile, case, design, target, instr, binary, cmd, config, expected))

        def execute(job):
            profile, case, design, target, instr, binary, cmd, config, expected = job
            run(cmd)
            records['binaries'][binary.name] = candidate.sha(binary)
            if target == 'wasm':
                records['binaries'][binary.with_suffix('.wasm').name] = candidate.sha(binary.with_suffix('.wasm'))
            raw = run([*(['node'] if target == 'wasm' else []), binary,
                       *(['controls'] if case == 'ho-controls' else [])],
                      overrides=SAN_ENV if target == 'sanitize' else None)
            if case == 'ho-controls':
                result = json.loads(raw)
                assert result['digest'] == expected_digest and result['kind'] == 'controls'
                assert result['configuration'] == config
                assert [result[k]['signals'] for k in ('setup','events','teardown')] == [2,2,0]
                if instr:
                    candidate.validate(result, result, config)
                snaps = {k: result[k] for k in ('setup','events','teardown')} if instr else {}
                semantic = result['digest']
            else:
                semantic, resources = correctness.split_stdout(raw, instr)
                assert semantic == expected.read_bytes(), (case, profile, design, target, instr)
                if instr:
                    correctness.check_resources(resources, config)
                snaps = {s['name']: s for s in resources}
                semantic = semantic.decode()
            key = '/'.join((profile, case, design, target, str(int(instr))))
            records['rows'][key] = dict(status='pass', semantic_stdout=semantic, snapshots=snaps)
            return key

        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
            for i, key in enumerate(pool.map(execute, jobs), 1):
                print(f'{i}/{len(jobs)} PASS {key}', flush=True)
        print('ALL BUILDS AND EXECUTIONS FINISHED', flush=True)

        for profile in PROFILES:
            for case in CASES:
                for target in ('sanitize', 'wasm'):
                    base = records['rows'][f'{profile}/{case}/baseline/{target}/1']['snapshots']
                    for design in matrix.DESIGNS:
                        key = f'{profile}/{case}/{design}/{target}/1'
                        row = records['rows'][key]['snapshots']
                        summary = {}
                        assert row.keys() == base.keys()
                        for phase in row:
                            x, y = base[phase], row[phase]
                            summary[phase] = matrix.compare(x['profile'], y['profile'], design)
                            for k in ('signals', 'live_edges', 'live_wait_heads', 'edge_links', 'edge_unlinks', *DEST):
                                assert x.get(k) == y.get(k), (key, phase, k)
                            if target == 'wasm':
                                native_snap = records['rows'][f'{profile}/{case}/{design}/sanitize/1']['snapshots'][phase]
                                same_profile(y['profile'], native_snap['profile'])
                                for k in DEST:
                                    assert y.get(k) == native_snap.get(k)
                            if case in ('capture','pure-structures','ho-controls'):
                                ref = counted['rows'][f'{profile}/{case}'][design]
                                repeat = 1 if case == 'ho-controls' or phase == 'setup' else 4096
                                # The pure hosts repeat only calls; setup/teardown global registrations
                                # have constant counters. Compare phase deltas relative to their setup
                                # or post-release snapshot for the lifetime phase.
                                if phase in ('events','teardown','released'):
                                    if repeat == 4096:
                                        a = row['setup']['profile']
                                        b = ref['setup']['profile']
                                        assert not hist(a) and not hist(b)
                                        for k in LOGICAL:
                                            local = y['profile']['counts'][k]
                                            local_setup = a['counts'][k]
                                            ref_setup = b['counts'][k]
                                            if phase in ('released','teardown'):
                                                tail_local = local - row['events']['profile']['counts'][k]
                                                tail_ref = ref[phase]['profile']['counts'][k] - ref['events']['profile']['counts'][k]
                                                assert tail_local == tail_ref, (key, phase, k, tail_local, tail_ref)
                                                local -= tail_local
                                                expected_count = ref['events']['profile']['counts'][k]
                                            else:
                                                expected_count = ref[phase]['profile']['counts'][k]
                                            assert ref_setup + (local-local_setup)*repeat == expected_count, (key,phase,k)
                                        assert Counter({k:n*repeat for k,n in hist(y['profile']).items()}) == hist(ref[phase]['profile'])
                                    else:
                                        same_profile(y['profile'], ref[phase]['profile'], byte_counts=target=='sanitize')
                                for k in DEST:
                                    assert y.get(k) == ref[phase].get(k), (key,phase,k)
                        records['comparisons'][key] = summary
        for target in ('sanitize', 'wasm'):
            r = records['comparisons'][f'ready-both/pure-structures/retained/{target}/1']['teardown']
            assert r['retained_fallbacks'] > 0
            for profile in PROFILES:
                a = records['comparisons'][f'{profile}/ho-controls/blanket/{target}/1']['teardown']
                b = records['comparisons'][f'{profile}/ho-controls/captured/{target}/1']['teardown']
                assert a['unique_empty'] == 1 and a['saved'] - b['saved'] == 1
                assert a['unique_nonempty_sat'] > 0
                q = records['comparisons'][f'{profile}/capture/blanket/{target}/1']['teardown']
                assert q['unique_nonempty_partial'] and q['unique_nonempty_sat']
            snapshots = [records['rows'][f'ready-both/{c}/retained/{target}/1']['snapshots']['events'] for c in CASES]
            assert any(s.get('destination_hits',0) > 0 for s in snapshots)
            assert any(s.get('destination_attempts',0) > s.get('destination_hits',0) for s in snapshots)
        records['status'] = 'pass'
    except BaseException as exc:
        records['status'] = 'failed'
        records['failure'] = repr(exc)
        raise
    finally:
        candidate.save(output, records)
    print(f'PASS {len(records["rows"])} executions and {len(records["comparisons"])} counted comparisons')

if __name__ == '__main__':
    main()

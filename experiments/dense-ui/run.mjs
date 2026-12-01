import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { parseArgs } from 'node:util';

const root = fileURLToPath(new URL('../../', import.meta.url));
const experiment = 'experiments/dense-ui';
const columns = ['mode', 'scenario', 'width', 'iterations', 'steps', 'elapsed_ns', 'leaf_updates',
    'live_initial', 'live_max_boundary', 'live_post_teardown', 'alloc_calls', 'free_calls'];

function integer(value, name, min, max) {
    const number = Number(value);
    if (!/^\d+$/.test(value) || !Number.isInteger(number) || number < min || number > max) {
        throw new Error(`${name} must be an integer in [${min}, ${max}]`);
    }
    return number;
}

function run(command, args, onStderr = stderr => process.stderr.write(stderr)) {
    const result = spawnSync(command, args, { cwd: root, encoding: 'utf8' });
    if (result.error) throw result.error;
    if (result.status !== 0) {
        if (result.stderr) process.stderr.write(result.stderr);
        if (result.stdout) process.stderr.write(result.stdout);
        throw new Error(`${command} ${args.join(' ')} exited with ${result.signal ?? result.status}`);
    }
    if (result.stderr) onStderr(result.stderr);
    return result.stdout.trim();
}

function printProfile(binary, workload, histogram, allocCalls) {
    const sites = histogram === '' ? [] : histogram.trimEnd().split('\n').map(line => {
        const [count, ...frames] = line.split('\t');
        if (!/^[1-9]\d*$/.test(count) || frames.length === 0 ||
            frames.some(frame => !/^0x[0-9a-f]+$/.test(frame))) {
            throw new Error(`Unexpected allocation profile row: ${line}`);
        }
        return { count: BigInt(count), frames };
    });
    const total = sites.reduce((sum, { count }) => sum + count, 0n);
    if (total !== BigInt(allocCalls)) {
        throw new Error(`Allocation profile recorded ${total} of ${allocCalls} calls`);
    }

    const { scenario, width, iterations } = workload;
    console.error(`profile ${scenario} width=${width} iterations=${iterations} alloc_calls=${total}`);
    if (sites.length === 0) return;

    const addresses = [...new Set(sites.flatMap(({ frames }) => frames))];
    const symbols = run('addr2line', ['-f', '-s', '-e', binary, ...addresses]).split('\n');
    if (symbols.length !== 2 * addresses.length) throw new Error('Unexpected addr2line output');
    const framesByAddress = new Map(addresses.map((address, i) => [address,
        `${symbols[2 * i]} (${symbols[2 * i + 1]})`]));

    sites.sort((a, b) => Number(b.count - a.count));
    for (const { count, frames } of sites) {
        const stack = frames.map(address => framesByAddress.get(address));
        console.error(`  ${count}\t${stack.join(' <- ')}`);
    }
}

function measure(binary, mode, workload, repeat, profile = false) {
    const { scenario, width, iterations } = workload;
    let histogram = '';
    const row = run(binary, [mode, scenario, String(width), String(iterations)],
        profile ? stderr => { histogram = stderr; } : undefined);
    const fields = row.split(',');
    const steps = iterations * (scenario === 'churn' ? 3 : 1);
    const prefix = [mode, scenario, width, iterations, steps].join(',');
    const [elapsed, ...counters] = fields.slice(5);
    const validMetrics = mode === 'time'
        ? /^\d+$/.test(elapsed) && counters.every(field => field === '')
        : elapsed === '' && counters.every(field => /^\d+$/.test(field));
    if (fields.length !== columns.length || fields.slice(0, 5).join(',') !== prefix || !validMetrics) {
        throw new Error(`Unexpected driver output: ${row}`);
    }
    if (profile) printProfile(binary, workload, histogram, fields[columns.indexOf('alloc_calls')]);
    console.log(`${repeat},${row}`);
    return Number(elapsed) / steps;
}

function summarize(workload) {
    const times = workload.times.sort((a, b) => a - b);
    const mid = Math.floor(times.length / 2);
    const median = (times[mid] + times[Math.floor((times.length - 1) / 2)]) / 2;
    console.error(`${workload.scenario} width=${workload.width} ${median.toFixed(1)} ns/step median [${times[0].toFixed(1)}, ${times.at(-1).toFixed(1)}]`);
}

function main() {
    const { values } = parseArgs({
        options: {
            widths: { type: 'string' },
            iterations: { type: 'string' },
            repeats: { type: 'string', default: '7' },
            'c-opt': { type: 'string', default: '2' },
            'fixed-fanout': { type: 'boolean' },
            profile: { type: 'boolean' },
            help: { type: 'boolean' },
        },
    });
    if (values.help) {
        console.log('Usage: node experiments/dense-ui/run.mjs [--widths 32,256,1024] [--iterations 2000] [--repeats 7] [--c-opt 2] [--fixed-fanout] [--profile]');
        console.log('Use --repeats 0 for correctness checks only. GCC optimization levels 0 and 2 are supported.');
        console.log('Use --fixed-fanout to keep each fanout leaf\'s synchronizer across steps.');
        console.log('Use --profile to print allocation stacks to stderr and skip timing. Its default widths are 1,32 and its default iteration count is 20.');
        return;
    }

    const widthList = values.widths ?? (values.profile ? '1,32' : '32,256,1024');
    const widths = widthList.split(',').map(value => integer(value, 'width', 1, 4096));
    if (new Set(widths).size !== widths.length) throw new Error('Widths must be distinct');
    const iterations = integer(values.iterations ?? (values.profile ? '20' : '2000'), 'iterations', 1, 100000000);
    const repeats = integer(values.repeats, 'repeats', 0, 100);
    if (!['0', '2'].includes(values['c-opt'])) throw new Error('The C optimization level must be 0 or 2');

    const workloads = [
        { scenario: 'empty', width: 0, iterations: Math.max(iterations, 100000), times: [] },
        ...widths.flatMap(width => ['idle', 'dense', 'churn'].map(
            scenario => ({ scenario, width, iterations, times: [] }),
        )),
    ];

    const temp = mkdtempSync(join(tmpdir(), 'rizzo-dense-ui-'));
    try {
        const compiled = join(temp, 'workloads.bin');
        run('npm', ['run', '--silent', 'exec', '--', '-o', compiled, `${experiment}/workloads.rizz`]);
        run(compiled, []);

        const check = join(temp, 'check');
        const timed = join(temp, 'time');
        const gccArgs = ['-std=gnu11', `-O${values['c-opt']}`, '-I', 'src/runtime', '-I', temp,
            `${experiment}/driver.c`, '-lm'];
        if (values['fixed-fanout']) gccArgs.push('-DBENCH_FIXED_FANOUT');
        const profileArgs = values.profile ? [
            '-DBENCH_PROFILE', '-g', '-fno-pie', '-no-pie',
            // Preserve caller frames and keep distinct source sites from sharing one address.
            '-fno-inline', '-fno-optimize-sibling-calls', '-fno-crossjumping', '-fno-tree-tail-merge', '-fno-ipa-icf',
        ] : [];
        run('gcc', [...gccArgs, '-DBENCH_COUNTS', ...profileArgs, '-o', check]);
        console.log(`repeat,${columns.join(',')}`);
        for (const workload of workloads) measure(check, 'check', workload, 0, values.profile);

        if (values.profile || repeats === 0) return;
        run('gcc', [...gccArgs, '-o', timed]);
        for (let repeat = 1; repeat <= repeats; repeat++) {
            // Rotate the order so one workload does not always run first.
            const start = (repeat - 1) % workloads.length;
            for (const workload of [...workloads.slice(start), ...workloads.slice(0, start)]) {
                workload.times.push(measure(timed, 'time', workload, repeat));
            }
        }
        for (const workload of workloads) summarize(workload);
    } finally {
        rmSync(temp, { recursive: true, force: true });
    }
}

try {
    main();
} catch (error) {
    console.error(error.message);
    process.exitCode = 1;
}

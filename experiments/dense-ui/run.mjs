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

function run(command, args) {
    const result = spawnSync(command, args, { cwd: root, encoding: 'utf8' });
    if (result.error) throw result.error;
    if (result.stderr) process.stderr.write(result.stderr);
    if (result.status !== 0) {
        if (result.stdout) process.stderr.write(result.stdout);
        throw new Error(`${command} ${args.join(' ')} exited with ${result.signal ?? result.status}`);
    }
    return result.stdout.trim();
}

function measure(binary, mode, workload, repeat) {
    const { scenario, width, iterations } = workload;
    const row = run(binary, [mode, scenario, String(width), String(iterations)]);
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
            widths: { type: 'string', default: '32,256,1024' },
            iterations: { type: 'string', default: '2000' },
            repeats: { type: 'string', default: '7' },
            'c-opt': { type: 'string', default: '2' },
            help: { type: 'boolean' },
        },
    });
    if (values.help) {
        console.log('Usage: node experiments/dense-ui/run.mjs [--widths 32,256,1024] [--iterations 2000] [--repeats 7] [--c-opt 2]');
        console.log('Use --repeats 0 for correctness checks only. GCC optimization levels 0 and 2 are supported.');
        return;
    }

    const widths = values.widths.split(',').map(value => integer(value, 'width', 1, 4096));
    if (new Set(widths).size !== widths.length) throw new Error('Widths must be distinct');
    const iterations = integer(values.iterations, 'iterations', 1, 100000000);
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
        run('gcc', [...gccArgs, '-DBENCH_COUNTS', '-o', check]);
        console.log(`repeat,${columns.join(',')}`);
        for (const workload of workloads) measure(check, 'check', workload, 0);

        if (repeats === 0) return;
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

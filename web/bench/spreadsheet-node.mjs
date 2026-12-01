import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { availableParallelism, cpus, release, totalmem } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import { loadNodeWasm } from "../tests/spreadsheet-core.mjs";
import { createWorkbook } from "../src/spreadsheet/store.js";
import {
  createOracle, makeTrace, MAX_BATCH, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, WIDTH,
} from "../src/spreadsheet/workbook.js";

const self = fileURLToPath(import.meta.url);
const tests = fileURLToPath(new URL("../tests/spreadsheet-core.mjs", import.meta.url));
const schedulerModes = { scan: 0, candidate: 1, auto: 2 };
const schedulerBuilds = ["base", ...Object.keys(schedulerModes)];
const schedulerStats = [
  "edgeLinks", "edgeUnlinks", "enqueues", "scanFallbacks", "relabels", "schedulerLiveEdges", "schedulerIndexBytes",
];
const visibleRows = 12;
const preconditionReplays = 3;

function buildTrace(rows, scenario) {
  return makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
}

function resetBatches(rows, trace) {
  const initial = createOracle(rows).collect(0, rows);
  const edited = new Map();
  for (const batch of trace) {
    for (const [kind, row, value] of batch) {
      edited.set(kind * rows + row, [kind, row, value]);
    }
  }
  const edits = [];
  for (const [kind, row, final] of edited.values()) {
    // Both row input columns are visible; the other sources all start at zero.
    const value = kind < 2 ? initial[row * WIDTH + kind] : 0;
    if (final !== value) edits.push([kind, row, value]);
  }
  const batches = [];
  for (let start = 0; start < edits.length; start += MAX_BATCH) {
    batches.push(edits.slice(start, start + MAX_BATCH));
  }
  return batches;
}

async function loadEngine(name, instrument = false, wasmDirectory) {
  if (name === "js") {
    const { createJsEngine } = await import("../src/spreadsheet/js-engine.js");
    return rows => createJsEngine(rows, { instrument });
  }
  const { createWasmEngine } = await import("../src/spreadsheet/wasm-engine.js");
  const module = await loadNodeWasm(instrument, wasmDirectory);
  return rows => {
    const engine = createWasmEngine(module, rows);
    if (instrument && wasmDirectory !== undefined) {
      const readStats = engine.stats;
      engine.stats = () => {
        const stats = { ...readStats(), wasmLinearMemoryBytes: module.HEAP32.buffer.byteLength };
        if (module._sheet_scheduler_stats_data) {
          const offset = module._sheet_scheduler_stats_data() >>> 2;
          for (const [index, name] of schedulerStats.entries()) stats[name] = module.HEAP32[offset + index];
        }
        return stats;
      };
    }
    return engine;
  };
}

function setup(createEngine, rows) {
  const engine = createEngine(rows);
  const app = createWorkbook(engine, rows, { start: 0, count: visibleRows });
  app.subscribe(() => {});
  return { app, engine };
}

function replay(app, trace) {
  for (const batch of trace) app.apply(batch);
}

function measureReplay(app, trace) {
  const sample = { core: 0, bridge: 0, total: 0 };
  for (const batch of trace) {
    const { core, bridge, total } = app.measure(batch);
    sample.core += core;
    sample.bridge += bridge;
    sample.total += total;
  }
  return sample;
}

async function runColdSample(engine, rows, scenario, wasmDirectory) {
  const batch = buildTrace(rows, scenario)[0];
  const started = performance.now();
  const createEngine = await loadEngine(engine, false, wasmDirectory);
  const loaded = performance.now();
  const { app } = setup(createEngine, rows);
  const setupDone = performance.now();
  try {
    const first = app.measure(batch);
    return {
      load: loaded - started,
      setup: setupDone - loaded,
      firstCore: first.core,
      firstBridge: first.bridge,
      firstTotal: first.total,
      throughFirst: setupDone - started + first.total,
    };
  } finally {
    app.dispose();
  }
}

function runNode(...args) {
  const result = spawnSync(process.execPath, args, { encoding: "utf8" });
  if (result.error) throw result.error;
  if (result.status !== 0) {
    throw new Error(`Node subprocess exited with ${result.signal ?? result.status}\n${result.stderr}${result.stdout}`);
  }
  return result.stdout.trim();
}

function summarize(samples) {
  return Object.fromEntries(Object.keys(samples[0]).map(key => {
    const sorted = samples.map(sample => sample[key]).sort((a, b) => a - b);
    const mid = Math.floor(sorted.length / 2);
    return [key, {
      median: sorted.length % 2 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2,
      p95: sorted[Math.ceil(sorted.length * 0.95) - 1],
    }];
  }));
}

function measureCase(rows, scenario, caseIndex, create, directories, warmSamples, coldSamples) {
  const engines = Object.keys(create);
  const trace = buildTrace(rows, scenario);
  const reset = resetBatches(rows, trace);
  const results = Object.fromEntries(engines.map(name => [name, { cold: [], warm: [] }]));

  function order(index) {
    const first = index % engines.length;
    return [...engines.slice(first), ...engines.slice(0, first)];
  }

  for (let sample = 0; sample < coldSamples; sample++) {
    for (const name of order(caseIndex + sample)) {
      const args = [self, "--cold-case", name, String(rows), scenario];
      if (directories[name] !== undefined) args.push(directories[name]);
      results[name].cold.push(JSON.parse(runNode(...args)));
    }
  }

  const workbooks = {};
  try {
    for (const name of order(caseIndex)) {
      workbooks[name] = setup(create[name], rows).app;
    }
    for (let pass = 0; pass < preconditionReplays; pass++) {
      for (const name of order(caseIndex + pass)) {
        replay(workbooks[name], trace);
        replay(workbooks[name], reset);
      }
    }
    for (let sample = 0; sample < warmSamples; sample++) {
      const sampleOrder = order(caseIndex + preconditionReplays + sample);
      for (const name of sampleOrder) {
        results[name].warm.push(measureReplay(workbooks[name], trace));
      }
      if (sample < warmSamples - 1) {
        for (const name of sampleOrder) replay(workbooks[name], reset);
      }
    }
  } finally {
    for (const app of Object.values(workbooks)) app.dispose();
  }

  return {
    rows,
    scenario,
    batchesPerReplay: trace.length,
    actionsPerReplay: trace.reduce((count, batch) => count + batch.length, 0),
    firstBatchActions: trace[0].length,
    resetActions: reset.reduce((count, batch) => count + batch.length, 0),
    engines: Object.fromEntries(engines.map(name => [name, Object.fromEntries(
      Object.entries(results[name]).map(([phase, samples]) => [phase, { samples, summary: summarize(samples) }]),
    )])),
  };
}

function collectCounters(createEngine, rows, trace) {
  const reset = resetBatches(rows, trace);
  const { app, engine } = setup(createEngine, rows);
  const initial = engine.stats();
  let first;
  let before;
  let after;
  try {
    app.apply(trace[0]);
    first = engine.stats();
    replay(app, trace.slice(1));
    replay(app, reset);
    for (let pass = 1; pass < preconditionReplays; pass++) {
      replay(app, trace);
      replay(app, reset);
    }
    before = engine.stats();
    replay(app, trace);
    after = engine.stats();
  } finally {
    app.dispose();
  }
  const delta = (start, end) => Object.fromEntries(
    Object.keys(end).filter(key => ![
      "liveNodes", "attachments", "liveEdges", "wasmLinearMemoryBytes", "schedulerLiveEdges", "schedulerIndexBytes",
    ].includes(key))
      .map(key => [key, end[key] - start[key]]),
  );
  return {
    initial,
    first,
    firstDelta: delta(initial, first),
    beforeReplay: before,
    afterReplay: after,
    replayDelta: delta(before, after),
    disposed: engine.stats(),
  };
}

function sampleCount(value, fallback, min, flag) {
  const count = value === undefined ? fallback : Number(value);
  if (!Number.isSafeInteger(count) || count < min) throw new RangeError(`${flag} requires an integer >= ${min}`);
  return count;
}

async function main() {
  const { values } = parseArgs({ options: {
    output: { type: "string" },
    "warm-samples": { type: "string" },
    "cold-samples": { type: "string" },
    "scan-dir": { type: "string" },
    "candidate-dir": { type: "string" },
    "auto-dir": { type: "string" },
    "base-dir": { type: "string" },
  } });
  const scheduler = schedulerBuilds.some(name => values[`${name}-dir`] !== undefined);
  if (scheduler && (!values["scan-dir"] || !values["candidate-dir"])) {
    throw new Error("Comparing schedulers requires both --scan-dir and --candidate-dir");
  }
  const directories = Object.fromEntries(schedulerBuilds
    .filter(name => values[`${name}-dir`] !== undefined)
    .map(name => [name, resolve(values[`${name}-dir`])]));
  const engines = scheduler ? Object.keys(directories) : ["js", "wasm"];
  const warmSamples = sampleCount(values["warm-samples"], 21, 21, "--warm-samples");
  const coldSamples = sampleCount(values["cold-samples"], 7, 1, "--cold-samples");
  const startedAt = new Date().toISOString();
  const verify = options => runNode(tests, JSON.stringify({
    traceSeed: REPLAY_SEED, traceBatches: REPLAY_BATCH_COUNTS, ...options,
  }));
  const verification = scheduler ? engines.map(name => `${name}\n${verify({
    wasmDirectory: directories[name], schedulerMode: schedulerModes[name],
  })}`).join("\n") : verify();
  console.error(verification);

  const createProduction = {};
  for (const name of engines) createProduction[name] = await loadEngine(name, false, directories[name]);

  const cases = [];
  for (const rows of SIZES) {
    for (const scenario of SCENARIOS) {
      const result = measureCase(rows, scenario, cases.length, createProduction, directories, warmSamples, coldSamples);
      cases.push(result);
      console.error(`Measured ${rows} rows, ${scenario}`);
    }
  }

  // Counter instrumentation runs only after every production timing sample has been recorded.
  const createCounted = {};
  for (const name of engines) createCounted[name] = await loadEngine(name, true, directories[name]);
  for (const { rows, scenario, engines: results } of cases) {
    const trace = buildTrace(rows, scenario);
    for (const name of engines) results[name].counters = collectCounters(createCounted[name], rows, trace);
  }

  const artifactSha256 = {};
  for (const name of scheduler ? engines : ["wasm"]) {
    const directory = directories[name];
    for (const filename of ["spreadsheet.mjs", "spreadsheet.wasm", "spreadsheet-counted.mjs", "spreadsheet-counted.wasm"]) {
      const path = directory === undefined ? new URL(`../src/generated/${filename}`, import.meta.url)
        : join(directory, filename);
      const key = scheduler ? `${name}/${filename}` : filename;
      artifactSha256[key] = createHash("sha256").update(await readFile(path)).digest("hex");
    }
  }
  const metadata = {
    startedAt,
    node: process.version,
    v8: process.versions.v8,
    platform: process.platform,
    release: release(),
    arch: process.arch,
    cpu: cpus()[0]?.model,
    logicalCpus: cpus().length,
    availableParallelism: availableParallelism(),
    physicalMemoryBytes: totalmem(),
    artifactSha256,
    verification,
    ...(scheduler ? {
      schedulerModes: Object.fromEntries(engines.filter(name => Object.hasOwn(schedulerModes, name))
        .map(name => [name, schedulerModes[name]])),
    } : {}),
    seed: REPLAY_SEED,
    visibleRows,
    visibleCells: visibleRows * WIDTH,
    warmSamples,
    coldSamples,
    preconditionReplays,
    batchesByScenario: REPLAY_BATCH_COUNTS,
    units: "milliseconds",
    sampler: "Serial paired samples. The first engine rotates across samples and cases.",
    aggregation: "Median averages the middle pair where applicable. p95 uses nearest rank; for seven cold samples it is the maximum.",
    cold: "One fresh Node subprocess per sample. Common harness imports, trace creation, OS process startup, and disposal are outside the timestamps. Load includes the engine adapter import and, for Wasm, file read and module instantiation. Setup includes graph creation, the initial projection, and one no-op subscriber. First measures the initial batch of the same trace; throughFirst sums load, setup, and firstTotal.",
    warm: "Each case creates a new workbook and primes it with three untimed replays of the same trace. Between replays, untimed edits restore all touched inputs, selectors, and attachment states to their initial values. Each sample sums per-batch durations for one replay over the same live workbook. Replay loop and aggregation overhead are outside per-batch durations.",
    core: "Incremental engine execution. The Wasm call includes ordered native host input operations; JS invokes its incremental graph directly.",
    bridge: "Total minus core. Includes Wasm input packing, app projection collection/comparison, one no-op subscriber callback for changed projections, and timing overhead outside core.",
    total: "Shared app transaction time through synchronous publication. The projection is fixed at the first 12 rows and no DOM is loaded.",
    counters: "Production benchmarks finish before the separate instrumented pass. Each counted case captures first-batch and one warmed replay deltas. Rizzo visits count signal checks in the runtime scheduler. JS scans count action target checks and distinct dependency queue visits within each action. Derived computations count formula executions, including initialization and attachment. Live nodes, attachments, live edges and memory bytes are point-in-time values.",
    allocations: scheduler
      ? "Wasm linear memory is module capacity in bytes at each snapshot. It includes unused pages. Scheduler index bytes are live extra allocations reported by the runtime. Neither field measures allocation traffic."
      : "Unavailable as a comparable measurement across the engines.",
  };
  const report = JSON.stringify({ metadata, cases }, null, 2) + "\n";
  if (values.output) await writeFile(values.output, report);
  else process.stdout.write(report);
}

if (process.argv[2] === "--cold-case") {
  const [, , , engine, rows, scenario, wasmDirectory] = process.argv;
  const knownEngine = wasmDirectory === undefined ? ["js", "wasm"].includes(engine) : schedulerBuilds.includes(engine);
  if (!knownEngine || !SIZES.includes(Number(rows)) || !SCENARIOS.includes(scenario)) {
    throw new RangeError("Invalid cold case");
  }
  console.log(JSON.stringify(await runColdSample(engine, Number(rows), scenario, wasmDirectory)));
} else {
  await main();
}

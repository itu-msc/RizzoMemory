import assert from "node:assert/strict";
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
import { CLOCK_DELTA_BATCH_COUNTS, makeClockDeltaTrace, usesSharedSelector } from "./clock-delta-workloads.mjs";

const self = fileURLToPath(import.meta.url);
const tests = fileURLToPath(new URL("../tests/spreadsheet-core.mjs", import.meta.url));
const schedulerModes = { baseline: 1, scan: 0, candidate: 1, auto: 2, "delta-eager": 3, delta: 3, "ready-blocks": 4 };
const experimentalReadyBlocks = ["stable-tail", "singleton", "deferred-blocks", "deferred-stable", "deferred-single", "channel-heads", "heads-stable", "ready-dest", "singleton-dest", "deferred-dest", "deferred-single-dest", "deferred-stable-dest", "heads-deferred-single-dest"];
for (const budget of ["scan", 5, 10, 20, 40, 80]) {
  experimentalReadyBlocks.push(`budget${budget}`, `budget${budget}-deferred-single-dest`, `heads-budget${budget}-deferred-single-dest`);
}
for (const name of experimentalReadyBlocks) schedulerModes[name] = 4;
schedulerModes["scan-dest"] = 0;
schedulerModes["delta-dest"] = 3;
schedulerModes["delta-single-dest"] = 3;
const otherExperimentalModes = ["scan-dest", "delta-dest", "delta-single-dest"];
const budgetValue = name => {
  const budget = name.match(/budget(scan|\d+)/)?.[1];
  return budget === "scan" ? 101 : Number(budget || 0);
};
const experimentFlags = name =>
  (name.includes("dest") ? 1 : 0) | (name.includes("deferred") ? 2 : 0)
  | ((name.includes("single") ? 2 : name.includes("stable") ? 1 : 0) << 2)
  | ((name.includes("heads") ? 1 : 0) << 4) | (budgetValue(name) << 5);
const schedulerBuilds = ["base", ...Object.keys(schedulerModes)];
const schedulerStats = [
  "edgeLinks", "edgeUnlinks", "enqueues", "scanFallbacks", "relabels", "schedulerLiveEdges", "schedulerIndexBytes",
];
const clockDeltaStats = [
  "scanVisits", "candidateVisits", "waitEdgeVisits", "dependentEdgeVisits", "enqueueAttempts",
  "indexLiveBytes", "indexReservedBytes", "indexPeakBytes", "indexPeakLiveBytes", "indexPeakReservedBytes",
  "deltaAttempts", "deltaRefreshes", "deltaNodes", "deltaStableHits", "deltaSpills", "deltaMaskUpdates",
  "deltaTriggerAdds", "deltaTriggerRemoves", "deltaScratchBytes", "deltaScratchPeakBytes",
  "deltaRefreshEdgeLinks", "deltaRefreshEdgeUnlinks", "deltaRefreshTriggerAdds", "deltaRefreshTriggerRemoves",
];
const readyBlockStats = [
  "relabelVisits", "epochResetVisits", "indexClearVisits", "queueMoves",
  "waitRehashes", "waitRehashSlots", "waitRehashEdges", "blockVisits", "orderSteps", "treeSteps",
  "blockSplits", "blockMerges", "blockRedistributions", "blockMoves", "blockActivations",
  "blockCount", "blockPeakBytes",
];
const pointInTimeStats = new Set([
  "liveNodes", "attachments", "liveEdges", "wasmLinearMemoryBytes", "schedulerLiveEdges", "schedulerIndexBytes",
  "indexLiveBytes", "indexReservedBytes", "indexPeakBytes", "indexPeakLiveBytes", "indexPeakReservedBytes",
  "deltaScratchBytes", "deltaScratchPeakBytes",
  "blockCount", "blockPeakBytes",
]);
const visibleRows = 12;
const preconditionReplays = 3;

function buildTrace(rows, scenario) {
  if (Object.hasOwn(CLOCK_DELTA_BATCH_COUNTS, scenario)) {
    return makeClockDeltaTrace(rows, scenario, CLOCK_DELTA_BATCH_COUNTS[scenario], REPLAY_SEED);
  }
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
  return (rows, sharedSelector) => {
    const engine = createWasmEngine(module, rows, { sharedSelector });
    if (instrument && wasmDirectory !== undefined) {
      const readStats = engine.stats;
      engine.stats = () => {
        const stats = { ...readStats(), wasmLinearMemoryBytes: module.HEAP32.buffer.byteLength };
        for (const [read, keys] of [
          [module._sheet_scheduler_stats_data, schedulerStats],
          [module._sheet_destination_stats_data, ["destinationAttempts", "destinationHits"]],
          [module._sheet_clock_delta_stats_data, clockDeltaStats],
          [module._sheet_ready_block_stats_data, readyBlockStats],
          [module._sheet_adaptive_stats_data, ["budgetSeedScans", "budgetNotifyScans", "budgetForcedScans", "discardedCandidates"]],
        ]) {
          if (!read) continue;
          const offset = read() >>> 2;
          for (const [index, name] of keys.entries()) stats[name] = module.HEAP32[offset + index];
        }
        return stats;
      };
    }
    return engine;
  };
}

function setup(createEngine, rows, scenario) {
  const engine = createEngine(rows, usesSharedSelector(scenario));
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
  const { app } = setup(createEngine, rows, scenario);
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

function describeCase(rows, scenario, trace, reset) {
  return {
    rows,
    scenario,
    batchesPerReplay: trace.length,
    actionsPerReplay: trace.reduce((count, batch) => count + batch.length, 0),
    firstBatchActions: trace[0].length,
    resetActions: reset.reduce((count, batch) => count + batch.length, 0),
  };
}

function measureCase(rows, scenario, trace, reset, caseIndex, create, directories, warmSamples, coldSamples) {
  const engines = Object.keys(create);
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
      workbooks[name] = setup(create[name], rows, scenario).app;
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

  return Object.fromEntries(engines.map(name => [name, Object.fromEntries(
    Object.entries(results[name]).map(([phase, samples]) => [phase, { samples, summary: summarize(samples) }]),
  )]));
}

function collectCounters(createEngine, rows, scenario, trace) {
  const reset = resetBatches(rows, trace);
  const { app, engine } = setup(createEngine, rows, scenario);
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
    Object.keys(end).filter(key => !pointInTimeStats.has(key))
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

function verifyClockDeltaCounters(rows, scenario, trace, { replayDelta: stats, disposed }) {
  const label = `${rows} rows / ${scenario}`;
  assert.equal(disposed.schedulerLiveEdges, 0, `${label}: live edges after disposal`);
  assert.equal(disposed.indexLiveBytes, 0, `${label}: live index bytes after disposal`);
  if (scenario === "stable-dense") {
    assert.equal(stats.deltaStableHits, (rows + 1) * trace.length, `${label}: unchanged installed descriptors`);
    assert.equal(stats.deltaRefreshEdgeLinks, 0, `${label}: refresh edge links`);
    assert.equal(stats.deltaRefreshEdgeUnlinks, 0, `${label}: refresh edge unlinks`);
    assert.equal(stats.deltaRefreshTriggerAdds, 0, `${label}: refresh trigger additions`);
    assert.equal(stats.deltaRefreshTriggerRemoves, 0, `${label}: refresh trigger removals`);
  }
  if (scenario === "high-rewiring") {
    const changes = rows * trace.length;
    assert.equal(stats.deltaRefreshEdgeLinks, changes, `${label}: only the new source edge links`);
    assert.equal(stats.deltaRefreshEdgeUnlinks, changes, `${label}: only the old source edge unlinks`);
    assert.equal(stats.deltaRefreshTriggerAdds, changes, `${label}: one added trigger per row and event`);
    assert.equal(stats.deltaRefreshTriggerRemoves, changes, `${label}: one removed trigger per row and event`);
  }
}

function measureIndexLifecycle(createEngine) {
  const snapshots = [];
  for (const rows of [SIZES[0], SIZES[1], SIZES[0], SIZES[1]]) {
    const { app, engine } = setup(createEngine, rows, "stable-dense");
    const started = engine.stats();
    app.apply(buildTrace(rows, "stable-dense")[0]);
    const afterFanout = engine.stats();
    app.dispose();
    snapshots.push({ rows, started, afterFanout, disposed: engine.stats() });
  }
  return snapshots;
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
    "baseline-dir": { type: "string" },
    "delta-eager-dir": { type: "string" },
    "delta-dir": { type: "string" },
    "ready-blocks-dir": { type: "string" },
    ...Object.fromEntries([...experimentalReadyBlocks, ...otherExperimentalModes].map(name => [`${name}-dir`, { type: "string" }])),
    "verify-only": { type: "boolean" },
    "verify-experiment-flags": { type: "boolean" },
  } });
  const scheduler = schedulerBuilds.some(name => values[`${name}-dir`] !== undefined);
  const readyBlocks = values["ready-blocks-dir"] !== undefined;
  const clockDelta = readyBlocks || ["baseline-dir", "delta-eager-dir", "delta-dir"]
    .some(flag => values[flag] !== undefined);
  if (readyBlocks && (!values["scan-dir"] || !values["delta-dir"])) {
    throw new Error("Comparing ready blocks requires --scan-dir and --delta-dir");
  }
  if (clockDelta && !readyBlocks && (!(values["baseline-dir"] || values["candidate-dir"]) || !values["scan-dir"] || !values["delta-dir"])) {
    throw new Error("Comparing clock deltas requires --candidate-dir or --baseline-dir, plus --scan-dir and --delta-dir");
  }
  if (scheduler && !clockDelta && (!values["scan-dir"] || !values["candidate-dir"])) {
    throw new Error("Comparing schedulers requires both --scan-dir and --candidate-dir");
  }
  const builds = clockDelta ? ["baseline", "scan", "base", "candidate", "auto", "delta-eager", "delta", "ready-blocks", ...experimentalReadyBlocks, ...otherExperimentalModes]
    : schedulerBuilds;
  const directories = Object.fromEntries(builds
    .filter(name => values[`${name}-dir`] !== undefined)
    .map(name => [name, resolve(values[`${name}-dir`])]));
  const engines = scheduler ? Object.keys(directories) : ["js", "wasm"];
  const batchesByScenario = clockDelta ? { ...REPLAY_BATCH_COUNTS, ...CLOCK_DELTA_BATCH_COUNTS } : REPLAY_BATCH_COUNTS;
  const scenarios = Object.keys(batchesByScenario);
  const verifyOnly = values["verify-only"];
  const warmSamples = sampleCount(values["warm-samples"], 21, 21, "--warm-samples");
  const coldSamples = sampleCount(values["cold-samples"], 7, 1, "--cold-samples");
  const startedAt = new Date().toISOString();
  const verify = (options, ...args) => runNode(tests, JSON.stringify({
    traceSeed: REPLAY_SEED, traceBatches: batchesByScenario, clockDelta, ...options,
  }), ...args);
  const schedulerOptions = name => ({
    wasmDirectory: directories[name], schedulerMode: schedulerModes[name],
    ...(values["verify-experiment-flags"] ? { experimentFlags: experimentFlags(name) } : {}),
  });
  let eventTraceSha256;
  let verification;
  if (clockDelta) {
    const runs = engines.map(name => JSON.parse(verify(schedulerOptions(name), "--json")));
    for (const [index, name] of engines.entries()) {
      assert.deepEqual(runs[index], runs[0], `${name}: event trace differs from the baseline`);
    }
    eventTraceSha256 = Object.fromEntries(runs[0].map(({ instrument, eventTraceSha256 }) =>
      [instrument ? "counted" : "production", eventTraceSha256]));
    verification = `${engines.join(", ")} each passed ${runs[0][0].batches} batches across ${runs[0][0].lifetimes} lifetimes per build.\n`
      + `Identical per-event digests in all modes: ${JSON.stringify(eventTraceSha256)}`;
  } else {
    verification = scheduler ? engines.map(name => `${name}\n${verify(schedulerOptions(name))}`).join("\n") : verify();
  }
  console.error(verification);

  const createProduction = {};
  if (!verifyOnly) {
    for (const name of engines) createProduction[name] = await loadEngine(name, false, directories[name]);
  }

  const cases = [];
  for (const rows of SIZES) {
    for (const scenario of scenarios) {
      const trace = buildTrace(rows, scenario);
      const reset = resetBatches(rows, trace);
      const results = verifyOnly ? Object.fromEntries(engines.map(name => [name, {}]))
        : measureCase(rows, scenario, trace, reset, cases.length, createProduction, directories, warmSamples, coldSamples);
      cases.push({ ...describeCase(rows, scenario, trace, reset), engines: results });
      if (!verifyOnly) console.error(`Measured ${rows} rows, ${scenario}`);
    }
  }

  // Counter instrumentation runs only after every production timing sample has been recorded.
  const createCounted = {};
  if (!clockDelta) {
    for (const name of engines) createCounted[name] = await loadEngine(name, true, directories[name]);
  }
  for (const { rows, scenario, engines: results } of cases) {
    const trace = buildTrace(rows, scenario);
    for (const name of engines) {
      const create = clockDelta ? await loadEngine(name, true, directories[name]) : createCounted[name];
      results[name].counters = collectCounters(create, rows, scenario, trace);
    }
    if (clockDelta) verifyClockDeltaCounters(rows, scenario, trace, results.delta.counters);
    if (results["delta-eager"]) {
      verifyClockDeltaCounters(rows, scenario, trace, results["delta-eager"].counters);
    }
    for (const name of ["ready-blocks", ...experimentalReadyBlocks]) {
      if (!results[name]) continue;
      const { replayDelta, disposed } = results[name].counters;
      verifyClockDeltaCounters(rows, scenario, trace, results[name].counters);
      assert.equal(replayDelta.relabelVisits, 0, `${name}: ready blocks must not relabel`);
      if (!budgetValue(name)) {
        assert.equal(replayDelta.scanVisits, 0, `${name}: unexpected fallback to scan`);
      } else {
        assert.equal(replayDelta.scanFallbacks, replayDelta.budgetSeedScans + replayDelta.budgetNotifyScans,
          `${name}: unexpected index failure`);
        assert.equal(replayDelta.budgetForcedScans, budgetValue(name) === 101 ? replayDelta.steps : 0,
          `${name}: forced scan events`);
      }
      assert.equal(disposed.blockCount, 0, `${name}: blocks should be freed on disposal`);
    }
  }

  let indexLifecycle;
  if (clockDelta) {
    indexLifecycle = {};
    for (const name of engines) {
      indexLifecycle[name] = measureIndexLifecycle(await loadEngine(name, true, directories[name]));
    }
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
    ...(clockDelta ? { eventTraceSha256 } : {}),
    ...(scheduler ? {
      experimentFlags: values["verify-experiment-flags"] ? Object.fromEntries(engines.map(name => [name, experimentFlags(name)])) : undefined,
      schedulerModes: Object.fromEntries(engines.filter(name => Object.hasOwn(schedulerModes, name))
        .map(name => [name, schedulerModes[name]])),
    } : {}),
    seed: REPLAY_SEED,
    visibleRows,
    visibleCells: visibleRows * WIDTH,
    warmSamples: verifyOnly ? 0 : warmSamples,
    coldSamples: verifyOnly ? 0 : coldSamples,
    preconditionReplays,
    batchesByScenario,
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
  const report = JSON.stringify({ metadata, cases, indexLifecycle }, null, 2) + "\n";
  if (values.output) await writeFile(values.output, report);
  else process.stdout.write(report);
}

if (process.argv[2] === "--cold-case") {
  const [, , , engine, rows, scenario, wasmDirectory] = process.argv;
  const knownEngine = wasmDirectory === undefined ? ["js", "wasm"].includes(engine) : schedulerBuilds.includes(engine);
  const knownScenario = SCENARIOS.includes(scenario) || Object.hasOwn(CLOCK_DELTA_BATCH_COUNTS, scenario);
  if (!knownEngine || !SIZES.includes(Number(rows)) || !knownScenario) {
    throw new RangeError("Invalid cold case");
  }
  console.log(JSON.stringify(await runColdSample(engine, Number(rows), scenario, wasmDirectory)));
} else {
  await main();
}

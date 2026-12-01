import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdir, readFile, writeFile } from "node:fs/promises";
import { availableParallelism, cpus, release, totalmem } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import { chromium } from "@playwright/test";
import { preview, version as viteVersion } from "vite";
import {
  createOracle, makeTrace, MAX_BATCH, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, WIDTH,
} from "../src/spreadsheet/workbook.js";

const root = fileURLToPath(new URL("../", import.meta.url));
const route = "/spreadsheet.html";
const engines = ["js", "wasm"];
const phases = ["core", "bridge", "total"];
const visibleRows = 12;
const viewport = { width: 1440, height: 900 };
const preconditionReplays = 3;
const preconditionInputs = 3;
const profileIntervalUs = 1000;
const inputCases = [
  { edit: "A1", label: "Row 1 A", action: [0, 0, 71] },
  { edit: "global", label: "Global input", action: [2, 0, 83] },
];

function engineOrder(index) {
  return index % 2 === 0 ? engines : [...engines].reverse();
}

function sampleCount(value, fallback, flag) {
  const count = value === undefined ? fallback : Number(value);
  if (!Number.isSafeInteger(count) || count < 1) throw new RangeError(`${flag} requires a positive integer`);
  return count;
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

function buildReplay(rows, scenario) {
  const trace = makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
  const oracle = createOracle(rows);
  const initial = Array.from(oracle.collect(0, visibleRows));
  const resetBySource = new Map();
  for (const batch of trace) {
    for (const action of batch) {
      const [kind, row] = action;
      resetBySource.set(kind * rows + row, action);
    }
    oracle.apply(batch);
  }
  const edits = [];
  for (const [kind, row, final] of resetBySource.values()) {
    const value = kind === 0 ? row % 31 : kind === 1 ? -(row % 17) : 0;
    if (final !== value) edits.push([kind, row, value]);
  }
  const reset = [];
  for (let start = 0; start < edits.length; start += MAX_BATCH) {
    reset.push(edits.slice(start, start + MAX_BATCH));
  }
  return { trace, reset, initial, final: Array.from(oracle.collect(0, visibleRows)) };
}

async function openPage(browser, origin, engine, pageErrors) {
  const page = await browser.newPage({ viewport });
  page.on("pageerror", error => pageErrors.push(`${engine}: ${error.message}`));
  const response = await page.goto(`${origin}${route}?benchmark=1&engine=${engine}&rows=${SIZES[0]}`);
  assert.ok(response?.ok(), `Could not load ${route} for ${engine}`);
  await page.waitForFunction(() => window.spreadsheetBenchmark, undefined, { timeout: 10000 });
  assert.ok(await page.evaluate(() => crossOriginIsolated), "Expected a cross-origin isolated production preview");
  return page;
}

async function resetPage(page, engine, rows) {
  await page.evaluate(({ engine, rows }) => window.spreadsheetBenchmark.reset(engine, rows), { engine, rows });
}

async function replaySample(page, replay, label) {
  const { start, end, samples, outer } = await page.evaluate(({ trace, reset }) => {
    const app = window.spreadsheetBenchmark;
    app.run(reset);
    const start = app.snapshot();
    const before = performance.now();
    const samples = app.run(trace);
    const outer = performance.now() - before;
    return { start, end: app.snapshot(), samples, outer };
  }, replay);
  assert.deepEqual(start, replay.initial, `${label}: starting projection`);
  assert.deepEqual(end, replay.final, `${label}: final projection`);
  assert.equal(samples.length, replay.trace.length, `${label}: batch timings`);
  const sum = { core: 0, bridge: 0, total: 0, outer };
  for (const sample of samples) {
    for (const key of phases) {
      assert.ok(Number.isFinite(sample[key]) && sample[key] >= 0, `${label}: invalid ${key} timing`);
      sum[key] += sample[key];
    }
  }
  assert.ok(Number.isFinite(outer) && outer >= 0, `${label}: invalid outer timing`);
  return sum;
}

async function measureReplay(pages, rows, scenario, caseIndex, warmSamples) {
  const replay = buildReplay(rows, scenario);
  const samples = { js: [], wasm: [] };
  for (const engine of engineOrder(caseIndex)) await resetPage(pages[engine], engine, rows);
  for (let index = 0; index < preconditionReplays + warmSamples; index++) {
    for (const engine of engineOrder(caseIndex + index)) {
      const result = await replaySample(pages[engine], replay, `${engine}/${rows}/${scenario}`);
      if (index >= preconditionReplays) samples[engine].push(result);
    }
  }
  return {
    rows,
    scenario,
    batchesPerReplay: replay.trace.length,
    actionsPerReplay: replay.trace.reduce((count, batch) => count + batch.length, 0),
    engines: Object.fromEntries(engines.map(engine => [engine, {
      warm: { samples: samples[engine], summary: summarize(samples[engine]) },
    }])),
  };
}

async function sampleInput(page, input, initial, final) {
  await page.bringToFront();
  const control = page.getByLabel(input.label, { exact: true });
  const [kind, row, value] = input.action;
  const previous = await page.evaluate(reset => {
    const app = window.spreadsheetBenchmark;
    app.run([reset]);
    return app.snapshot();
  }, [[kind, row, 0]]);
  assert.deepEqual(previous, initial, `${input.edit}: starting projection`);
  await control.fill(String(value));
  // Let any focus or input work finish before pressing Enter.
  await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
  await control.press("Enter");
  const { result, snapshot } = await page.evaluate(async () => {
    const app = window.spreadsheetBenchmark;
    return { result: await app.lastInput(), snapshot: app.snapshot() };
  });
  assert.deepEqual(snapshot, final, `${input.edit}: committed projection`);
  for (const key of [...phases, "doubleRaf"]) {
    assert.ok(Number.isFinite(result?.[key]) && result[key] >= 0, `${input.edit}: invalid ${key} timing`);
  }
  assert.ok(result.doubleRaf >= result.total, `${input.edit}: double rAF completed before synchronous transaction`);
  return Object.fromEntries([...phases, "doubleRaf"].map(key => [key, result[key]]));
}

async function measureInput(pages, rows, input, caseIndex, inputSamples) {
  const oracle = createOracle(rows);
  const initial = Array.from(oracle.collect(0, visibleRows));
  oracle.apply([input.action]);
  const final = Array.from(oracle.collect(0, visibleRows));
  const samples = { js: [], wasm: [] };
  for (const engine of engineOrder(caseIndex)) await resetPage(pages[engine], engine, rows);
  for (let index = 0; index < preconditionInputs + inputSamples; index++) {
    for (const engine of engineOrder(caseIndex + index)) {
      const result = await sampleInput(pages[engine], input, initial, final);
      if (index >= preconditionInputs) samples[engine].push(result);
    }
  }
  return {
    rows,
    edit: input.edit,
    input: input.action[2],
    engines: Object.fromEntries(engines.map(engine => [engine, {
      samples: samples[engine], summary: summarize(samples[engine]),
    }])),
  };
}

function profileSummary(profile, origin) {
  const nodes = new Map(profile.nodes.map(node => [node.id, node]));
  const parents = new Map(profile.nodes.flatMap(node => (node.children ?? []).map(child => [child, node.id])));
  const leafSamples = new Map();
  const inclusiveSamples = new Map();
  const categories = { wasm: 0, pageJS: 0, garbageCollector: 0, idle: 0, other: 0 };
  const isWasm = frame => frame.url.startsWith("wasm://") || frame.functionName.startsWith("wasm-function[");
  const display = frame => {
    const url = frame.url.startsWith(origin) ? frame.url.slice(origin.length) : frame.url;
    const location = frame.lineNumber < 0 ? "" : `:${frame.lineNumber + 1}:${frame.columnNumber + 1}`;
    return `${frame.functionName || "(anonymous)"}${url ? ` @ ${url}${location}` : ""}`;
  };
  const count = (counts, key) => counts.set(key, (counts.get(key) ?? 0) + 1);
  for (const id of profile.samples) {
    const leaf = nodes.get(id).callFrame;
    count(leafSamples, display(leaf));
    if (isWasm(leaf)) categories.wasm++;
    else if (leaf.functionName === "(garbage collector)") categories.garbageCollector++;
    else if (leaf.functionName === "(idle)") categories.idle++;
    else if (leaf.url.startsWith(origin)) categories.pageJS++;
    else categories.other++;

    const stack = new Set();
    for (let node = id; node !== undefined; node = parents.get(node)) {
      stack.add(display(nodes.get(node).callFrame));
    }
    for (const frame of stack) count(inclusiveSamples, frame);
  }
  const top = counts => [...counts].sort((a, b) => b[1] - a[1]).slice(0, 15)
    .map(([frame, samples]) => ({ frame, samples }));
  return {
    samples: profile.samples.length,
    durationMs: (profile.endTime - profile.startTime) / 1000,
    leafSampleCategories: categories,
    topLeafFrames: top(leafSamples),
    topInclusiveFrames: top(inclusiveSamples),
  };
}

async function measureProfile(pages, origin, profileMs, profileDir) {
  const rows = SIZES.at(-1);
  const scenario = "sparse";
  const replay = buildReplay(rows, scenario);
  const results = {};
  for (const engine of engines) {
    const page = pages[engine];
    await page.bringToFront();
    await resetPage(page, engine, rows);
    for (let index = 0; index < preconditionReplays; index++) await replaySample(page, replay, engine);

    const session = await page.context().newCDPSession(page);
    try {
      await session.send("Profiler.enable");
      await session.send("Profiler.setSamplingInterval", { interval: profileIntervalUs });
      await session.send("Profiler.start");
      const workload = await page.evaluate(({ trace, reset, profileMs }) => {
        const app = window.spreadsheetBenchmark;
        app.run(reset);
        const before = performance.now();
        let replays = 0;
        do {
          app.run(trace);
          app.run(reset);
          replays++;
        } while (performance.now() - before < profileMs);
        return { replays, workloadMs: performance.now() - before, projection: app.snapshot() };
      }, { trace: replay.trace, reset: replay.reset, profileMs });
      const { profile } = await session.send("Profiler.stop");
      const { projection, ...measurement } = workload;
      assert.deepEqual(projection, replay.initial, `${engine}: profile workload reset`);
      assert.ok(profile.samples?.length > 0, `${engine}: CDP returned no CPU samples`);
      results[engine] = { ...measurement, ...profileSummary(profile, origin) };
      if (profileDir) {
        const path = join(profileDir, `spreadsheet-${rows}-${scenario}-${engine}.cpuprofile`);
        await writeFile(path, JSON.stringify(profile) + "\n");
        results[engine].rawProfile = path;
      }
    } finally {
      await session.detach();
    }
  }
  return { rows, scenario, samplingIntervalUs: profileIntervalUs, requestedWorkloadMs: profileMs, engines: results };
}

const { values } = parseArgs({ options: {
  output: { type: "string" },
  "warm-samples": { type: "string" },
  "input-samples": { type: "string" },
  "profile-ms": { type: "string" },
  "profile-dir": { type: "string" },
} });
const warmSamples = sampleCount(values["warm-samples"], 21, "--warm-samples");
const inputSamples = sampleCount(values["input-samples"], 21, "--input-samples");
const profileMs = sampleCount(values["profile-ms"], 500, "--profile-ms");
const profileDir = values["profile-dir"];
const startedAt = new Date().toISOString();
const entry = await readFile(join(root, "dist", route.slice(1)));
if (profileDir) await mkdir(profileDir, { recursive: true });

const server = await preview({
  root,
  mode: "production",
  logLevel: "warn",
  preview: {
    host: "127.0.0.1",
    port: 0,
    strictPort: true,
    headers: {
      "Cross-Origin-Opener-Policy": "same-origin",
      "Cross-Origin-Embedder-Policy": "require-corp",
    },
  },
});
try {
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const pageErrors = [];
    const pages = {};
    for (const engine of engines) pages[engine] = await openPage(browser, origin, engine, pageErrors);

    const cases = [];
    for (const rows of SIZES) {
      for (const scenario of SCENARIOS) {
        cases.push(await measureReplay(pages, rows, scenario, cases.length, warmSamples));
      }
    }
    const inputs = [];
    for (const rows of SIZES) {
      for (const input of inputCases) inputs.push(await measureInput(pages, rows, input, inputs.length, inputSamples));
    }
    const profile = await measureProfile(pages, origin, profileMs, profileDir);
    const clock = await pages.js.evaluate(() => {
      let minimum = Infinity;
      let previous = performance.now();
      const deadline = previous + 10;
      while (previous < deadline) {
        const now = performance.now();
        if (now > previous) minimum = Math.min(minimum, now - previous);
        previous = now;
      }
      return { userAgent: navigator.userAgent, minimumObservedClockStepMs: minimum };
    });
    assert.deepEqual(pageErrors, [], "Unexpected production page errors");
    const metadata = {
      startedAt,
      chromium: browser.version(),
      executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE ?? chromium.executablePath(),
      vite: viteVersion,
      node: process.version,
      platform: process.platform,
      release: release(),
      arch: process.arch,
      cpu: cpus()[0]?.model,
      logicalCpus: cpus().length,
      availableParallelism: availableParallelism(),
      physicalMemoryBytes: totalmem(),
      distSpreadsheetHtmlSha256: createHash("sha256").update(entry).digest("hex"),
      crossOriginIsolated: true,
      viewport,
      ...clock,
      seed: REPLAY_SEED,
      visibleRows,
      visibleCells: visibleRows * WIDTH,
      warmSamples,
      inputSamples,
      preconditionReplays,
      preconditionInputs,
      batchesByScenario: REPLAY_BATCH_COUNTS,
      units: "milliseconds",
      sampler: "Serial paired samples. The first engine alternates across samples and cases.",
      aggregation: "Median averages the middle pair where applicable. p95 uses nearest rank.",
      warm: "Each case resets the production app to the first page and primes it with three unrecorded replays. Before each replay, edits restore touched inputs, selectors, and attachment states. The initial and final projections are checked against the oracle.",
      core: "Incremental engine execution. The Wasm call includes host validation and dispatch.",
      bridge: "Total minus core. Includes Wasm input packing, projection collection and comparison, synchronous DOM callbacks for changed projections, row and workbook control updates, and timing overhead outside core.",
      total: "For each replay, the sum of per-batch app transaction durations. These include synchronous DOM work and exclude paint.",
      outer: "One in-page performance.now() span around an entire replay. Includes transaction calls, the loop, and creation of timing records. Excludes reset, snapshot checks, and paint.",
      clock: "Browser timestamps are quantized. Individual batch spans can round to zero. The outer span can better resolve short replays. The observed minimum clock step is an estimate.",
      input: "A Playwright locator presses Enter after the field is filled and two animation frames have passed. Each trial restores the same starting projection. Core, bridge, and total cover one app transaction. Double rAF measures from the start of the trusted handler through the second requestAnimationFrame callback. It is a proxy for a rendering opportunity.",
      profile: "Separate large sparse CDP renderer CPU profile for each engine. Workload repeats the trace and its reset. Sample counts include probe, reset, and profiler overhead. Leaf categories partition the samples. Inclusive frames count samples where the frame appears anywhere in the stack. Production frames can have minified JS names or Wasm function indexes.",
    };
    if (values.output) {
      await writeFile(values.output, JSON.stringify({ metadata, cases, inputs, profile }, null, 2) + "\n");
      console.log(`Raw samples written to ${values.output}`);
    }
    const display = ({ median, p95 }) => `${median.toFixed(3)} / ${p95.toFixed(3)}`;
    console.log("Warm replay outer median / p95, ms");
    console.table(cases.map(({ rows, scenario, engines }) => ({
      rows, scenario, js: display(engines.js.warm.summary.outer), wasm: display(engines.wasm.warm.summary.outer),
    })));
    console.log("Trusted Enter edit double rAF median / p95, ms");
    console.table(inputs.map(({ rows, edit, engines }) => ({
      rows, edit, js: display(engines.js.summary.doubleRaf), wasm: display(engines.wasm.summary.doubleRaf),
    })));
    console.log("Large sparse CPU profile leaf sample counts");
    console.table(Object.fromEntries(engines.map(engine => [engine, profile.engines[engine].leafSampleCategories])));
  } finally {
    await browser.close();
  }
} finally {
  await server.close();
}

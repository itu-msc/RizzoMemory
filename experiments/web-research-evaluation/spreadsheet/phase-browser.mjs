// Run in a separate instrumented archive's web/bench directory (phases.sh).
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { cpus, release, totalmem } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "@playwright/test";
import { preview, version as viteVersion } from "vite";
import { createOracle, makeTrace, MAX_BATCH, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, WIDTH } from "../src/spreadsheet/workbook.js";

const root = fileURLToPath(new URL("../", import.meta.url));
const visibleRows = 12;
const viewport = { width: 1440, height: 900 };
const engines = ["js", "wasm"];
const order = i => i % 2 === 0 ? engines : [...engines].reverse();
const phases = ["preparation", "core", "projection", "publication", "subscriber", "controls", "dom", "other", "bridge", "total", "published"];
const startupFields = ["loadStart", "loadEnd", "wasmLoad", "initialSetup", "initialReady"];
const [command, warmArg = "21", coldArg = "7"] = process.argv.slice(2);
assert.ok(["verify", "time"].includes(command));
const verify = command === "verify";
const warmSamples = verify ? 0 : Number(warmArg);
const coldSamples = verify ? 1 : Number(coldArg);
assert.ok(verify || Number.isSafeInteger(warmSamples) && warmSamples > 0 && warmSamples <= 101);
assert.ok(Number.isSafeInteger(coldSamples) && coldSamples > 0 && coldSamples <= 21);

function summarize(samples, keys = Object.keys(samples[0])) {
  return Object.fromEntries(keys.map(key => {
    const sorted = samples.map(sample => sample[key]).sort((a,b) => a-b);
    const mid = Math.floor(sorted.length / 2);
    return [key, { median: sorted.length % 2 ? sorted[mid] : (sorted[mid-1] + sorted[mid])/2,
      p95: sorted[Math.ceil(sorted.length * 0.95)-1] }];
  }));
}

function buildReplay(rows, scenario) {
  const trace = makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
  const oracle = createOracle(rows);
  const initial = Array.from(oracle.collect(0, visibleRows));
  const touched = new Map();
  const published = [];
  let previous = initial;
  for (const batch of trace) {
    for (const [kind, row, value] of batch) touched.set(kind * rows + row, [kind, row, value]);
    oracle.apply(batch);
    const next = Array.from(oracle.collect(0, visibleRows));
    published.push(Number(next.some((word, i) => word !== previous[i])));
    previous = next;
  }
  const edits = [];
  for (const [kind, row, final] of touched.values()) {
    const original = kind === 0 ? row % 31 : kind === 1 ? -(row % 17) : 0;
    if (final !== original) edits.push([kind, row, original]);
  }
  const reset = [];
  for (let i = 0; i < edits.length; i += MAX_BATCH) reset.push(edits.slice(i, i + MAX_BATCH));
  return { trace, reset, initial, final: previous, published };
}

function validDuration(n) { return Number.isFinite(n) && n >= 0; }
function equalDuration(a,b) { assert.ok(Math.abs(a-b) < 1e-8, `Phase sum: ${a} != ${b}`); }

async function open(browser, origin, engine, rows, errors) {
  // Each call creates an independent browser context with no previous page visits.
  const context = await browser.newContext({ viewport });
  const page = await context.newPage();
  page.on("pageerror", error => errors.push(`${engine}: ${error.message}`));
  const response = await page.goto(`${origin}/spreadsheet.html?benchmark=1&engine=${engine}&rows=${rows}`);
  assert.ok(response?.ok());
  await page.waitForFunction(() => window.spreadsheetBenchmark);
  assert.ok(await page.evaluate(() => crossOriginIsolated));
  return { context, page };
}

async function startupSample(page, engine, rows, wasmBytes) {
  const result = await page.evaluate(() => {
    const app = window.spreadsheetBenchmark;
    const resource = entry => ({
      url: entry.name, initiatorType: entry.initiatorType, startTime: entry.startTime,
      requestStart: entry.requestStart, responseStart: entry.responseStart,
      responseEnd: entry.responseEnd, duration: entry.duration, transferSize: entry.transferSize,
      encodedBodySize: entry.encodedBodySize, decodedBodySize: entry.decodedBodySize,
      nextHopProtocol: entry.nextHopProtocol, deliveryType: entry.deliveryType ?? null,
    });
    return { ...app.startup(), snapshot: app.snapshot(), userAgent: navigator.userAgent,
      wasmResources: performance.getEntriesByType("resource").filter(e => new URL(e.name).pathname.endsWith(".wasm")).map(resource),
      navigation: performance.getEntriesByType("navigation").map(resource) };
  });
  assert.equal(result.engine, engine);
  assert.equal(result.rows, rows);
  assert.deepEqual(result.snapshot, Array.from(createOracle(rows).collect(0, visibleRows)));
  for (const key of startupFields) assert.ok(validDuration(result[key]), key);
  assert.ok(result.initialReady >= result.loadEnd && result.loadEnd >= result.loadStart);
  equalDuration(result.initialSetup + result.loadEnd, result.initialReady);
  assert.equal(result.navigation.length, 1);
  assert.equal(result.wasmResources.length, engine === "js" ? 0 : 1);
  if (engine === "wasm") {
    assert.equal(result.wasmResources[0].decodedBodySize, wasmBytes);
    assert.ok(Number.isSafeInteger(result.linearMemoryBytes) && result.linearMemoryBytes > 0);
    equalDuration(result.loadEnd - result.loadStart, result.wasmLoad);
  } else {
    assert.equal(result.wasmLoad, 0);
    assert.equal(result.linearMemoryBytes, null);
  }
  const { snapshot, ...sample } = result;
  return sample;
}

async function replaySample(page, replay) {
  const { start, end, samples, outer } = await page.evaluate(({ trace, reset }) => {
    const app = window.spreadsheetBenchmark;
    app.run(reset);
    const start = app.snapshot();
    const before = performance.now();
    const samples = app.run(trace);
    const outer = performance.now() - before;
    return { start, end: app.snapshot(), samples, outer };
  }, replay);
  assert.deepEqual(start, replay.initial);
  assert.deepEqual(end, replay.final);
  assert.equal(samples.length, replay.trace.length);
  assert.ok(validDuration(outer));
  const sum = Object.fromEntries(phases.map(key => [key, 0]));
  for (const [i, sample] of samples.entries()) {
    for (const key of phases) {
      assert.ok(validDuration(sample[key]), `Invalid ${key}: ${sample[key]}`);
      sum[key] += sample[key];
    }
    assert.equal(sample.published, replay.published[i]);
    if (!sample.published) assert.equal(sample.subscriber, 0);
    equalDuration(sample.dom, sample.subscriber + sample.controls);
    equalDuration(sample.total, sample.preparation + sample.core + sample.projection + sample.publication + sample.dom + sample.other);
    equalDuration(sample.total, sample.core + sample.bridge);
  }
  return { ...sum, outer };
}

const wasm = await readFile(join(root, "src/generated/spreadsheet.wasm"));
const sha = bytes => createHash("sha256").update(bytes).digest("hex");
const startedAt = new Date().toISOString();
const server = await preview({ root, mode: "production", logLevel: "warn", preview: {
  host: "127.0.0.1", port: 0, strictPort: true, headers: {
    "Cross-Origin-Opener-Policy": "same-origin", "Cross-Origin-Embedder-Policy": "require-corp",
  },
} });
try {
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const errors = [], startup = [], cases = [];
    let userAgent;
    for (const rows of SIZES) {
      const samples = { js: [], wasm: [] };
      for (let i = 0; i < coldSamples; i++) for (const engine of order(startup.length + i)) {
        const { context, page } = await open(browser, origin, engine, rows, errors);
        try {
          const sample = await startupSample(page, engine, rows, wasm.byteLength);
          userAgent = sample.userAgent;
          if (!verify) samples[engine].push(sample);
        } finally { await context.close(); }
      }
      startup.push({ rows, ...(!verify && { engines: Object.fromEntries(engines.map(e => [e,
        { samples: samples[e], summary: summarize(samples[e], startupFields) }])) }) });
    }
    const pages = {};
    for (const engine of engines) pages[engine] = await open(browser, origin, engine, SIZES[0], errors);
    for (const rows of SIZES) for (const scenario of SCENARIOS) {
      const replay = buildReplay(rows, scenario);
      const samples = { js: [], wasm: [] };
      for (const engine of order(cases.length)) {
        assert.equal(await pages[engine].page.evaluate(({ engine, rows }) =>
          window.spreadsheetBenchmark.reset(engine, rows), { engine, rows }), true);
      }
      const repeats = verify ? 1 : 3 + warmSamples;
      for (let i = 0; i < repeats; i++) for (const engine of order(cases.length + i)) {
        const sample = await replaySample(pages[engine].page, replay);
        if (!verify && i >= 3) samples[engine].push(sample);
      }
      cases.push({ rows, scenario, batches: replay.trace.length, actions: replay.trace.flat().length,
        ...(!verify && { engines: Object.fromEntries(engines.map(e => [e,
          { samples: samples[e], summary: summarize(samples[e]) }])) }) });
    }
    assert.deepEqual(errors, []);
    if (verify) console.log(JSON.stringify({ startupCases: startup.length * engines.length,
      replayCases: cases.length * engines.length, wasmSha256: sha(wasm), verified: true }, null, 2));
    else console.log(JSON.stringify({ metadata: { startedAt, chromium: browser.version(), userAgent,
      vite: viteVersion, node: process.version, platform: process.platform, release: release(),
      cpu: cpus()[0]?.model, physicalMemoryBytes: totalmem(), wasmBytes: wasm.byteLength,
      wasmSha256: sha(wasm), distSpreadsheetHtmlSha256: sha(await readFile(join(root, "dist/spreadsheet.html"))),
      viewport, crossOriginIsolated: true, visibleRows, visibleCells: visibleRows * WIDTH, seed: REPLAY_SEED,
      warmSamples, coldSamples, preconditionReplays: 3, units: "ms (except sizes and published count)",
      startup: "Fresh browser context in the same browser process. initialReady is time since navigation start when the initial projection and controls are updated; no paint measurement.",
      wasmLoad: "Elapsed await of the Wasm module factory, which includes fetch, compilation, instantiation, initialization and scheduling; not isolated compilation.",
      dom: "Synchronous changed-projection subscriber call and DOM/control checks and writes, not style, layout or paint.",
      other: "Remaining transaction time, including action bookkeeping and instrumentation.",
    }, startup, cases }, null, 2));
  } finally { await browser.close(); }
} finally { await server.close(); }

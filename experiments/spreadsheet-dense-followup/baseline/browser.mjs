// Focused replay-only version of the prior production/phase browser runners.
// Run inside the disposable archive's web/bench directory.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { cpus, release } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "@playwright/test";
import { preview, version as viteVersion } from "vite";
import { createOracle, makeTrace, MAX_BATCH, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES } from "../src/spreadsheet/workbook.js";

const root = fileURLToPath(new URL("../", import.meta.url));
const [command, sampleArg, mode] = process.argv.slice(2);
assert.ok(["browser", "phase"].includes(command));
const phase = command === "phase";
const warmSamples = Number(sampleArg);
assert.ok(Number.isSafeInteger(warmSamples) && warmSamples >= 1 && warmSamples <= 101);
const rowsList = (process.env.SHEET_ROWS ?? "1280").split(",").map(Number);
const scenarios = (process.env.SHEET_SCENARIOS ?? "dense,sparse,switch,churn,diamond").split(",");
assert.ok(rowsList.every(rows => SIZES.includes(rows)));
assert.ok(scenarios.every(scenario => SCENARIOS.includes(scenario)));
const keys = phase
  ? ["preparation", "core", "projection", "publication", "subscriber", "controls", "dom", "other", "bridge", "total", "published"]
  : ["core", "bridge", "total"];
const viewport = { width: 1440, height: 900 };
const visibleRows = 12;
const engines = ["js", "wasm"];
const order = index => index % 2 ? [...engines].reverse() : engines;
const hash = bytes => createHash("sha256").update(bytes).digest("hex");
function replay(rows, scenario) {
  const trace = makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
  const oracle = createOracle(rows);
  const initial = Array.from(oracle.collect(0, visibleRows));
  let previous = initial;
  const touched = new Map(), published = [];
  for (const batch of trace) {
    for (const action of batch) touched.set(action[0] * rows + action[1], action);
    oracle.apply(batch);
    const next = Array.from(oracle.collect(0, visibleRows));
    published.push(Number(next.some((word, i) => word !== previous[i])));
    previous = next;
  }
  const edits = [];
  for (const [kind, row, final] of touched.values()) {
    const original = kind === 0 ? row % 31 : kind === 1 ? -(row % 17) : 0;
    if (original !== final) edits.push([kind, row, original]);
  }
  const reset = [];
  for (let i = 0; i < edits.length; i += MAX_BATCH) reset.push(edits.slice(i, i + MAX_BATCH));
  return { trace, reset, initial, final: previous, published };
}
function summarize(samples) {
  return Object.fromEntries([...keys, "outer"].map(key => {
    const sorted = samples.map(result => result.sum[key]).sort((a, b) => a - b);
    const mid = Math.floor(sorted.length / 2);
    return [key, { median: sorted.length % 2 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2,
      p95: sorted[Math.ceil(sorted.length * .95) - 1] }];
  }));
}
async function sample(page, workload) {
  const result = await page.evaluate(({ trace, reset }) => {
    const app = window.spreadsheetBenchmark;
    app.run(reset);
    const start = app.snapshot();
    const before = performance.now();
    const batches = app.run(trace);
    const outer = performance.now() - before;
    return { start, end: app.snapshot(), batches, outer };
  }, workload);
  assert.deepEqual(result.start, workload.initial);
  assert.deepEqual(result.end, workload.final);
  assert.equal(result.batches.length, workload.trace.length);
  const sum = Object.fromEntries(keys.map(k => [k, 0]));
  const close = (a,b) => assert.ok(Math.abs(a-b) < 1e-8, `${a} != ${b}`);
  for (const [i, batch] of result.batches.entries()) {
    for (const k of keys) {
      assert.ok(Number.isFinite(batch[k]) && batch[k] >= 0, k);
      sum[k] += batch[k];
    }
    close(batch.total, batch.core + batch.bridge);
    if (phase) {
      assert.equal(batch.published, workload.published[i]);
      if (!batch.published) assert.equal(batch.subscriber, 0);
      close(batch.dom, batch.subscriber + batch.controls);
      close(batch.total, batch.preparation + batch.core + batch.projection + batch.publication + batch.dom + batch.other);
    }
  }
  sum.outer = result.outer;
  assert.ok(Number.isFinite(sum.outer) && sum.outer >= 0);
  return { sum, batches: result.batches };
}
const startedAt = new Date().toISOString();
const wasmSha256 = hash(await readFile(join(root, "src/generated/spreadsheet.wasm")));
const server = await preview({ root, mode: "production", logLevel: "warn", preview: {
  host: "127.0.0.1", port: 0, strictPort: true, headers: {
    "Cross-Origin-Opener-Policy": "same-origin", "Cross-Origin-Embedder-Policy": "require-corp",
  },
} });
let browser;
try {
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  const pages = {}, errors = [], resources = { js: [], wasm: [] };
  for (const engine of engines) {
    const page = pages[engine] = await browser.newPage({ viewport });
    page.on("pageerror", error => errors.push(`${engine}: ${error.message}`));
    page.on("response", response => {
      if (new URL(response.url()).pathname.endsWith(".wasm")) resources[engine].push(response);
    });
    const response = await page.goto(`${origin}/spreadsheet.html?benchmark=1&engine=${engine}&rows=${rowsList[0]}`);
    assert.ok(response.ok());
    await page.waitForFunction(() => window.spreadsheetBenchmark);
    assert.ok(await page.evaluate(() => crossOriginIsolated));
  }
  const cases = [];
  for (const rows of rowsList) for (const scenario of scenarios) {
    const workload = replay(rows, scenario);
    const samples = { js: [], wasm: [] };
    for (const engine of order(cases.length)) {
      assert.ok(await pages[engine].evaluate(({engine, rows}) => window.spreadsheetBenchmark.reset(engine, rows), {engine, rows}));
    }
    for (let i = 0; i < 3 + warmSamples; i++) for (const engine of order(cases.length + i)) {
      const result = await sample(pages[engine], workload);
      if (i >= 3) samples[engine].push(result);
    }
    cases.push({ rows, scenario, trace: workload.trace, reset: workload.reset,
      engines: Object.fromEntries(engines.map(engine => [engine, {samples: samples[engine], summary: summarize(samples[engine])}])) });
  }
  assert.deepEqual(errors, []);
  assert.equal(resources.js.length, 0);
  assert.equal(resources.wasm.length, 1);
  assert.equal(hash(await resources.wasm[0].body()), wasmSha256);
  const userAgent = await pages.js.evaluate(() => navigator.userAgent);
  console.log(JSON.stringify({ metadata: {
    mode, command, startedAt, node: process.version, chromium: browser.version(), userAgent,
    vite: viteVersion, release: release(), cpu: cpus()[0]?.model, logicalCpus: cpus().length,
    wasmSha256, loaderSha256: hash(await readFile(join(root, "src/generated/spreadsheet.mjs"))),
    htmlSha256: hash(await readFile(join(root, "dist/spreadsheet.html"))),
    visibleRows, viewport, seed: REPLAY_SEED, warmSamples, preconditionReplays: 3,
    units: "milliseconds except published", sampler: "serial JS/Wasm paired rotation",
  }, cases }, null, 2));
} finally {
  if (browser) await browser.close();
  await server.close();
}

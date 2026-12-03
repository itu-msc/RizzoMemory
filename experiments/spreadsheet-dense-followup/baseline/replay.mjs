// Adapted from ../../web-research-evaluation/spreadsheet/replay.mjs.
// Run from a disposable archive's web/bench directory (see run.sh).
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { dirname, join } from "node:path";
import { availableParallelism, cpus, release, totalmem } from "node:os";
import { fileURLToPath } from "node:url";
import { createWorkbook } from "../src/spreadsheet/store.js";
import { loadNodeWasm } from "../tests/spreadsheet-core.mjs";
import { createOracle, DETACHED, makeTrace, MAX_BATCH, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, WIDTH } from "../src/spreadsheet/workbook.js";

const self = fileURLToPath(import.meta.url);
const web = dirname(dirname(self));
const scratch = dirname(dirname(web));
const names = (process.env.SHEET_MODES ?? "js,published-scan,published-ready,lean-ready,candidate-default-scan,lean-scan,lean-delta,lean-ready-no-ho,lean-ready-no-dest").split(",");
assert.equal(new Set(names).size, names.length);
assert.ok(names.includes("js"), "Include the JS control");
const modeExpectations = {
  "published-scan": [null, null], "published-ready": [4, 0], "lean-ready": [4, 11],
  "candidate-default-scan": [0, 0], "lean-scan": [0, 1], "lean-delta": [3, 9],
  "lean-ready-no-ho": [4, 11], "lean-ready-no-dest": [4, 10],
};
const selectedRows = (process.env.SHEET_ROWS ?? SIZES.join(",")).split(",").map(Number);
const selectedScenarios = (process.env.SHEET_SCENARIOS ?? SCENARIOS.join(",")).split(",");
assert.ok(selectedRows.every(rows => SIZES.includes(rows)));
assert.ok(selectedScenarios.every(scenario => SCENARIOS.includes(scenario)));
const visibleRows = 12;
const projectionWords = visibleRows * WIDTH;
const sha = value => createHash("sha256").update(value).digest("hex");
const hashWords = (hash, words) => hash.update(Buffer.from(Int32Array.from(words).buffer));
function trace(rows, scenario) {
  return makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
}
function resetBatches(rows, batches) {
  const touched = new Map();
  for (const batch of batches) for (const action of batch) touched.set(action[0] * rows + action[1], action);
  const edits = [];
  for (const [kind, row, final] of touched.values()) {
    const original = kind === 0 ? row % 31 : kind === 1 ? -(row % 17) : 0;
    if (final !== original) edits.push([kind, row, original]);
  }
  const resets = [];
  for (let i = 0; i < edits.length; i += MAX_BATCH) resets.push(edits.slice(i, i + MAX_BATCH));
  return resets;
}

async function load(name, counted = false) {
  if (name === "js") {
    const { createJsEngine } = await import("../src/spreadsheet/js-engine.js");
    return { create: rows => createJsEngine(rows, { instrument: counted }) };
  }
  const { createWasmEngine } = await import("../src/spreadsheet/wasm-engine.js");
  const dir = join(scratch, name, "web/src/generated");
  const wasm = await loadNodeWasm(counted, dir);
  const [scheduler, flags] = modeExpectations[name] ?? JSON.parse(await readFile(join(scratch, name, "mode.json")));
  assert.equal(wasm._sheet_scheduler_mode?.() ?? null, scheduler);
  // Published ready predates experiment_flags.
  if (name !== "published-ready") assert.equal(wasm._sheet_experiment_flags?.() ?? null, flags);
  return { create: rows => createWasmEngine(wasm, rows), wasm };
}

function makeApp(factory, rows) {
  const engine = factory.create(rows);
  return { engine, app: createWorkbook(engine, rows, { start: 0, count: visibleRows }) };
}

async function verifyNode() {
  const results = {};
  for (const counted of [false, true]) {
    const variants = {};
    for (const name of ["js", ...names.filter(name => name !== "js")]) {
      const factory = await load(name, counted);
      const hash = createHash("sha256");
      let events = 0, lifetimes = 0;
      const capacity = [], schedulerIndex = [], counts = [];
      for (const rows of SIZES) for (const scenario of SCENARIOS) for (const individual of [false, true]) {
        const { app, engine } = makeApp(factory, rows);
        const oracle = createOracle(rows);
        const notices = [];
        let actualEffective;
        const apply = engine.apply;
        engine.apply = batch => (actualEffective = apply(batch));
        app.subscribe(words => notices.push(Array.from(words)));
        const all = () => oracle.collect(0, rows);
        let previous = Array.from(all().subarray(0, projectionWords));
        const memory = () => factory.wasm?.HEAP32.buffer.byteLength;
        const started = memory();
        const indexStats = () => {
          const wasm = factory.wasm;
          if (!wasm?._sheet_scheduler_stats_data) return undefined;
          const address = wasm._sheet_scheduler_stats_data() >>> 0;
          const data = new Int32Array(wasm.HEAP32.buffer, address, 7);
          return { liveEdges: data[5], indexBytes: data[6] };
        };
        const startedIndex = indexStats();
        hash.update(`${rows}/${scenario}/${individual}\n`);
        assert.deepEqual(engine.collect(0, rows), all());
        assert.deepEqual(Array.from(app.snapshot()), previous);
        hashWords(hash, all());
        const initialStats = counted ? engine.stats() : null;
        const records = [];
        const counters = ["steps", "scannedNodes", "derivedComputations", "leftComputations",
          "rightComputations", "diamondComputations", "selectedComputations", "childComputations"];
        const formulaCounts = stats => ({
          ...Object.fromEntries(counters.map(key => [key, stats[key]])),
          denseComputations: stats.denseComputations ?? stats.derivedComputations -
            stats.leftComputations - stats.rightComputations - stats.diamondComputations -
            stats.selectedComputations - stats.childComputations,
        });
        let before = counted ? formulaCounts(initialStats) : null;
        for (const batch of trace(rows, scenario).flatMap(batch => individual ? batch.map(action => [action]) : [batch])) {
          const effective = oracle.apply(batch);
          app.apply(batch);
          assert.equal(actualEffective, effective);
          const expected = all();
          assert.deepEqual(engine.collect(0, rows), expected);
          const next = Array.from(expected.subarray(0, projectionWords));
          assert.deepEqual(Array.from(app.snapshot()), next);
          const changed = next.some((word, index) => word !== previous[index]);
          assert.deepEqual(notices, changed ? [next] : []);
          hashWords(hash, [batch.length, ...batch.flat(), effective, Number(changed)]);
          hashWords(hash, engine.collect(0, rows));
          if (counted && !individual) {
            const after = formulaCounts(engine.stats());
            const delta = Object.fromEntries(Object.keys(after).map(key => [key, after[key] - before[key]]));
            assert.ok(Object.values(delta).every(value => Number.isSafeInteger(value) && value >= 0));
            records.push({ batch, effective: actualEffective, published: Number(changed), ...delta });
            before = after;
          }
          previous = next;
          notices.length = 0;
          events++;
        }
        if (counted && !individual) counts.push({rows, scenario,
          initial: formulaCounts(initialStats), batches: records,
          totals: Object.fromEntries(["effective", "published", ...Object.keys(before)].map(key =>
            [key, records.reduce((sum, record) => sum + record[key], 0)]))});
        const finished = memory();
        const finishedIndex = indexStats();
        const live = engine.stats();
        for (const batch of resetBatches(rows, trace(rows, scenario))) app.apply(batch);
        assert.deepEqual(engine.collect(0, rows), createOracle(rows).collect(0, rows));
        assert.deepEqual(app.snapshot(), createOracle(rows).collect(0, visibleRows));
        app.dispose();
        const disposed = engine.stats();
        assert.equal(disposed.liveNodes, 0);
        assert.equal(disposed.attachments, 0);
        if (disposed.liveEdges !== undefined) assert.equal(disposed.liveEdges, 0);
        if (startedIndex) {
          const disposedIndex = indexStats();
          assert.equal(disposedIndex.liveEdges, 0);
          if (!individual) schedulerIndex.push({ rows, scenario, started: startedIndex, finished: finishedIndex, disposed: disposedIndex });
        }
        if (!counted && factory.wasm && !individual) capacity.push({ rows, scenario, started, finished, disposed: memory(), liveNodes: live.liveNodes, attachments: live.attachments });
        lifetimes++;
      }
      const artifact = name === "js"
        ? sha(await readFile(join(web, "src/spreadsheet/js-engine.js")))
        : sha(await readFile(join(scratch, name, "web/src/generated", counted ? "spreadsheet-counted.wasm" : "spreadsheet.wasm")));
      variants[name] = { events, lifetimes, sha256: hash.digest("hex"), artifact, capacity, schedulerIndex, ...(counted ? { counts } : {}) };
      assert.equal(variants[name].sha256, variants.js.sha256);
      assert.equal(variants[name].sha256, "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e");
    }
    results[counted ? "counted" : "production"] = variants;
  }
  console.log(JSON.stringify(results, null, 2));
}

async function verifyBrowser() {
  const { chromium } = await import("@playwright/test");
  const { preview } = await import("vite");
  const server = await preview({ root: web, mode: "production", logLevel: "warn", preview: {
    host: "127.0.0.1", port: 0, strictPort: true, headers: {
      "Cross-Origin-Opener-Policy": "same-origin", "Cross-Origin-Embedder-Policy": "require-corp",
    },
  } });
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  let browser;
  const results = {};
  try {
    browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
    for (const engine of ["js", "wasm"]) {
      const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
      const errors = [], wasmResponses = [];
      page.on("pageerror", error => errors.push(error.message));
      page.on("response", res => { if (new URL(res.url()).pathname.endsWith(".wasm")) wasmResponses.push(res); });
      const response = await page.goto(`${origin}/spreadsheet.html?benchmark=1&engine=${engine}&rows=${SIZES[0]}`);
      assert.ok(response.ok());
      await page.waitForFunction(() => window.spreadsheetBenchmark);
      assert.ok(await page.evaluate(() => crossOriginIsolated));
      const hash = createHash("sha256");
      let batches = 0;
      for (const rows of SIZES) for (const scenario of SCENARIOS) {
        const oracle = createOracle(rows);
        const actions = trace(rows, scenario);
        const actual = await page.evaluate(async ({ engine, rows, actions, detached }) => {
          const app = window.spreadsheetBenchmark;
          if (!await app.reset(engine, rows)) throw Error("Workbook reset failed");
          function state() {
            const dom = Array.from(document.querySelectorAll("#sheet-rows tr")).flatMap(row =>
              Array.from(row.querySelectorAll("td[data-cell]")).map(cell => {
                const value = cell.querySelector("input")?.value ?? cell.textContent;
                return value === "Detached" ? detached : Number(value);
              }));
            const sources = Array.from(document.querySelectorAll("#sheet-rows select"), select => Number(select.value === "B"));
            const children = Array.from(document.querySelectorAll('#sheet-rows input[type="checkbox"]'), input => Number(input.checked));
            return { cells: app.snapshot(), dom, sources, children, global: Number(document.getElementById("global-input").value) };
          }
          const states = [state()];
          for (const batch of actions) {
            app.run([batch]); // Discard timing records; this pass checks only values.
            states.push(state());
          }
          return states;
        }, { engine, rows, actions, detached: DETACHED });
        const flags = { sources: Array(visibleRows).fill(0), children: Array(visibleRows).fill(0), global: 0 };
        hash.update(`${rows}/${scenario}\n`);
        function verify(state) {
          const cells = Array.from(oracle.collect(0, visibleRows));
          assert.deepEqual(state, { cells, dom: cells, ...flags });
          hashWords(hash, [...state.cells, ...state.dom, ...state.sources, ...state.children, state.global]);
        }
        verify(actual[0]);
        for (const [index, batch] of actions.entries()) {
          oracle.apply(batch);
          for (const [kind, row, value] of batch) {
            if (kind === 2) flags.global = value;
            if (row >= visibleRows) continue;
            if (kind === 4) flags.sources[row] = value;
            if (kind === 5) flags.children[row] = value;
          }
          verify(actual[index + 1]);
          batches++;
        }
      }
      assert.deepEqual(errors, []);
      let wasmSha256;
      if (engine === "wasm") {
        assert.equal(wasmResponses.length, 1);
        assert.ok(wasmResponses[0].ok());
        wasmSha256 = sha(await wasmResponses[0].body());
        assert.equal(wasmSha256, sha(await readFile(join(web, "src/generated/spreadsheet.wasm"))));
      } else assert.equal(wasmResponses.length, 0);
      results[engine] = { batches, sha256: hash.digest("hex"), wasmSha256, chromium: browser.version() };
      assert.equal(results[engine].sha256, results.js.sha256);
      assert.equal(results[engine].sha256, "3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31");
      await page.close();
    }
  } finally {
    if (browser) await browser.close();
    await server.close();
  }
  console.log(JSON.stringify(results, null, 2));
}

function summarize(samples) {
  return Object.fromEntries(Object.keys(samples[0]).filter(key => typeof samples[0][key] === "number").map(key => {
    const sorted = samples.map(s => s[key]).sort((a,b) => a-b);
    const mid = Math.floor(sorted.length / 2);
    return [key, { median: sorted.length % 2 ? sorted[mid] : (sorted[mid-1]+sorted[mid])/2,
      p95: sorted[Math.ceil(sorted.length*0.95)-1] }];
  }));
}

function sample(app, batches) {
  const sums = { core: 0, bridge: 0, total: 0 };
  const records = [];
  const started = performance.now();
  for (const batch of batches) {
    const result = app.measure(batch);
    records.push(result);
    for (const key of Object.keys(sums)) sums[key] += result[key];
  }
  return { ...sums, outer: performance.now()-started, batches: records };
}

async function cold(name, rows, scenario) {
  const batch = trace(rows, scenario)[0];
  const start = performance.now();
  const factory = await load(name);
  const loaded = performance.now();
  const { app } = makeApp(factory, rows);
  app.subscribe(() => {});
  const setup = performance.now();
  try {
    const first = app.measure(batch);
    const oracle = createOracle(rows);
    oracle.apply(batch);
    assert.deepEqual(app.snapshot(), oracle.collect(0, visibleRows));
    console.log(JSON.stringify({ load: loaded-start, setup: setup-loaded, firstCore: first.core, firstBridge: first.bridge,
      firstTotal: first.total, throughFirst: setup-start+first.total }));
  } finally { app.dispose(); }
}

async function timeNode(warmSamples, coldSamples) {
  assert.ok(Number.isSafeInteger(warmSamples) && warmSamples >= 1 && warmSamples <= 101);
  assert.ok(Number.isSafeInteger(coldSamples) && coldSamples >= 0 && coldSamples <= 21);
  const startedAt = new Date().toISOString();
  const artifacts = {};
  for (const name of names.filter(name => name !== "js")) {
    artifacts[name] = {};
    for (const part of ["mjs", "wasm"]) {
      artifacts[name][part] = sha(await readFile(join(scratch, name, "web/src/generated", `spreadsheet.${part}`)));
    }
  }
  const verification = JSON.parse(await readFile(process.env.SHEET_VERIFICATION ?? join(scratch, "verification.json")));
  const factories = {};
  for (const name of names) {
    assert.equal(verification.production[name]?.sha256, "99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e");
    const artifact = name === "js" ? sha(await readFile(join(web, "src/spreadsheet/js-engine.js"))) : artifacts[name].wasm;
    assert.equal(verification.production[name]?.artifact, artifact, `Unverified production artifact: ${name}`);
    factories[name] = await load(name);
  }
  const cases = [];
  const order = (index) => [...names.slice(index % names.length), ...names.slice(0,index % names.length)];
  for (const rows of selectedRows) for (const scenario of selectedScenarios) {
    const batches = trace(rows, scenario);
    const resets = resetBatches(rows, batches);
    const oracle = createOracle(rows);
    const initial = Array.from(oracle.collect(0, visibleRows));
    for (const batch of batches) oracle.apply(batch);
    const final = Array.from(oracle.collect(0, visibleRows));
    const engines = Object.fromEntries(names.map(name => [name, { warm: [], cold: [] }]));
    for (let i = 0; i < coldSamples; i++) for (const name of order(cases.length+i)) {
      const child = spawnSync(process.execPath, [self, "cold", name, String(rows), scenario], { encoding: "utf8" });
      assert.equal(child.status, 0, child.stderr);
      engines[name].cold.push(JSON.parse(child.stdout));
    }
    const apps = {};
    try {
      for (const name of names) {
        apps[name] = makeApp(factories[name], rows).app;
        apps[name].subscribe(() => {});
      }
      for (let i = 0; i < 3+warmSamples; i++) for (const name of order(cases.length+i)) {
        const app = apps[name];
        for (const batch of resets) app.apply(batch);
        assert.deepEqual(Array.from(app.snapshot()), initial);
        const result = sample(app, batches);
        assert.deepEqual(Array.from(app.snapshot()), final);
        if (i >= 3) engines[name].warm.push(result);
      }
    } finally { for (const app of Object.values(apps)) app.dispose(); }
    cases.push({ rows, scenario, trace: batches, reset: resets, batches: batches.length, actions: batches.flat().length,
      engines: Object.fromEntries(names.map(name => [name, Object.fromEntries(Object.entries(engines[name]).map(([phase,samples]) =>
        [phase, { samples, summary: samples.length ? summarize(samples) : {} }]))])) });
    console.error(`Measured ${rows}/${scenario}`);
  }
  console.log(JSON.stringify({ metadata: { startedAt, node: process.version, v8: process.versions.v8,
    
    platform: process.platform, release: release(), arch: process.arch, cpu: cpus()[0]?.model,
    logicalCpus: cpus().length, availableParallelism: availableParallelism(), physicalMemoryBytes: totalmem(),
    artifacts, seed: REPLAY_SEED, visibleRows, warmSamples, coldSamples, preconditionReplays: 3, units: "ms",
    names, aggregation: "median and nearest-rank p95" }, cases }, null, 2));
}

const [command, ...args] = process.argv.slice(2);
switch (command) {
  case "verify-node": await verifyNode(); break;
  case "verify-browser": await verifyBrowser(); break;
  case "time-node": await timeNode(Number(args[0] ?? 21), Number(args[1] ?? 7)); break;
  case "cold": await cold(args[0], Number(args[1]), args[2]); break;
  default: throw Error("Unknown command");
}

// Focused derivative of web/bench/todo.mjs. Run from an isolated archive's web/bench.
import { createHash } from "node:crypto";
import { existsSync } from "node:fs";
import { readFile, writeFile } from "node:fs/promises";
import { cpus } from "node:os";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import { chromium } from "@playwright/test";
import { preview, version as viteVersion } from "vite";

const root = fileURLToPath(new URL("../", import.meta.url));
const viewport = { width: 1280, height: 720 };
const storageKey = "rizzo-todos-v1";
const phases = ["update", "transfer", "commit", "persist"];
const { values } = parseArgs({ options: {
  mode: { type: "string", default: "verify" },
  counts: { type: "string", default: "50,500,5000" },
  renderers: { type: "string", default: "dom,react" },
  warmup: { type: "string", default: "8" },
  repetitions: { type: "string" },
  passes: { type: "string", default: "natural" },
  output: { type: "string" },
} });
const { mode } = values;
if (values.output && existsSync(values.output)) throw Error("Output already exists: " + values.output);
if (!["verify", "timing", "startup", "memory"].includes(mode)) throw Error("Invalid mode");
const counts = values.counts.split(",").map(Number);
const renderers = values.renderers.split(",");
const passes = values.passes.split(",");
if (counts.some(n => ![50, 500, 5000].includes(n)) ||
    renderers.some(r => !["dom", "react"].includes(r)) ||
    passes.some(p => !["natural", "geometry"].includes(p))) throw Error("Invalid case");
const warmup = Number(values.warmup);
const repetitions = count => Number(values.repetitions ?? (count === 5000 ? 12 : 30));
if (!Number.isInteger(warmup) || warmup < 0 || counts.some(c =>
  !Number.isInteger(repetitions(c)) || repetitions(c) <= 0 || (warmup + repetitions(c)) % 2)) {
  throw Error("Warmup + repetitions must be a positive, even integer");
}

function seed(count) {
  return { version: 1, nextId: count + 1, filter: 0,
    rows: Array.from({ length: count }, (_, index) => {
      const id = count - index;
      return { id, title: `Sample task ${id}`, completed: id % 2 === 0 };
    }) };
}

// Runs the actual UI activation path in the page, rather than invoking the model
// directly. Timed intervals contain no Playwright calls or correctness assertions.
async function exercise({ expected, timed = false, cycles = 2, warmup = 0, geometry = false, phases, storageKey }) {
  const check = (condition, message) => { if (!condition) throw Error(message); };
  const frame = () => new Promise(requestAnimationFrame);
  const list = document.querySelector(".todo-list");
  const addInput = document.querySelector(".todo-add input");
  const addButton = document.querySelector('.todo-add button[type="submit"]');
  const remainingLabel = document.querySelector("[data-remaining]");
  const filters = [...document.querySelectorAll(".todo-filters button")];
  const count = expected.rows.length;
  const targetId = count === 5000 ? 1 : count / 2;
  const target = list.querySelector(`[data-todo-row="${targetId}"]`);
  const checkbox = target.querySelector('input[type="checkbox"]');
  const title = target.querySelector(".todo-task span");
  const edit = target.querySelector(".todo-actions button");
  const row = expected.rows.find(r => r.id === targetId);
  const liveSignals = window.todoStats().liveSignals;
  const samples = { noop: [], add: [], delete: [], toggle: [], edit: [], filterActive: [], filterAll: [] };
  let actions = 0;

  function checkState() {
    const actual = JSON.parse(localStorage.getItem(storageKey));
    check(JSON.stringify(actual) === JSON.stringify(expected), "Stored state differs from expected state");
    const visible = expected.rows.filter(r => expected.filter === 0 || r.completed === (expected.filter === 2));
    check(list.children.length === visible.length, "Wrong visible row count");
    for (const [index, r] of visible.entries()) {
      const node = list.children[index];
      check(Number(node.dataset.todoRow) === r.id &&
        node.querySelector(".todo-task span").textContent === r.title &&
        node.querySelector('input[type="checkbox"]').checked === r.completed &&
        node.hasAttribute("data-completed") === r.completed, `Wrong rendered row ${r.id}`);
    }
    check(filters.every((button, index) => button.getAttribute("aria-pressed") === String(index === expected.filter)), "Wrong filter");
    check(remainingLabel.textContent === `${expected.rows.filter(r => !r.completed).length} remaining`, "Wrong remaining count");
    const stats = window.todoStats();
    check(stats.summarySubscriptions === 1 && stats.rowSubscriptions === visible.length &&
      stats.liveSignals === liveSignals && liveSignals > 0, "Wrong subscriptions/signals");
    check(document.querySelector(".todo-warning").hidden, "Unexpected storage warning");
  }

  async function sample(action, control, i, type = action) {
    if (!timed) {
      control?.click();
      await frame();
    } else {
      const previous = window.todoLastTiming();
      const firstFrame = await frame();
      const start = performance.now();
      control?.click();
      const syncMs = performance.now() - start;
      await Promise.resolve();
      const microtaskMs = performance.now() - start;
      let geometryMs;
      if (geometry) {
        const before = performance.now();
        list.getBoundingClientRect();
        geometryMs = performance.now() - before;
      }
      const nextFrame = await frame();
      const timing = window.todoLastTiming();
      if (control) check(timing !== previous && timing?.type === type &&
        phases.every(key => Number.isFinite(timing[key])), `Expected fresh ${type} phases`);
      if (i >= warmup) samples[action].push({
        ...(control ? timing : {}), syncMs, microtaskMs, rafMs: nextFrame - firstFrame, geometryMs,
      });
    }
    if (control) actions++;
  }
  const validate = () => { if (!timed) checkState(); };

  check(crossOriginIsolated, "Expected isolated browser context");
  checkState();
  for (let i = 0; i < cycles; i++) await sample("noop", null, i);
  addInput.focus();
  for (let i = 0; i < cycles; i++) {
    const name = `Temporary profiling task ${expected.nextId}`;
    addInput.value = name;
    await sample("add", addButton, i);
    const added = list.firstElementChild;
    check(list.children.length === count + 1 && Number(added.dataset.todoRow) === expected.nextId &&
      added.querySelector(".todo-task span").textContent === name && addInput.value === "", "Add did not render");
    expected.rows.unshift({ id: expected.nextId++, title: name, completed: false });
    validate();
    await sample("delete", added.querySelector(".todo-delete"), i);
    expected.rows.shift();
    check(list.children.length === count && !added.isConnected, "Delete did not render");
    validate();
  }
  addInput.blur();

  for (let i = 0; i < cycles; i++) {
    await sample("toggle", checkbox, i);
    row.completed = !row.completed;
    check(checkbox.checked === row.completed && target.hasAttribute("data-completed") === row.completed, "Toggle did not render");
    validate();
  }
  for (let i = 0; i < cycles; i++) {
    edit.click();
    await frame();
    const editor = target.querySelector(".todo-edit");
    // Always change the title, even when a second pass starts.
    const name = row.title === "Edited profiling task 0" ? "Edited profiling task 1" : "Edited profiling task 0";
    editor.querySelector("input").value = name;
    await sample("edit", editor.querySelector('button[type="submit"]'), i);
    row.title = name;
    check(title.textContent === name && !editor.isConnected, "Edit did not render or close the form");
    validate();
  }
  document.activeElement.blur();
  for (let i = 0; i < cycles; i++) {
    await sample("filterActive", filters[1], i, "filter");
    expected.filter = 1;
    check(list.children.length === count / 2 && filters[1].getAttribute("aria-pressed") === "true", "Active filter did not render");
    validate();
    await sample("filterAll", filters[0], i, "filter");
    expected.filter = 0;
    check(list.children.length === count && filters[0].getAttribute("aria-pressed") === "true", "All filter did not render");
    validate();
  }
  checkState();
  return { expected, targetId, liveSignals, actions, samples: timed ? samples : undefined };
}

async function assertRestored(page, expected) {
  const actual = await page.evaluate(({ storageKey }) => ({
    save: JSON.parse(localStorage.getItem(storageKey)),
    rows: [...document.querySelectorAll("[data-todo-row]")].map(node => ({
      id: Number(node.dataset.todoRow),
      title: node.querySelector(".todo-task span").textContent,
      completed: node.querySelector("input").checked,
    })),
    remaining: document.querySelector("[data-remaining]").textContent,
    filter: [...document.querySelectorAll(".todo-filters button")].findIndex(b => b.getAttribute("aria-pressed") === "true"),
  }), { storageKey });
  if (JSON.stringify(actual.save) !== JSON.stringify(expected) ||
      JSON.stringify(actual.rows) !== JSON.stringify(expected.rows) ||
      actual.filter !== expected.filter || actual.remaining !== `${expected.rows.filter(r => !r.completed).length} remaining`) {
    throw Error("Reload did not restore exact state");
  }
  await page.locator(".todo-add input").fill("After reload");
  await page.locator(".todo-add button").click();
  const stored = await page.evaluate(storageKey => JSON.parse(localStorage.getItem(storageKey)), storageKey);
  if (stored.nextId !== expected.nextId + 1 ||
      stored.rows[0].id !== expected.nextId || stored.rows[0].title !== "After reload" ||
      stored.rows[0].completed !== false ||
      JSON.stringify(stored.rows.slice(1)) !== JSON.stringify(expected.rows)) throw Error("Post-reload ID/state mismatch");
}

async function dispose(page) {
  await page.evaluate(() => {
    window.dispatchEvent(new PageTransitionEvent("pagehide", { persisted: false }));
    if (Object.values(window.todoStats()).some(value => value !== 0) || document.querySelector(".todo-list")) {
      throw Error("Disposal did not release subscriptions, signals and view");
    }
  });
}

async function openPage(browser, origin, count, renderer, { timed = false, startup = false, memory = false } = {}) {
  const page = await browser.newPage({ viewport });
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  await page.addInitScript(({ expected, storageKey, startup }) => {
    if (localStorage.getItem(storageKey) == null) localStorage.setItem(storageKey, JSON.stringify(expected));
    if (startup) {
      const observer = new MutationObserver(() => {
        const root = document.querySelector("#todo");
        if (root && !root.hasAttribute("aria-busy")) {
          performance.mark("todo-ready");
          observer.disconnect();
        }
      });
      observer.observe(document, { attributes: true, childList: true, subtree: true });
    }
  }, { expected: seed(count), storageKey, startup });
  const url = new URL("/todo.html", origin);
  if (renderer === "react") url.searchParams.set("renderer", "react");
  if (timed) url.searchParams.set("profile", "1");
  if (memory) url.searchParams.set("memory", "1");
  await page.goto(url.href);
  await page.locator("#todo:not([aria-busy])").waitFor();
  if (await page.locator("#todo [role=alert]").count()) throw Error(await page.locator("#todo [role=alert]").innerText());
  await page.locator(".todo-add input").waitFor();
  return { page, errors };
}

async function startupCase(browser, origin, count, renderer) {
  const { page, errors } = await openPage(browser, origin, count, renderer, { startup: true });
  try {
    const sample = await page.evaluate(() => {
      const ready = performance.getEntriesByName("todo-ready")[0]?.startTime;
      if (!Number.isFinite(ready)) throw Error("Missing ready mark");
      const navigation = performance.getEntriesByType("navigation")[0];
      return {
        navigationToReadyMs: ready,
        navigationResponseEndMs: navigation.responseEnd,
        resources: performance.getEntriesByType("resource").map(({ name, startTime, responseEnd, decodedBodySize, transferSize }) =>
          ({ name: new URL(name).pathname, startTime, responseEnd, decodedBodySize, transferSize })),
        rows: document.querySelector(".todo-list").children.length,
      };
    });
    if (sample.rows !== count || errors.length) throw Error("Startup did not restore expected rows: " + errors.join("\n"));
    await dispose(page);
    return sample;
  } finally { await page.close(); }
}

async function memoryCase(browser, origin, count, renderer) {
  const { page, errors } = await openPage(browser, origin, count, renderer, { memory: true });
  try {
    const cdp = await page.context().newCDPSession(page);
    async function snapshot() {
      // Run in a separate browser case; never collect GC or memory during timing.
      await cdp.send("HeapProfiler.collectGarbage");
      const js = await cdp.send("Runtime.getHeapUsage");
      const dom = await cdp.send("Memory.getDOMCounters");
      return { ...js, ...dom, wasmCapacityBytes: await page.evaluate(() => window.todoWasmCapacityBytes()) };
    }
    const ready = await snapshot();
    const { actions } = await page.evaluate(exercise, { expected: seed(count), phases, storageKey });
    const afterReplay = await snapshot();
    await dispose(page);
    const afterDispose = await snapshot();
    if (errors.length) throw Error(errors.join("\n"));
    return { actions, ready, afterReplay, afterDispose };
  } finally { await page.close(); }
}

function summarize(samples) {
  return Object.fromEntries(Object.entries(samples).map(([action, list]) => [action,
    Object.fromEntries(Object.keys(list[0]).filter(key => Number.isFinite(list[0][key])).map(key => {
      const sorted = list.map(s => s[key]).sort((a, b) => a - b);
      const i = Math.floor(sorted.length / 2);
      return [key, {
        median: sorted.length % 2 ? sorted[i] : (sorted[i - 1] + sorted[i]) / 2,
        p95: sorted[Math.ceil(sorted.length * .95) - 1], max: sorted.at(-1),
        over16_7ms: sorted.filter(x => x > 16.7).length,
      }];
    }))]));
}

const server = await preview({ root, mode: "production", logLevel: "warn", preview: {
  host: "127.0.0.1", port: 0, strictPort: true,
  headers: { "Cross-Origin-Opener-Policy": "same-origin", "Cross-Origin-Embedder-Policy": "require-corp" },
} });
try {
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const metadata = { mode, chromium: browser.version(), node: process.version, vite: viteVersion,
      cpu: cpus()[0]?.model, viewport, distTodoHtmlSha256: createHash("sha256").update(await readFile(resolve(root, "dist/todo.html"))).digest("hex") };
    const cases = [];
    for (const count of counts) {
      for (const renderer of renderers) {
        if (mode === "startup") {
          const samples = [];
          for (let i = 0; i < repetitions(count); i++) samples.push(await startupCase(browser, origin, count, renderer));
          cases.push({ count, renderer, samples });
        } else if (mode === "memory") {
          cases.push({ count, renderer, ...await memoryCase(browser, origin, count, renderer) });
        } else {
          const timed = mode === "timing";
          for (const pass of timed ? passes : ["verify"]) {
            const { page, errors } = await openPage(browser, origin, count, renderer, { timed });
            try {
              const result = await page.evaluate(exercise, {
                expected: seed(count), timed, cycles: timed ? warmup + repetitions(count) : 2,
                warmup: timed ? warmup : 0, geometry: pass === "geometry", phases, storageKey,
              });
              if (!timed) {
                await page.reload();
                await page.locator("#todo:not([aria-busy])").waitFor();
                await assertRestored(page, result.expected);
              }
              await dispose(page);
              if (errors.length) throw Error(errors.join("\n"));
              const { expected, samples, ...state } = result;
              cases.push({ count, renderer, pass, ...state,
                finalStateSha256: createHash("sha256").update(JSON.stringify(expected)).digest("hex"),
                ...(timed ? { warmup, repetitions: repetitions(count), samples, summary: summarize(samples) } : {}),
              });
            } finally { await page.close(); }
          }
        }
        console.log(`PASS ${mode}: ${count} ${renderer}`);
      }
    }
    if (values.output) await writeFile(values.output, JSON.stringify({ ...metadata, cases }, null, 2) + "\n", { flag: "wx" });
  } finally { await browser.close(); }
} finally { await server.close(); }

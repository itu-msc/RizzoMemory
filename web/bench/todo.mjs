import { createHash } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { cpus } from "node:os";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import { chromium } from "@playwright/test";
import { preview, version as viteVersion } from "vite";

const root = fileURLToPath(new URL("../", import.meta.url));
const viewport = { width: 1280, height: 720 };
const phases = ["update", "transfer", "commit", "persist"];
const frameBudgetMs = 16.7;

// Serve the existing web/dist build. Pass --output to retain every measured sample.
// Runs in the loaded production page, with no Playwright calls between timestamps.
async function profilePage({ count, warmup, repetitions, phases }) {
  const check = (condition, message) => {
    if (!condition) throw new Error(message);
  };
  const frame = () => new Promise(requestAnimationFrame);
  const list = document.querySelector(".todo-list");
  const addInput = document.querySelector(".todo-add input");
  const addButton = document.querySelector('.todo-add button[type="submit"]');
  const remainingLabel = document.querySelector("[data-remaining]");
  const [all, active, completed] = document.querySelectorAll(".todo-filters button");
  const targetId = count === 5000 ? 1 : count / 2;
  const { liveSignals } = window.todoStats();
  let nextId = count + 1;

  function checkStats(expectedRows) {
    const stats = window.todoStats();
    check(stats.summarySubscriptions === 1 && stats.rowSubscriptions === expectedRows &&
      stats.liveSignals === liveSignals, `Unexpected subscriptions or live signals: ${JSON.stringify(stats)}`);
  }

  function checkFilter(activeOnly) {
    const visible = activeOnly ? count / 2 : count;
    check(all.getAttribute("aria-pressed") === String(!activeOnly) &&
      active.getAttribute("aria-pressed") === String(activeOnly) &&
      completed.getAttribute("aria-pressed") === "false", "Incorrect selected filter");
    check(list.children.length === visible, `Expected ${visible} visible tasks`);
    let id = activeOnly ? count - 1 : count;
    for (const row of list.children) {
      if (Number(row.dataset.todoRow) !== id) throw new Error(`Filter expected row ${id}, saw ${row.dataset.todoRow}`);
      id -= activeOnly ? 2 : 1;
    }
    check(remainingLabel.textContent === `${count / 2} remaining`, "Filter changed remaining count");
    checkStats(visible);
  }

  // The geometry pass forces layout. Keep it separate from the natural rAF samples.
  async function measure(control, type, forceLayout) {
    const previous = window.todoLastTiming();
    const firstFrame = await frame();
    const start = performance.now();
    control?.click();
    const syncMs = performance.now() - start;
    // Let microtasks queued by the activation run. This does not wait for paint.
    await Promise.resolve();
    const microtaskMs = performance.now() - start;
    let geometryMs;
    if (forceLayout) {
      const beforeRead = performance.now();
      list.getBoundingClientRect();
      geometryMs = performance.now() - beforeRead;
    }
    const nextFrame = await frame();
    // "commit" includes synchronous DOM updates in the direct view. React only
    // notifies subscribers here and can commit outside this model phase.
    const timing = window.todoLastTiming();
    if (control) {
      check(timing !== previous && timing?.type === type && phases.every((key) => Number.isFinite(timing[key])),
        `Expected fresh ${type} model phases`);
    }
    return { ...(control ? timing : {}), syncMs, microtaskMs, rafMs: nextFrame - firstFrame, geometryMs };
  }

  async function exercise(forceLayout) {
    const samples = { noop: [], add: [], toggle: [], edit: [], filterActive: [], filterAll: [] };
    const cycles = warmup + repetitions;
    const target = list.querySelector(`[data-todo-row="${targetId}"]`);
    const checkbox = target.querySelector('input[type="checkbox"]');
    const title = target.querySelector(".todo-task span");
    const edit = target.querySelector(".todo-actions button");

    async function sample(action, control, i, type = action) {
      const result = await measure(control, type, forceLayout);
      if (i >= warmup) samples[action].push(result);
    }

    for (let i = 0; i < cycles; i++) await sample("noop", null, i);

    addInput.focus();
    for (let i = 0; i < cycles; i++) {
      const name = `Temporary profiling task ${nextId}`;
      addInput.value = name;
      await sample("add", addButton, i);
      const added = list.firstElementChild;
      check(list.children.length === count + 1 && Number(added.dataset.todoRow) === nextId &&
        added.querySelector(".todo-task span").textContent === name && addInput.value === "", "Add did not render");
      nextId++;
      added.querySelector(".todo-delete").click();
      await frame();
      check(list.children.length === count && !added.isConnected, "Add cleanup did not remove the temporary task");
    }
    addInput.blur();

    const initiallyChecked = checkbox.checked;
    check(initiallyChecked === (targetId % 2 === 0), "Incorrect initial target completion");
    for (let i = 0; i < cycles; i++) {
      const checked = !checkbox.checked;
      const remaining = count / 2 + Number(initiallyChecked) - Number(checked);
      await sample("toggle", checkbox, i);
      const rendered = target.hasAttribute("data-completed");
      check(checkbox.checked === checked && rendered === checked && remainingLabel.textContent === `${remaining} remaining`,
        "Toggle did not render");
    }
    check(checkbox.checked === initiallyChecked, "Toggle sequence did not restore completion");

    for (let i = 0; i < cycles; i++) {
      edit.click();
      await frame();
      const editor = target.querySelector(".todo-edit");
      const name = `Edited profiling task ${i % 2}`;
      editor.querySelector("input").value = name;
      await sample("edit", editor.querySelector('button[type="submit"]'), i);
      check(title.textContent === name && !editor.isConnected, "Edit did not render or close the form");
    }
    document.activeElement.blur();

    for (let i = 0; i < cycles; i++) {
      await sample("filterActive", active, i, "filter");
      checkFilter(true);
      await sample("filterAll", all, i, "filter");
      checkFilter(false);
    }
    return samples;
  }

  check(crossOriginIsolated && liveSignals > 0, "Profiling setup failed");
  checkFilter(false);
  await frame();
  const natural = await exercise(false);
  const geometry = await exercise(true);
  window.dispatchEvent(new PageTransitionEvent("pagehide", { persisted: false }));
  check(Object.values(window.todoStats()).every((value) => value === 0) && !list.isConnected, "Disposal did not release the app");
  return { targetId, liveSignals, natural, geometry };
}

function summarize(values) {
  const sorted = values.toSorted((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return {
    median: sorted.length % 2 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2,
    p95: sorted[Math.ceil(sorted.length * 0.95) - 1],
    max: sorted.at(-1),
    overBudget: sorted.filter((value) => value > frameBudgetMs).length,
  };
}

async function runCase(browser, origin, count, renderer) {
  const page = await browser.newPage({ viewport });
  const warmup = 8;
  const repetitions = count === 5000 ? 12 : 30;
  const errors = [];
  page.on("pageerror", (error) => errors.push(error.message));
  try {
    await page.addInitScript((size) => {
      const rows = Array.from({ length: size }, (_, index) => {
        const id = size - index;
        return { id, title: `Sample task ${id}`, completed: id % 2 === 0 };
      });
      localStorage.setItem("rizzo-todos-v1", JSON.stringify({ version: 1, nextId: size + 1, filter: 0, rows }));
    }, count);
    const path = `/todo.html?profile=1${renderer === "react" ? "&renderer=react" : ""}`;
    await page.goto(origin + path);
    await page.locator("#todo:not([aria-busy])").waitFor();
    const loadError = await page.locator("#todo [role=alert]").allTextContents();
    if (loadError.length) throw new Error(loadError.join("\n"));
    const { natural, geometry, targetId, liveSignals } = await page.evaluate(profilePage,
      { count, warmup, repetitions, phases });
    if (errors.length) throw new Error(errors.join("\n"));
    const durationMetrics = [...phases, "syncMs", "microtaskMs", "rafMs"];
    const summary = Object.fromEntries(Object.entries(natural).map(([action, samples]) => [action, {
      ...Object.fromEntries(durationMetrics.filter((key) => key in samples[0])
        .map((key) => [key, summarize(samples.map((sample) => sample[key]))])),
      geometryMs: summarize(geometry[action].map((sample) => sample.geometryMs)),
    }]));
    const format = (stats) => stats ? `${stats.median.toFixed(3)} / ${stats.p95.toFixed(3)}` : "";
    console.log(`\n${count} tasks, ${renderer}, ${repetitions} samples per action per pass`);
    console.table(Object.entries(summary).map(([action, stats]) => ({
      action,
      ...Object.fromEntries([...phases, "syncMs", "microtaskMs", "geometryMs", "rafMs"]
        .map((key) => [key, format(stats[key])])),
      "wall >16.7ms": stats.microtaskMs.overBudget,
    })));
    return { count, renderer, path, warmup, repetitions, targetId, liveSignals, summary, natural, geometry };
  } finally {
    await page.close();
  }
}

const { values } = parseArgs({ options: { output: { type: "string" } } });
const entry = await readFile(resolve(root, "dist/todo.html"));
const server = await preview({ root, mode: "production", logLevel: "warn", preview: {
  host: "127.0.0.1",
  port: 0,
  strictPort: true,
  headers: {
    "Cross-Origin-Opener-Policy": "same-origin",
    "Cross-Origin-Embedder-Policy": "require-corp",
  },
} });
try {
  const origin = `http://127.0.0.1:${server.httpServer.address().port}`;
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const metadata = {
      startedAt: new Date().toISOString(), chromium: browser.version(), vite: viteVersion, node: process.version,
      platform: process.platform, arch: process.arch, cpu: cpus()[0]?.model, viewport, frameBudgetMs,
      distTodoHtmlSha256: createHash("sha256").update(entry).digest("hex"), crossOriginIsolated: true,
    };
    const cases = [];
    for (const count of [50, 500, 5000]) {
      const renderers = count === 500 ? ["react", "dom"] : ["dom", "react"];
      for (const renderer of renderers) cases.push(await runCase(browser, origin, count, renderer));
    }
    if (values.output) {
      await writeFile(values.output, JSON.stringify({ ...metadata, cases }, null, 2) + "\n");
      console.log(`Raw samples written to ${resolve(values.output)}`);
    }
  } finally {
    await browser.close();
  }
} finally {
  await server.close();
}

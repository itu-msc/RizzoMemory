import { createHash } from "node:crypto";
import { mkdir, mkdtemp, readFile, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";

const benchDir = fileURLToPath(new URL(".", import.meta.url));
const webDir = resolve(benchDir, "..");
const phases = ["wasmMs", "snapshotMs", "rendererMs"];
const viewport = { width: 1280, height: 720 };

function parseCount(name, value, minimum) {
  const count = Number(value);
  if (!/^\d+$/.test(value) || !Number.isSafeInteger(count) || count < minimum) {
    throw new Error(`--${name} must be an integer of at least ${minimum}.`);
  }
  return count;
}

async function stage(root, baseline) {
  const files = {
    "index.html": join(benchDir, "index.html"),
    "case.js": join(benchDir, "case.js"),
    "package.json": join(webDir, "package.json"),
    "src/dom-view.js": join(webDir, "src/dom-view.js"),
    "src/react-view.js": join(webDir, "src/react-view.js"),
    "src/style.css": join(webDir, "src/style.css"),
  };
  for (const [variant, source] of [["baseline", baseline], ["current", webDir]]) {
    for (const file of ["src/model.js", "src/generated/rizzo.mjs", "src/generated/rizzo.wasm"]) {
      files[`${variant}/${file}`] = join(source, file);
    }
  }

  await symlink(join(webDir, "node_modules"), join(root, "node_modules"), "dir");
  const hashes = {};
  for (const [name, source] of Object.entries(files)) {
    const data = await readFile(source);
    const destination = join(root, name);
    await mkdir(dirname(destination), { recursive: true });
    await writeFile(destination, data);
    hashes[name] = createHash("sha256").update(data).digest("hex");
  }
  return hashes;
}

function summarize(samples, repetitions) {
  return Object.fromEntries(Object.entries(samples).map(([action, entries]) => {
    if (entries.length !== repetitions) throw new Error(`Missing repetitions for ${action}.`);
    const summary = Object.fromEntries(phases.map((phase) => {
      const sorted = entries.map((sample) => sample[phase]).sort((a, b) => a - b);
      const middle = Math.floor(sorted.length / 2);
      return [phase, {
        n: sorted.length,
        medianMs: (sorted[Math.floor((sorted.length - 1) / 2)] + sorted[middle]) / 2,
        p95Ms: sorted[Math.ceil(sorted.length * 0.95) - 1],
      }];
    }));
    return [action, summary];
  }));
}

async function runCase(browser, url, cell, warmup, repetitions) {
  const page = await browser.newPage({ viewport });
  const pageErrors = [];
  page.on("pageerror", (error) => pageErrors.push(error));
  try {
    await page.goto(url);
    let reactVersion;
    let samples;
    try {
      reactVersion = await page.evaluate((options) => window.startBenchmark(options), cell);
      await page.evaluate((count) => window.benchmark.runCycles(count, false), warmup);
      const beforeEdit = Math.floor(repetitions / 2);
      await page.evaluate((count) => window.benchmark.runCycles(count, true), beforeEdit);

      const text = "Edited during the benchmark";
      await page.locator("#host li").nth(1).locator("input").pressSequentially(text);
      await page.evaluate((value) => window.benchmark.checkFocusedReorder(value), text);

      await page.evaluate((count) => window.benchmark.runCycles(count, true), repetitions - beforeEdit);
      samples = await page.evaluate(() => window.benchmark.result());
    } finally {
      await page.evaluate(() => window.benchmark?.finish());
    }
    if (pageErrors.length) throw pageErrors[0];
    return { ...cell, reactVersion, summary: summarize(samples, repetitions), samples };
  } catch (error) {
    throw new Error(`${cell.rows} rows, ${cell.variant} ${cell.renderer}: ${pageErrors[0] ?? error}`, { cause: error });
  } finally {
    await page.close();
  }
}

async function collect(chromium, url, warmup, repetitions) {
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const cases = [];
    const order = [["baseline", "dom"], ["current", "dom"], ["current", "react"], ["baseline", "react"]];
    for (const [index, rows] of [100, 1000, 5000].entries()) {
      const cells = index % 2 === 0 ? order : order.toReversed();
      for (const [variant, renderer] of cells) {
        console.log(`${rows} rows, ${variant} ${renderer}`);
        const result = await runCase(browser, url, { rows, variant, renderer }, warmup, repetitions);
        cases.push(result);
        console.table(Object.entries(result.summary).map(([action, summary]) => ({
          action,
          n: summary.wasmMs.n,
          ...Object.fromEntries(phases.flatMap((phase) => [
            [`${phase} median`, summary[phase].medianMs.toFixed(3)],
            [`${phase} p95`, summary[phase].p95Ms.toFixed(3)],
          ])),
        })));
      }
    }
    return { browserVersion: browser.version(), cases };
  } finally {
    await browser.close();
  }
}

async function main() {
  const { values } = parseArgs({ options: {
    baseline: { type: "string" },
    output: { type: "string" },
    warmup: { type: "string", default: "5" },
    repetitions: { type: "string", default: "30" },
    help: { type: "boolean" },
  } });
  const usage = "Usage: node web/bench/run.mjs --baseline <baseline-web-dir> --output <results.json> [--warmup 5] [--repetitions 30]";
  if (values.help) {
    console.log(usage);
    return;
  }
  if (!values.baseline || !values.output) throw new Error(usage);
  const warmup = parseCount("warmup", values.warmup, 0);
  const repetitions = parseCount("repetitions", values.repetitions, 1);
  const startedAt = new Date().toISOString();
  process.env.NODE_ENV = "production";
  const [{ build, preview, version: viteVersion }, { chromium }] = await Promise.all([
    import("vite"),
    import("@playwright/test"),
  ]);
  const root = await mkdtemp(join(tmpdir(), "rizzo-web-bench-"));
  try {
    const inputsSha256 = await stage(root, resolve(values.baseline));
    const config = { root, configFile: false, mode: "production", logLevel: "warn" };
    await build({ ...config, build: { assetsInlineLimit: 0 } });
    const server = await preview({ ...config, preview: {
      host: "127.0.0.1",
      port: 0,
      strictPort: true,
      headers: {
        "Cross-Origin-Opener-Policy": "same-origin",
        "Cross-Origin-Embedder-Policy": "require-corp",
      },
    } });
    try {
      const { port } = server.httpServer.address();
      const results = await collect(chromium, `http://127.0.0.1:${port}/`, warmup, repetitions);
      const output = resolve(values.output);
      await writeFile(output, JSON.stringify({
        startedAt,
        warmup,
        repetitions,
        viewport,
        nodeVersion: process.version,
        platform: process.platform,
        arch: process.arch,
        viteVersion,
        inputsSha256,
        ...results,
      }, null, 2) + "\n");
      console.log(`Wrote ${output}`);
    } finally {
      await server.close();
    }
  } finally {
    await rm(root, { recursive: true, force: true });
  }
}

try {
  await main();
} catch (error) {
  console.error(error);
  process.exitCode = 1;
}

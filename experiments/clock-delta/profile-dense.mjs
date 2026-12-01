import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { Session } from "node:inspector/promises";
import { join } from "node:path";
import { createWorkbook } from "../../web/src/spreadsheet/store.js";
import { createWasmEngine } from "../../web/src/spreadsheet/wasm-engine.js";
import { makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED } from "../../web/src/spreadsheet/workbook.js";
import { loadNodeWasm } from "../../web/tests/spreadsheet-core.mjs";

const [namedDir, productionDir, output] = process.argv.slice(2);
if (!output) throw new Error("Usage: node profile-dense.mjs NAMED_WASM_DIR PRODUCTION_WASM_DIR PROFILE_JSON");

function standardSectionsHash(wasm) {
  const hash = createHash("sha256").update(wasm.subarray(0, 8));
  let end = 8;
  while (end < wasm.length) {
    const start = end;
    const id = wasm[end++];
    let length = 0;
    let shift = 0;
    let byte;
    do {
      byte = wasm[end++];
      length += (byte & 127) * 2 ** shift;
      shift += 7;
    } while (byte & 128);
    const headerEnd = end;
    end += length;
    assert.ok(end <= wasm.length);
    if (id === 11) {
      // The generated C path in a diagnostic includes the build helper's temporary suffix.
      hash.update(wasm.subarray(start, headerEnd));
      hash.update(wasm.subarray(headerEnd, end).toString("latin1").replace(
        /(rizzo-clock-delta-build\.)[A-Za-z0-9]{6}(\/c-[a-z-]+\/spreadsheet\.c)/g,
        "$1XXXXXX$2",
      ), "latin1");
    } else if (id !== 0) {
      hash.update(wasm.subarray(start, end));
    }
  }
  return hash.digest("hex");
}

const wasm = await loadNodeWasm(false, namedDir);
const standardHashes = await Promise.all([namedDir, productionDir].map(async (dir) =>
  standardSectionsHash(await readFile(join(dir, "spreadsheet.wasm"))),
));
assert.equal(...standardHashes, "The profile build must match production after normalizing diagnostic paths");
const rows = 1280;
const trace = makeTrace(rows, "dense", REPLAY_BATCH_COUNTS.dense, REPLAY_SEED);
const app = createWorkbook(createWasmEngine(wasm, rows), rows);
app.subscribe(() => {});
const initial = app.snapshot().slice();

function replay() {
  for (const batch of trace) app.apply(batch);
  app.apply([[2, 0, 0]]);
}

const samplingIntervalUs = 100;
const workloadMs = 1800;
for (let i = 0; i < 64; i++) replay();
const session = new Session();
session.connect();
try {
  await session.post("Profiler.enable");
  await session.post("Profiler.setSamplingInterval", { interval: samplingIntervalUs });
  await session.post("Profiler.start");
  const start = performance.now();
  let replays = 0;
  do {
    replay();
    replays++;
  } while (performance.now() - start < workloadMs);
  const { profile } = await session.post("Profiler.stop");
  assert.deepEqual(app.snapshot(), initial);

  const frames = new Map(profile.nodes.map(({ id, callFrame }) =>
    [id, callFrame.functionName || callFrame.url || "(anonymous)"],
  ));
  const leaves = new Map();
  for (const id of profile.samples) {
    const frame = frames.get(id);
    leaves.set(frame, (leaves.get(frame) ?? 0) + 1);
  }
  const leafSamples = Object.fromEntries([...leaves].sort((a, b) => b[1] - a[1]));
  const metadata = { node: process.version, rows, replays, workloadMs, samplingIntervalUs, standardHashes, leafSamples };
  await writeFile(output, JSON.stringify({ metadata, profile }) + "\n");
  console.table(Object.entries(leafSamples).slice(0, 12).map(([frame, samples]) => ({ frame, samples })));
} finally {
  session.disconnect();
  app.dispose();
}

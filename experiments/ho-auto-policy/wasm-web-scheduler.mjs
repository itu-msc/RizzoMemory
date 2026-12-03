import assert from "node:assert/strict";
import { loadNodeWasm } from "../../web/tests/spreadsheet-core.mjs";
import { createWasmEngine } from "../../web/src/spreadsheet/wasm-engine.js";

const directory = process.argv[2];
for (const instrument of [false, true]) {
  const wasm = await loadNodeWasm(instrument, directory);
  assert.equal(wasm._sheet_scheduler_mode(), 4);
  const scheduler = () => Array.from(new Int32Array(
    wasm.HEAP32.buffer, wasm._sheet_scheduler_stats_data() >>> 0, 7));
  if (instrument) assert.equal(typeof wasm._sheet_scheduler_stats_data, "function");
  else assert.equal(typeof wasm._sheet_scheduler_stats_data, "undefined");
  let lifetimes = 0;
  for (const rows of [128, 1280]) {
    for (let run = 0; run < 3; run++) {
      const app = createWasmEngine(wasm, rows);
      if (instrument) assert.ok(scheduler()[5] > 0);
      for (const batch of [[[5, 0, 1]], [[0, 0, 8], [4, 0, 1]], [[1, 0, 9]], [[5, 0, 0]]]) {
        assert.ok(app.apply(batch) > 0);
      }
      app.dispose();
      app.dispose();
      assert.equal(app.stats().liveNodes, 0);
      assert.equal(app.stats().attachments, 0);
      if (instrument) assert.equal(scheduler()[5], 0);
      lifetimes++;
    }
  }
  console.log(JSON.stringify({ instrument, schedulerMode: wasm._sheet_scheduler_mode(), lifetimes, finalStats: instrument ? scheduler() : appStats(wasm) }));
}
function appStats(wasm) {
  return Array.from(new Int32Array(wasm.HEAP32.buffer, wasm._sheet_stats_data() >>> 0, 10));
}

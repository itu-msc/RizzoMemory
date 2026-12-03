// Generate fixtures from the independent workbook oracle, without loading an engine.
import assert from "node:assert/strict";
import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
const [web, output] = process.argv.slice(2);
const { createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED, SCENARIOS, SIZES, MAX_BATCH } =
  await import(pathToFileURL(join(web, "src/spreadsheet/workbook.js")));
for (const rows of SIZES) for (const scenario of SCENARIOS) {
  const oracle = createOracle(rows);
  const trace = makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
  const initial = oracle.collect(0, rows);
  const words = [rows, trace.length, ...initial];
  const touched = new Map();
  const append = batch => {
    const effective = oracle.apply(batch);
    words.push(batch.length, effective, ...batch.flat(), ...oracle.collect(0, rows));
  };
  for (const batch of trace) {
    append(batch);
    for (const action of batch) touched.set(action[0] * rows + action[1], action);
  }
  const edits = [];
  for (const [kind, row, final] of touched.values()) {
    const original = kind === 0 ? row % 31 : kind === 1 ? -(row % 17) : 0;
    if (original !== final) edits.push([kind, row, original]);
  }
  const resets = [];
  for (let i = 0; i < edits.length; i += MAX_BATCH) resets.push(edits.slice(i, i + MAX_BATCH));
  words.push(resets.length);
  for (const batch of resets) append(batch);
  assert.deepEqual(oracle.collect(0, rows), initial);
  const buffer = Buffer.alloc(words.length * 4);
  words.forEach((word, i) => buffer.writeInt32LE(word, i * 4));
  writeFileSync(join(output, `${rows}-${scenario}.bin`), buffer, { flag: "wx" });
}

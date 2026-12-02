import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
const [file, modeStr, destinationStr] = process.argv.slice(2);
const url = pathToFileURL(resolve(file));
const { default: create } = await import(url);
const m = await create({ wasmBinary: await readFile(new URL(url.href.replace(/\.mjs$/, '.wasm'))) });
const mode = +modeStr, destination = +destinationStr;
assert.equal(m._scheduler_mode(), mode);
assert.equal(m._destination_mode(), destination);
assert.equal(m._destination_attempts(), 0n);
assert.equal(m._destination_hits(), 0n);
m._web_start();
let total = 0n;
for (let i=1; i<=100; i++) {
  const delta = i % 2 === 0 ? -i : i;
  m._web_step(delta);
  total += BigInt(delta);
  assert.equal(m._web_total(), total);
  assert.equal(m._web_doubled(), total * 2n);
}
const result = { mode, destination, total: String(total), doubled: String(m._web_doubled()), attempts: String(m._destination_attempts()), hits: String(m._destination_hits()), liveBeforeDispose: m._web_heap_size() };
m._web_dispose();
assert.equal(m._web_heap_size(), 0);
assert.equal(m._destination_attempts(), destination ? 400n : 0n);
assert.equal(m._destination_hits(), destination ? 400n : 0n);
console.log(JSON.stringify(result));

import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const moduleUrl = process.argv[2]
  ? pathToFileURL(resolve(process.argv[2]))
  : new URL("../src/generated/rizzo.mjs", import.meta.url);
const binaryUrl = new URL(moduleUrl.href.replace(/\.mjs$/, ".wasm"));
const { default: createModule } = await import(moduleUrl);
const wasm = await createModule({ wasmBinary: await readFile(binaryUrl) });
assert.equal(wasm._web_heap_size(), 0);

function assertKeys(expected) {
  assert.equal(wasm._web_list_size(), expected.length);
  for (const [index, key] of expected.entries()) {
    assert.equal(wasm._web_list_key(index), key);
  }
  assert.equal(wasm._web_list_key(-1), 0n);
  assert.equal(wasm._web_list_key(expected.length), 0n);
  assert.equal(wasm._web_list_key(2147483647), 0n);
}

const initialKeys = [1n, 2n, 3n];
const listTransitions = [
  [0, initialKeys],
  [17, initialKeys],
  [1, [4n, 1n, 2n, 3n]],
  [2, [3n, 2n, 1n, 4n]],
  [3, [2n, 1n, 4n]],
  [1, [5n, 2n, 1n, 4n]],
  [3, [2n, 1n, 4n]],
  [1, [6n, 2n, 1n, 4n]],
  [3, [2n, 1n, 4n]],
  [3, [1n, 4n]],
  [3, [4n]],
  [3, []],
  [3, []],
  [2, []],
  [-1, []],
  [1, [7n]],
  [2, [7n]],
  [3, []],
  [1, [8n]],
];

const lifetimes = 10;
const updatesPerLifetime = 2048;
assertKeys([]);
for (let run = 0; run < lifetimes; run++) {
  wasm._web_start();
  assert.equal(wasm._web_total(), 0n);
  assert.equal(wasm._web_doubled(), 0n);
  assertKeys(initialKeys);
  const liveSignals = wasm._web_heap_size();
  assert.ok(liveSignals > 0);
  let total = 0n;
  for (let tick = 0; tick < updatesPerLifetime; tick++) {
    const delta = tick % 2 === 0 ? 2147483647 : -2147483648;
    wasm._web_step(delta);
    total += BigInt(delta);
    assert.equal(wasm._web_total(), total);
    assert.equal(wasm._web_doubled(), total * 2n);
    assert.equal(wasm._web_heap_size(), liveSignals);
  }
  assertKeys(initialKeys);

  for (const [op, keys] of listTransitions) {
    wasm._web_list_step(op);
    assertKeys(keys);
    assert.equal(wasm._web_total(), total);
    assert.equal(wasm._web_doubled(), total * 2n);
    assert.equal(wasm._web_heap_size(), liveSignals);
  }

  wasm._web_start();
  assert.equal(wasm._web_total(), total);
  assertKeys(listTransitions.at(-1)[1]);
  wasm._web_dispose();
  wasm._web_dispose();
  wasm._web_step(77);
  wasm._web_list_step(1);
  assertKeys([]);
  assert.equal(wasm._web_heap_size(), 0);
}

const signedUpdates = (lifetimes * updatesPerLifetime).toLocaleString("en-US");
const listUpdates = lifetimes * listTransitions.length;
console.log(`Wasm ABI passed ${signedUpdates} signed updates and ${listUpdates} list steps across ${lifetimes} model lifetimes.`);

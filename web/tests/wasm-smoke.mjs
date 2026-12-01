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
  const count = wasm._web_list_snapshot();
  assert.equal(count, expected.length);
  const address = wasm._web_list_snapshot_data() >>> 0;
  if (count === 0) {
    assert.equal(address, 0);
  } else {
    assert.ok(address > 0);
    assert.equal(address % BigInt64Array.BYTES_PER_ELEMENT, 0);
    assert.deepEqual(Array.from(new BigInt64Array(wasm.HEAPU8.buffer, address, count)), expected);
  }
  return address;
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
  assert.equal(wasm._web_list_snapshot_data(), 0);
  wasm._web_dispose();
  wasm._web_step(77);
  wasm._web_list_step(1);
  assertKeys([]);
  assert.equal(wasm._web_heap_size(), 0);
}

wasm._web_start();
assertKeys(initialKeys);
const prepends = 1024;
for (let index = 0; index < prepends; index++) {
  wasm._web_list_step(1);
}
const grownKeys = Array.from({ length: prepends }, (_, index) => BigInt(prepends + 3 - index));
grownKeys.push(...initialKeys);
const grownAddress = assertKeys(grownKeys);
wasm._web_list_step(2);
assert.equal(assertKeys(grownKeys.reverse()), grownAddress);
wasm._web_list_step(3);
assert.equal(assertKeys(grownKeys.slice(1)), grownAddress);
wasm._web_dispose();
assert.equal(wasm._web_list_snapshot_data(), 0);
assertKeys([]);
assert.equal(wasm._web_heap_size(), 0);

const signedUpdates = (lifetimes * updatesPerLifetime).toLocaleString("en-US");
const listUpdates = lifetimes * listTransitions.length;
console.log(`Wasm ABI passed ${signedUpdates} signed updates and ${listUpdates} list steps across ${lifetimes} model lifetimes, plus snapshot growth to ${grownKeys.length} keys.`);

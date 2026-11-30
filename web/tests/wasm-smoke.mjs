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

for (let run = 0; run < 10; run++) {
  wasm._web_start();
  assert.equal(wasm._web_total(), 0n);
  assert.equal(wasm._web_doubled(), 0n);
  const liveSignals = wasm._web_heap_size();
  assert.ok(liveSignals > 0);
  let total = 0n;
  for (let tick = 0; tick < 2048; tick++) {
    const delta = tick % 2 === 0 ? 2147483647 : -2147483648;
    wasm._web_step(delta);
    total += BigInt(delta);
    assert.equal(wasm._web_total(), total);
    assert.equal(wasm._web_doubled(), total * 2n);
    assert.equal(wasm._web_heap_size(), liveSignals);
  }
  wasm._web_start();
  assert.equal(wasm._web_total(), total);
  wasm._web_dispose();
  wasm._web_dispose();
  wasm._web_step(77);
  assert.equal(wasm._web_heap_size(), 0);
}

console.log("Wasm ABI passed 20,480 signed updates across 10 model lifetimes.");

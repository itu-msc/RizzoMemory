import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { createWorkbook } from "../src/spreadsheet/store.js";
import { createOracle, DETACHED, makeTrace, SCENARIOS, SIZES, WIDTH } from "../src/spreadsheet/workbook.js";
import { CLOCK_DELTA_BATCH_COUNTS, makeClockDeltaTrace, usesSharedSelector } from "../bench/clock-delta-workloads.mjs";

const defaultWasmDirectory = fileURLToPath(new URL("../src/generated/", import.meta.url));

export async function loadNodeWasm(instrument = false, wasmDirectory = defaultWasmDirectory) {
  const entry = instrument ? "spreadsheet-counted" : "spreadsheet";
  const { default: createModule } = await import(pathToFileURL(join(wasmDirectory, `${entry}.mjs`)));
  return createModule({ wasmBinary: await readFile(join(wasmDirectory, `${entry}.wasm`)) });
}

function assertReleased(engine, label) {
  const { liveNodes, attachments, liveEdges } = engine.stats();
  assert.equal(attachments, 0, `${label}: attachments after dispose`);
  assert.equal(liveNodes, 0, `${label}: live nodes after dispose`);
  if (liveEdges !== undefined) assert.equal(liveEdges, 0, `${label}: live edges after dispose`);
}

function verifyWorkbook(createEngine, rows, label, check, {
  start = 0, sharedSelector = false, observeEvent,
} = {}) {
  const count = Math.min(rows - start, 12);
  const engine = createEngine(rows, sharedSelector);
  let effective;
  const observed = observeEvent ? {
    ...engine,
    apply(batch) {
      effective = engine.apply(batch);
      return effective;
    },
  } : engine;
  const app = createWorkbook(observed, rows, { start, count });
  const oracle = createOracle(rows, { sharedSelector });
  const notices = [];
  const unsubscribe = app.subscribe(snapshot => {
    notices.push(Object.freeze(Array.from(snapshot)));
  });
  let batches = 0;
  assert.equal(app.subscriberCount(), 1, `${label}: active subscriptions`);

  function verifyProjection(expected, context) {
    const projection = expected.subarray(start * WIDTH, (start + count) * WIDTH);
    assert.deepEqual(app.snapshot(), projection, `${context}: visible projection`);
    return Array.from(projection);
  }

  try {
    const expected = oracle.collect(0, rows);
    assert.deepEqual(engine.collect(0, rows), expected, `${label}: initial full workbook`);
    let visible = verifyProjection(expected, `${label}: initial`);
    assert.deepEqual(notices, [], `${label}: notifications before any edits`);
    const invalid = [[0, 0, 9], [2, 1, 3]];
    assert.throws(() => app.apply(invalid), RangeError, `${label}: reject a malformed batch`);
    assert.deepEqual(engine.collect(0, rows), expected, `${label}: rejected batch leaves the graph intact`);
    assert.deepEqual(notices, [], `${label}: rejected batch produces no notifications`);

    check({
      engine,
      apply(batch, name = `batch ${batches + 1}`) {
        const context = `${label}: ${name}`;
        const expectedEffective = oracle.apply(batch);
        app.apply(batch);
        batches++;
        const expected = oracle.collect(0, rows);
        const actual = engine.collect(0, rows);
        assert.deepEqual(actual, expected, `${context}: full workbook`);
        if (observeEvent) {
          assert.equal(effective, expectedEffective, `${context}: effective inputs`);
          observeEvent(batch[0], effective, actual, context);
        }
        const next = verifyProjection(expected, context);
        const changed = next.some((word, index) => word !== visible[index]);
        assert.deepEqual(notices, changed ? [next] : [], `${context}: projection at notification time`);
        visible = next;
        notices.length = 0;
      },
    });

    unsubscribe();
    assert.equal(app.subscriberCount(), 0, `${label}: unsubscribe`);
    app.subscribe(() => {});
    assert.equal(app.subscriberCount(), 1, `${label}: subscription before disposal`);
  } finally {
    app.dispose();
    assert.equal(app.subscriberCount(), 0, `${label}: subscriptions after dispose`);
    assertReleased(engine, label);
  }
  return batches;
}

function checkDiamond({ engine, apply }, watch) {
  const row = 5;
  const otherRow = 6;
  const diamondUpdated = 1 << 4;
  const selectedUpdated = 1 << 5;
  const childUpdated = 1 << 7;
  const branchUpdates = diamondUpdated | selectedUpdated;
  const traceRow = (mask, a, selected = 7 * a + 3, child = DETACHED) =>
    [mask, 5 * a - 1, selected, child];
  function applyDiamond(batch, evaluations, name) {
    const before = watch ? engine.stats().diamondComputations : 0;
    apply(batch, name);
    if (watch) {
      assert.equal(engine.stats().diamondComputations - before, evaluations,
        `${name}: one diamond evaluation per affected row and tick`);
    }
  }

  if (watch) engine.watch(row);

  applyDiamond([[0, row, row], [1, row, -row]], 0, "unchanged inputs");
  if (watch) assert.deepEqual(engine.trace(), new Int32Array(0), "unchanged inputs produce no ticks");

  applyDiamond([[3, 0, 900], [3, 0, -900]], 0, "two disconnected ticks");
  if (watch) {
    assert.deepEqual(engine.trace(), Int32Array.from([...traceRow(0, row), ...traceRow(0, row)]),
      "disconnected ticks publish no watched value");
  }

  applyDiamond([[0, row, 24], [0, row, 24], [0, row, -12], [0, row, row]], 3,
    "transient diamond returns to initial value");
  if (watch) {
    assert.deepEqual(engine.trace(), Int32Array.from([24, -12, row].flatMap(a => traceRow(branchUpdates, a))),
      "each effective tick computes the diamond from both updated branches");
  }

  applyDiamond([[0, otherRow, 40], [0, row, 10], [0, row, 14]], 3, "diamond publishes only the final projection");
  if (watch) {
    const trace = [...traceRow(0, row), ...traceRow(branchUpdates, 10), ...traceRow(branchUpdates, 14)];
    assert.deepEqual(engine.trace(), Int32Array.from(trace), "changes outside the watched row leave its diamond unchanged");
  }

  apply([[5, row, 1]], "attach diamond row child");
  applyDiamond(Array.from({ length: 64 }, (_, index) => [0, row, index % 2 === 0 ? -10000 : 10000]),
    64, "maximum-size batch with signed limits");
  if (watch) {
    const extrema = Array.from({ length: 64 }, (_, index) => {
      const a = index % 2 === 0 ? -10000 : 10000;
      const selected = 7 * a + 3;
      return traceRow(branchUpdates | childUpdated, a, selected, 2 * selected + 1);
    });
    assert.deepEqual(engine.trace(), Int32Array.from(extrema.flat()),
      "the largest batch contains only settled diamonds and children");
    engine.watch(-1);
  }

  apply([[4, row, 1], [4, row, 0], [5, row, 0], [5, row, 1]], "transient switch and detach");
  apply([], "empty batch");
}

function checkBranchAndLifetime({ engine, apply }, instrument) {
  const row = 2;
  const otherRow = 3;
  const initial = engine.stats();
  assert.ok(initial.liveNodes > 0, "workbook owns live graph nodes");
  assert.equal(initial.attachments, 0, "workbook starts with no attachments");

  function statsAt(attachments, liveNodes) {
    const current = engine.stats();
    assert.equal(current.attachments, attachments, "live attachment count");
    assert.equal(current.liveNodes, liveNodes, "live graph nodes plateau at each attachment count");
    if (initial.liveEdges !== undefined) {
      assert.equal(current.liveEdges, initial.liveEdges + attachments, "live dependency edges plateau across churn");
    }
  }

  function assertBranchWork(batch, selected, child, context) {
    const before = engine.stats();
    apply(batch, context);
    if (instrument) {
      const after = engine.stats();
      assert.equal(after.selectedComputations - before.selectedComputations, selected,
        `${context}: selected formula evaluations`);
      assert.equal(after.childComputations - before.childComputations, child,
        `${context}: child formula evaluations`);
    }
  }

  apply([[5, row, 1]], "attach child");
  const oneChild = engine.stats().liveNodes;
  assert.ok(oneChild > initial.liveNodes, "attachment owns a live graph node");
  statsAt(1, oneChild);
  assertBranchWork([[1, row, 17]], 0, 0, "edit unselected B");
  assertBranchWork([[0, row, 8]], 1, 1, "edit selected A");
  assertBranchWork([[4, row, 1]], 1, 1, "switch to B");
  statsAt(1, oneChild);
  assertBranchWork([[0, row, 40]], 0, 0, "edit detached A branch");
  assertBranchWork([[1, row, -15]], 1, 1, "edit selected B");
  assertBranchWork([[4, row, 0]], 1, 1, "switch back to A");
  assertBranchWork([[1, row, 30]], 0, 0, "edit detached B branch");

  apply([[5, otherRow, 1]], "attach second child");
  const twoChildren = engine.stats().liveNodes;
  assert.ok(twoChildren > oneChild, "second attachment owns a live graph node");
  for (let cycle = 0; cycle < 48; cycle++) {
    apply([[5, row, 0], [5, otherRow, 0]], "detach both children");
    statsAt(0, initial.liveNodes);
    assertBranchWork([[0, row, 100 + cycle]], 1, 0, "edit parent of detached child");
    apply([[5, row, 1]], "reattach first child");
    statsAt(1, oneChild);
    apply([[5, row, 1], [5, otherRow, 1]], "reattach second child");
    statsAt(2, twoChildren);
  }
}

function hashWords(hash, words) {
  hash.update(Buffer.from(words.buffer, words.byteOffset, words.byteLength));
}

function observeClockDeltaEvent(wasm, rows, scenario, instrument, hash) {
  hash.update(`${rows}/${scenario}\n`);
  return ([kind, row, value], effective, cells, context) => {
    hashWords(hash, Int32Array.of(kind, row, value, effective));
    hashWords(hash, cells);
    if (instrument) {
      const masks = new Int32Array(wasm.HEAP32.buffer, wasm._sheet_event_updates() >>> 0, rows);
      if (scenario === "stable-dense" || scenario === "high-rewiring") {
        const expectedMask = scenario === "stable-dense" ? 1 << 6 : 1 << 5;
        assert.equal(effective, 1, `${context}: event changes the shared input`);
        assert.ok(masks.every(mask => mask === expectedMask), `${context}: every row updates its expected cell`);
      }
      hashWords(hash, masks);
    }
  };
}

export async function runVerification({
  traceSeed = 0x7725b31f, traceBatches = {}, wasmDirectory, schedulerMode, experimentFlags, clockDelta = false,
} = {}) {
  const { createJsEngine } = await import("../src/spreadsheet/js-engine.js");
  const { createWasmEngine } = await import("../src/spreadsheet/wasm-engine.js");
  const runs = [];
  for (const instrument of [false, true]) {
    // Keep each Wasm module across model lifetimes so teardown must restore its baseline.
    const wasm = await loadNodeWasm(instrument, wasmDirectory);
    if (schedulerMode !== undefined) {
      assert.equal(wasm._sheet_scheduler_mode?.(), schedulerMode, `${wasmDirectory}: scheduler mode`);
      if (experimentFlags !== undefined) {
        assert.equal(wasm._sheet_experiment_flags?.(), experimentFlags, `${wasmDirectory}: experiment flags`);
      }
    }
    if (clockDelta) {
      assert.equal(typeof wasm._sheet_start_shared, "function", `${wasmDirectory}: clock delta workload support`);
      if (instrument) {
        assert.equal(typeof wasm._sheet_event_updates, "function", `${wasmDirectory}: per-event update masks`);
      }
    }
    const engines = [
      ["wasm", (rows, sharedSelector) => createWasmEngine(wasm, rows, { sharedSelector })],
    ];
    if (wasmDirectory === undefined) engines.unshift(["js", rows => createJsEngine(rows, { instrument })]);
    for (const [name, createEngine] of engines) {
      let batches = 0;
      let lifetimes = 0;
      const hash = clockDelta && name === "wasm" ? createHash("sha256") : undefined;
      const scenarios = hash ? [...SCENARIOS, ...Object.keys(CLOCK_DELTA_BATCH_COUNTS)] : SCENARIOS;
      for (const rows of SIZES) {
        const label = `${name}/${instrument ? "counted" : "production"}/${rows}`;
        const verify = (caseName, check, options) => {
          lifetimes++;
          batches += verifyWorkbook(createEngine, rows, `${label}/${caseName}`, check, options);
        };
        verify("diamond-boundary", workbook => checkDiamond(workbook, instrument));
        verify("lifetime", workbook => checkBranchAndLifetime(workbook, instrument));
        for (const scenario of scenarios) {
          const sharedSelector = usesSharedSelector(scenario);
          const extraBatches = CLOCK_DELTA_BATCH_COUNTS[scenario];
          const trace = extraBatches === undefined
            ? makeTrace(rows, scenario, traceBatches[scenario] ?? 48, traceSeed)
            : makeClockDeltaTrace(rows, scenario, extraBatches, traceSeed);
          verify(scenario, ({ apply }) => {
            for (const batch of trace) apply(batch);
          }, {
            sharedSelector,
            start: scenario === "dense" && !(scenario in traceBatches) ? rows - 12 : 0,
          });
          if (wasmDirectory !== undefined) {
            verify(`${scenario}/individual-inputs`, ({ apply }) => {
              for (const batch of trace) {
                for (const input of batch) apply([input]);
              }
            }, {
              sharedSelector,
              observeEvent: hash && observeClockDeltaEvent(wasm, rows, scenario, instrument, hash),
            });
          }
        }
      }
      runs.push({ engine: name, instrument, lifetimes, batches, eventTraceSha256: hash?.digest("hex") });
    }
  }
  return runs;
}

if (process.argv[1] && pathToFileURL(resolve(process.argv[1])).href === import.meta.url) {
  const options = process.argv[2] ? JSON.parse(process.argv[2]) : undefined;
  const runs = await runVerification(options);
  if (process.argv[3] === "--json") {
    console.log(JSON.stringify(runs));
  } else {
    for (const { engine, instrument, lifetimes, batches, eventTraceSha256 } of runs) {
      console.log(`${engine} ${instrument ? "counted" : "production"} passed ${batches} batches across ${lifetimes} lifetimes`);
      if (eventTraceSha256) console.log(`Event trace SHA-256 ${eventTraceSha256}`);
    }
  }
}

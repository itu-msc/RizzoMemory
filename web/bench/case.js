import { version as reactVersion } from "react";
import { flushSync } from "react-dom";
import { mountDomView } from "./src/dom-view.js";
import { mountReactView } from "./src/react-view.js";
import "./src/style.css";
import { createModel as createBaselineModel } from "./baseline/src/model.js";
import createBaselineWasm from "./baseline/src/generated/rizzo.mjs";
import baselineWasmUrl from "./baseline/src/generated/rizzo.wasm?url";
import { createModel as createCurrentModel } from "./current/src/model.js";
import createCurrentWasm from "./current/src/generated/rizzo.mjs";
import currentWasmUrl from "./current/src/generated/rizzo.wasm?url";

const variants = {
  baseline: [createBaselineModel, createBaselineWasm, baselineWasmUrl],
  current: [createCurrentModel, createCurrentWasm, currentWasmUrl],
};
const renderers = { dom: mountDomView, react: mountReactView };

function check(condition, message) {
  if (!condition) throw new Error(message);
}

check(import.meta.env.PROD && reactVersion.startsWith("19."), "Expected a production React 19 build.");
check(window.crossOriginIsolated, "Expected cross-origin isolation for the browser clock.");

window.startBenchmark = async ({ variant, renderer, rows }) => {
  const [createModel, createWasm, wasmUrl] = variants[variant];
  const wasm = await createWasm({
    locateFile: (path, prefix) => path.endsWith(".wasm") ? wasmUrl : prefix + path,
  });
  let activeSample;
  for (const name of ["_web_step", "_web_list_step"]) {
    const step = wasm[name];
    wasm[name] = (operation) => {
      if (!activeSample) return step(operation);
      check(activeSample.wasmStart === undefined, "An action called more than one Wasm step.");
      activeSample.wasmStart = performance.now();
      const result = step(operation);
      activeSample.wasmEnd = performance.now();
      return result;
    };
  }

  let subscriberCount = 0;
  const model = createModel(wasm, (count) => { subscriberCount = count; });
  const unsubscribe = model.subscribe(() => {
    if (!activeSample) return;
    const notified = performance.now();
    check(activeSample.notified === undefined, "An action notified more than once.");
    activeSample.notified = notified;
  });

  const host = document.querySelector("#host");
  const dispatch = {
    increment: () => model.dispatch([1]),
    reverse: () => model.dispatchList([2]),
    insert: () => model.dispatchList([1]),
    delete: () => model.dispatchList([3]),
  };
  const samples = { increment: [], reverse: [], insert: [], delete: [] };
  const expectedKeys = Array.from({ length: rows - 3 }, (_, index) => String(rows - index));
  expectedKeys.push("1", "2", "3");
  let nextKey = rows + 1;
  let total = 0;
  let publications = 1;
  let unmount;
  let list;

  function update(action, collect = false) {
    let returned;
    const sample = collect ? {} : undefined;
    activeSample = sample;
    try {
      flushSync(dispatch[action]);
      if (sample) returned = performance.now();
    } finally {
      activeSample = undefined;
    }
    if (sample) {
      const { wasmStart, wasmEnd, notified } = sample;
      check(wasmStart <= wasmEnd && wasmEnd <= notified && notified <= returned,
        `Invalid timing boundaries for ${action}.`);
      samples[action].push({
        wasmMs: wasmEnd - wasmStart,
        snapshotMs: notified - wasmEnd,
        rendererMs: returned - notified,
      });
    }

    publications++;
    switch (action) {
      case "increment": total++; break;
      case "reverse": expectedKeys.reverse(); break;
      case "insert": expectedKeys.unshift(String(nextKey++)); break;
      case "delete": expectedKeys.shift(); break;
    }
  }

  window.benchmark = {
    async runCycles(count, collect) {
      for (let index = 0; index < count; index++) {
        await new Promise((resolve) => requestAnimationFrame(resolve));
        update("increment", collect);
        update("reverse", collect);
        update("insert", collect);
        update("delete");
        update("delete", collect);
        update("insert");
      }
    },
    checkFocusedReorder(value) {
      const row = list.children[1];
      const input = row.querySelector("input");
      check(document.activeElement === input && input.value === value, "The keyboard edit did not reach the row.");
      update("reverse");
      check(list.children[rows - 2] === row && row.querySelector("input") === input,
        "The reordered row or input lost its identity.");
      check(document.activeElement === input && input.value === value, "Reorder lost input focus or text.");
      input.blur();
      update("reverse");
    },
    result() {
      const snapshot = model.getSnapshot();
      const totalText = String(total);
      const doubledText = String(total * 2);
      const renderedTotal = host.querySelector('[data-testid="total"]').textContent;
      const renderedDoubled = host.querySelector('[data-testid="doubled"]').textContent;
      check(snapshot.publications === publications, "Unexpected final publication count.");
      check(String(snapshot.total) === totalText && String(snapshot.doubled) === doubledText,
        "Unexpected final model counter.");
      check(renderedTotal === totalText && renderedDoubled === doubledText, "Unexpected final rendered counter.");
      check(snapshot.listKeys.length === rows && list.children.length === rows, "Unexpected final row count.");
      check(expectedKeys.every((key, index) =>
        key === snapshot.listKeys[index] && key === list.children[index].dataset.key), "Unexpected final list order.");
      return samples;
    },
    finish() {
      try {
        if (unmount) flushSync(unmount);
        check(host.childElementCount === 0 && subscriberCount === 1, "Renderer teardown left a view or subscriber.");
      } finally {
        unsubscribe();
        model.dispose();
      }
      check(subscriberCount === 0 && wasm._web_heap_size() === 0, "Model teardown left subscribers or live signals.");
    },
  };

  model.dispatchList(Array(rows - 3).fill(1));
  flushSync(() => { unmount = renderers[renderer](host, model); });
  list = host.querySelector('[data-testid="keyed-list"]');
  check(subscriberCount === 2 && list?.children.length === rows, "The renderer did not mount and subscribe.");
  return reactVersion;
};

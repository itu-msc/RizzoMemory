import createRizzo from "./generated/nested.mjs";
import wasmUrl from "./generated/nested.wasm?url";
import { createNestedModel } from "./nested-model.js";
import "./style.css";
import "./nested.css";

const status = document.getElementById("status");
const host = document.getElementById("widgets");
const widgetTemplate = document.getElementById("widget-template");
const rowTemplate = document.getElementById("row-template");
const widgets = [];
let wasm;

Object.defineProperty(window, "nestedStats", {
  value: () => Object.freeze({
    liveSignals: Number(wasm?._nested_live_signals() ?? 0),
    instances: Object.freeze(widgets.map((widget) => widget.getStats())),
  }),
});

function parseValue(text) {
  const trimmed = text.trim();
  if (!/^[+-]?\d+$/.test(trimmed)) return undefined;

  const value = Number(trimmed);
  return value >= -2147483648 && value <= 2147483647 ? value : undefined;
}

function mountRow(list, model, { key, channel }, rowRenders) {
  const row = rowTemplate.content.firstElementChild.cloneNode(true);
  row.dataset.row = String(key);
  row.querySelector("span").textContent = `Row ${key} value`;
  const input = row.querySelector("input");
  const toggle = row.querySelector("button");
  const events = new AbortController();

  function commit() {
    const value = parseValue(input.value);
    if (value !== undefined) model.edit(key, value);
  }

  input.addEventListener("change", commit, { signal: events.signal });
  input.addEventListener("keydown", (event) => {
    if (event.key === "Enter" && !event.isComposing) commit();
  }, { signal: events.signal });
  toggle.addEventListener("mousedown", (event) => {
    const focused = document.activeElement;
    if (focused !== input && focused?.matches("[data-row] input")) event.preventDefault();
  }, { signal: events.signal });
  toggle.addEventListener("click", () => model.toggle(key), { signal: events.signal });

  function render([value, complete], previous) {
    rowRenders[key - 1]++;
    if (previous?.[0] !== value && parseValue(input.value) !== value) {
      input.value = String(value);
    }
    if (previous?.[1] !== complete) {
      toggle.textContent = `${complete ? "Reactivate" : "Complete"} row ${key}`;
    }
  }

  const unsubscribe = channel.subscribe(render);
  render(channel.getSnapshot());
  list.append(row);

  return () => {
    unsubscribe();
    events.abort();
  };
}

function mountWidget(instance) {
  const model = createNestedModel(wasm, instance);
  const widget = widgetTemplate.content.firstElementChild.cloneNode(true);
  widget.dataset.instance = String(instance);
  widget.querySelector("h2").textContent = `Widget ${instance + 1}`;
  const summary = widget.querySelector("[data-summary]");
  const toggle = widget.querySelector("button");
  const toggleChildren = () => model.toggleChildren();
  toggle.addEventListener("click", toggleChildren);
  const rowRenders = model.rows.map(() => 0);
  let parentRenders = 0;
  let unmountRows;

  function render([visible, total, remaining], previous) {
    parentRenders++;
    if (previous?.[1] !== total || previous?.[2] !== remaining) {
      summary.textContent = `${total} rows, ${remaining} remaining`;
    }
    if (previous?.[0] === visible) return;

    toggle.textContent = visible ? "Hide rows" : "Show rows";
    if (visible) {
      const list = document.createElement("ul");
      list.className = "keyed-list nested-rows";
      const cleanups = model.rows.map((row) => mountRow(list, model, row, rowRenders));
      widget.append(list);
      unmountRows = () => {
        for (const cleanup of cleanups) cleanup();
        list.remove();
      };
    } else {
      unmountRows?.();
      unmountRows = undefined;
    }
  }

  const unsubscribe = model.parent.subscribe(render);
  render(model.parent.getSnapshot());
  host.append(widget);

  return {
    getStats: () => Object.freeze({
      parentRenders,
      rowRenders: Object.freeze([...rowRenders]),
      subscriptions: model.getSubscriberCount(),
    }),
    dispose() {
      unmountRows?.();
      unmountRows = undefined;
      unsubscribe();
      toggle.removeEventListener("click", toggleChildren);
      widget.remove();
      model.dispose();
    },
  };
}

function disposeWidgets() {
  for (const widget of widgets) widget.dispose();
}

try {
  wasm = await createRizzo({
    locateFile: (path, prefix) => path.endsWith(".wasm") ? wasmUrl : prefix + path,
  });
  for (const instance of [0, 1]) widgets.push(mountWidget(instance));
  status.hidden = true;
  window.addEventListener("pagehide", (event) => {
    if (!event.persisted) disposeWidgets();
  });
} catch (error) {
  disposeWidgets();
  status.textContent = `Could not start the Rizzo model. ${error?.message ?? error}`;
}

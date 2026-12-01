import createRizzo from "./generated/rizzo.mjs";
import wasmUrl from "./generated/rizzo.wasm?url";
import { mountDomView } from "./dom-view.js";
import { createModel } from "./model.js";
import "./style.css";

const status = document.getElementById("status");
const addOne = document.getElementById("add-one");
const addBatch = document.getElementById("add-batch");
const listActions = [
  [document.getElementById("insert-item"), [1]],
  [document.getElementById("reverse-items"), [2]],
  [document.getElementById("remove-first-item"), [3]],
  [document.getElementById("batch-list"), [1, 3, 2]],
];
const toggleReact = document.getElementById("toggle-react");
const toggleDom = document.getElementById("toggle-dom");
const toggleModel = document.getElementById("toggle-model");
const reactHost = document.getElementById("react-host");
const domHost = document.getElementById("dom-host");
const liveSignals = document.querySelector('[data-testid="live-signals"]');
const subscribers = document.querySelector('[data-testid="subscribers"]');
const publications = document.querySelector('[data-testid="publications"]');
const compareReact = new URLSearchParams(location.search).get("renderer") !== "dom";
toggleReact.hidden = !compareReact;

let wasm;
let model;
let mountReactView;
let unmountReact;
let unmountDom;
let loading = false;

function updateControls() {
  const ready = Boolean(model) && !loading;
  addOne.disabled = !ready;
  addBatch.disabled = !ready;
  for (const [button] of listActions) button.disabled = !ready;
  toggleReact.disabled = !ready;
  toggleDom.disabled = !ready;
  toggleModel.disabled = loading;
  toggleReact.textContent = unmountReact ? "Unmount React" : "Mount React";
  toggleDom.textContent = unmountDom ? "Unmount DOM" : "Mount DOM";
  toggleModel.textContent = ready ? "Dispose model" : "Start model";
}

function updateLiveSignals() {
  liveSignals.textContent = String(wasm?._web_heap_size() ?? 0);
}

function disposeModel() {
  unmountReact?.();
  unmountReact = undefined;
  unmountDom?.();
  unmountDom = undefined;
  model?.dispose();
  model = undefined;
  updateLiveSignals();
  updateControls();
}

async function startModel() {
  loading = true;
  status.textContent = "Loading the Rizzo model…";
  updateControls();

  try {
    wasm ??= await createRizzo({
      locateFile: (path, prefix) => path.endsWith(".wasm") ? wasmUrl : prefix + path,
    });
    model = createModel(wasm, (count) => {
      subscribers.textContent = String(count);
    });
    publications.textContent = String(model.getSnapshot().publications);
    updateLiveSignals();
    unmountDom = mountDomView(domHost, model);
    if (compareReact) {
      mountReactView ??= (await import("./react-view.js")).mountReactView;
      unmountReact = mountReactView(reactHost, model);
    }
    status.textContent = "Rizzo model ready.";
  } catch (error) {
    status.textContent = `Could not start the Rizzo model. ${error?.message ?? error}`;
    disposeModel();
  } finally {
    loading = false;
    updateControls();
  }
}

function updateModel(update) {
  try {
    update(model);
    publications.textContent = String(model.getSnapshot().publications);
    updateLiveSignals();
  } catch (error) {
    status.textContent = `Could not update the Rizzo model. ${error?.message ?? error}`;
    disposeModel();
  }
}

addOne.addEventListener("click", () => updateModel((model) => model.dispatch([1])));
addBatch.addEventListener("click", () => updateModel((model) => model.dispatch([1, 2])));
for (const [button, operations] of listActions) {
  button.addEventListener("click", () => updateModel((model) => model.dispatchList(operations)));
}

toggleReact.addEventListener("click", () => {
  if (unmountReact) {
    unmountReact();
    unmountReact = undefined;
  } else {
    unmountReact = mountReactView(reactHost, model);
  }
  updateControls();
});

toggleDom.addEventListener("click", () => {
  if (unmountDom) {
    unmountDom();
    unmountDom = undefined;
  } else {
    unmountDom = mountDomView(domHost, model);
  }
  updateControls();
});

toggleModel.addEventListener("click", () => {
  if (model) {
    disposeModel();
    status.textContent = "Rizzo model disposed.";
  } else {
    void startModel();
  }
});

void startModel();

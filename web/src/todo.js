import createRizzo from "./generated/todo.mjs";
import wasmUrl from "./generated/todo.wasm?url";
import { createTodoModel } from "./todo-model.js";
import "./todo.css";

const root = document.getElementById("todo");
const params = new URLSearchParams(location.search);
const profiling = params.get("profile") === "1";
let lastTiming;
let model;
let unmount;

Object.defineProperty(window, "todoStats", {
  value: () => model?.getStats() ?? { summarySubscriptions: 0, rowSubscriptions: 0, liveSignals: 0 },
});

if (profiling) {
  Object.defineProperty(window, "todoLastTiming", { value: () => lastTiming });
}

function localStorageIfAvailable() {
  try {
    return window.localStorage;
  } catch {
    return undefined;
  }
}

function dispose() {
  try {
    unmount?.();
  } finally {
    unmount = undefined;
    model?.dispose();
  }
}

try {
  const [wasm, mount] = await Promise.all([
    createRizzo({ locateFile: (path, prefix) => path.endsWith(".wasm") ? wasmUrl : prefix + path }),
    params.get("renderer") === "react"
      ? import("./todo-react.js").then(({ mountTodoReact }) => mountTodoReact)
      : import("./todo-dom.js").then(({ mountTodoDom }) => mountTodoDom),
  ]);
  model = createTodoModel(wasm, {
    storage: localStorageIfAvailable(),
    onTiming: profiling ? (timing) => { lastTiming = timing; } : undefined,
  });
  root.replaceChildren();
  unmount = mount(root, model);
  window.addEventListener("pagehide", (event) => {
    if (!event.persisted) dispose();
  });
} catch (error) {
  dispose();
  const heading = document.createElement("h1");
  heading.textContent = "To-do";
  const status = document.createElement("p");
  status.setAttribute("role", "alert");
  status.textContent = `Could not load tasks. ${error?.message ?? error}`;
  root.replaceChildren(heading, status);
} finally {
  root.removeAttribute("aria-busy");
}

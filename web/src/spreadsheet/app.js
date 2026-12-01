import createSpreadsheetModule from "../generated/spreadsheet.mjs";
import wasmUrl from "../generated/spreadsheet.wasm?url";
import { createJsEngine } from "./js-engine.js";
import { createWorkbook } from "./store.js";
import { createWasmEngine } from "./wasm-engine.js";
import { DETACHED, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED, SIZES } from "./workbook.js";
import "./app.css";

const PAGE_SIZE = 12;
const COLUMNS = ["A", "B", "L", "R", "J", "S", "D", "C"];
const EDIT_GLOBAL = 2;
const SET_SOURCE = 4;
const SET_CHILD = 5;

const settings = document.getElementById("settings");
const workbookPanel = document.getElementById("workbook");
const engineSelect = document.getElementById("engine");
const sizeSelect = document.getElementById("rows");
const globalInput = document.getElementById("global-input");
const scenarioSelect = document.getElementById("scenario");
const replayButton = document.getElementById("replay");
const previousButton = document.getElementById("previous");
const nextButton = document.getElementById("next");
const pageRange = document.getElementById("page-range");
const status = document.getElementById("status");
const params = new URLSearchParams(location.search);
const benchmarking = params.get("benchmark") === "1";

let workbook;
let wasmModule;
let activeEngine;
let rows = SIZES[1];
let pageStart = 0;
let globalValue = 0;
let sources;
let children;
let resetVersion = 0;
let lastInput = Promise.resolve(null);

function visibleCount() {
  return Math.min(PAGE_SIZE, rows - pageStart);
}

function transact(batch) {
  // App timing includes synchronous engine work, projection and DOM writes.
  // Style calculation, layout and paint happen after the transaction and are outside timing.
  const started = benchmarking ? performance.now() : undefined;
  const timing = benchmarking ? workbook.measure(batch) : workbook.apply(batch);
  const previousGlobal = globalValue;
  let rowControlsChanged = false;
  for (const [kind, row, value] of batch) {
    switch (kind) {
      case EDIT_GLOBAL:
        globalValue = value;
        break;
      case SET_SOURCE:
        sources[row] = value;
        rowControlsChanged = true;
        break;
      case SET_CHILD:
        children[row] = value;
        rowControlsChanged = true;
        break;
    }
  }
  if (globalValue !== previousGlobal && globalInput.value !== String(globalValue)) {
    globalInput.value = globalValue;
  }
  if (rowControlsChanged) renderRowControls();
  if (started !== undefined) {
    const total = performance.now() - started;
    return { core: timing.core, bridge: total - timing.core, total };
  }
}

function bindNumberInput(input, kind, currentRow, committedValue) {
  function commit(onEnter, started) {
    if (!workbook) return;
    if (!input.validity.valid) {
      if (onEnter) input.reportValidity();
      else input.value = committedValue();
      return;
    }
    const value = input.valueAsNumber;
    if (value !== committedValue() || started !== undefined) {
      const timing = transact([[kind, currentRow(), value]]);
      if (started !== undefined) {
        lastInput = new Promise((resolve) => {
          requestAnimationFrame(() => {
            requestAnimationFrame(() => {
              resolve({ ...timing, doubleRaf: performance.now() - started });
            });
          });
        });
      }
    }
    if (input.value !== String(value)) input.value = value;
  }

  input.addEventListener("keydown", (event) => {
    if (event.key !== "Enter") return;
    const started = benchmarking && event.isTrusted ? performance.now() : undefined;
    event.preventDefault();
    commit(true, started);
  });
  input.addEventListener("blur", () => commit(false));
}

function createRow(slot) {
  const currentRow = () => pageStart + slot;
  const element = document.createElement("tr");
  const heading = document.createElement("th");
  heading.scope = "row";
  element.append(heading);

  const cells = COLUMNS.map((column, index) => {
    const element = document.createElement("td");
    const cell = { element, column };
    if (index < 2) {
      const input = document.createElement("input");
      input.type = "number";
      input.min = "-10000";
      input.max = "10000";
      input.step = "1";
      input.required = true;
      cell.input = input;
      element.className = "editable";
      element.append(input);
      bindNumberInput(input, index, currentRow, () => cell.value);
    } else {
      cell.content = document.createTextNode("");
      element.append(cell.content);
    }
    return cell;
  });

  const source = document.createElement("select");
  source.append(new Option("A", "A"), new Option("B", "B"));
  source.addEventListener("change", () => transact([[SET_SOURCE, currentRow(), Number(source.value === "B")]]));
  const child = document.createElement("input");
  child.type = "checkbox";
  child.addEventListener("change", () => transact([[SET_CHILD, currentRow(), Number(child.checked)]]));

  const sourceCell = document.createElement("td");
  sourceCell.className = "source-column";
  sourceCell.append(source);
  const childCell = document.createElement("td");
  childCell.className = "child-column";
  childCell.append(child);
  element.append(...cells.map((cell) => cell.element), sourceCell, childCell);
  return { element, heading, cells, source, child };
}

const rowViews = Array.from({ length: PAGE_SIZE }, (_, slot) => createRow(slot));
const cellViews = rowViews.flatMap((row) => row.cells);
document.getElementById("sheet-rows").append(...rowViews.map((row) => row.element));

function renderCells(snapshot) {
  for (let index = 0; index < snapshot.length; index++) {
    const cell = cellViews[index];
    const value = snapshot[index];
    if (cell.value === value) continue;
    cell.value = value;
    if (cell.input) {
      if (cell.input.value !== String(value)) cell.input.value = value;
    } else {
      cell.content.data = value === DETACHED ? "Detached" : String(value);
    }
  }
}

function renderRowControls() {
  const count = visibleCount();
  for (let slot = 0; slot < count; slot++) {
    const index = pageStart + slot;
    const { source, child } = rowViews[slot];
    const sourceValue = sources[index] ? "B" : "A";
    const attached = children[index] === 1;
    if (source.value !== sourceValue) source.value = sourceValue;
    if (child.checked !== attached) child.checked = attached;
  }
}

function renderPage() {
  const count = visibleCount();
  for (let slot = 0; slot < PAGE_SIZE; slot++) {
    const row = rowViews[slot];
    row.element.hidden = slot >= count;
    if (row.element.hidden) {
      for (const cell of row.cells) delete cell.element.dataset.cell;
      continue;
    }
    const number = pageStart + slot + 1;
    row.heading.textContent = number;
    row.source.setAttribute("aria-label", `Row ${number} source`);
    row.child.setAttribute("aria-label", `Row ${number} child`);
    for (const cell of row.cells) {
      cell.element.dataset.cell = `${cell.column}${number}`;
      if (cell.input) {
        cell.input.setAttribute("aria-label", `Row ${number} ${cell.column}`);
        cell.input.value = cell.value;
      }
    }
  }
  renderRowControls();
  pageRange.textContent = `Rows ${pageStart + 1} to ${pageStart + count} of ${rows.toLocaleString("en-US")}`;
  previousButton.disabled = pageStart === 0;
  nextButton.disabled = pageStart + count === rows;
}

function movePage(nextStart) {
  pageStart = nextStart;
  workbook.setWindow(pageStart, visibleCount());
  renderPage();
}

function loadWasm() {
  wasmModule ??= createSpreadsheetModule({ locateFile: () => wasmUrl }).catch((error) => {
    wasmModule = undefined;
    throw error;
  });
  return wasmModule;
}

async function reset(engineName, rowCount) {
  if ((engineName !== "js" && engineName !== "wasm") || !SIZES.includes(rowCount)) {
    throw new RangeError("Invalid workbook engine or size.");
  }
  const version = ++resetVersion;
  settings.disabled = true;
  workbookPanel.disabled = true;
  status.textContent = "Loading workbook…";

  try {
    const wasm = engineName === "wasm" ? await loadWasm() : undefined;
    if (version !== resetVersion) return false;

    workbook?.dispose();
    workbook = undefined;
    const engine = wasm ? createWasmEngine(wasm, rowCount) : createJsEngine(rowCount);
    workbook = createWorkbook(engine, rowCount, { count: PAGE_SIZE });
    workbook.subscribe(renderCells);
    activeEngine = engineName;
    rows = rowCount;
    pageStart = 0;
    globalValue = 0;
    sources = new Uint8Array(rows);
    children = new Uint8Array(rows);
    lastInput = Promise.resolve(null);

    engineSelect.value = engineName;
    sizeSelect.value = String(rows);
    globalInput.value = globalValue;
    renderCells(workbook.snapshot());
    renderPage();
    status.textContent = "";
    return true;
  } catch (error) {
    if (version !== resetVersion) return false;
    if (workbook) {
      engineSelect.value = activeEngine;
      sizeSelect.value = String(rows);
    }
    status.textContent = `Could not load the workbook. ${error.message}`;
    throw error;
  } finally {
    if (version === resetVersion) {
      settings.disabled = false;
      workbookPanel.disabled = !workbook;
    }
  }
}

function resetFromControls() {
  // reset() reports a loading failure in the page.
  return reset(engineSelect.value, Number(sizeSelect.value)).catch(() => false);
}

bindNumberInput(globalInput, EDIT_GLOBAL, () => 0, () => globalValue);
engineSelect.addEventListener("change", resetFromControls);
sizeSelect.addEventListener("change", resetFromControls);
previousButton.addEventListener("click", () => movePage(pageStart - PAGE_SIZE));
nextButton.addEventListener("click", () => movePage(pageStart + PAGE_SIZE));
replayButton.addEventListener("click", async () => {
  const scenario = scenarioSelect.value;
  if (!await resetFromControls()) return;
  const trace = makeTrace(rows, scenario, REPLAY_BATCH_COUNTS[scenario], REPLAY_SEED);
  const started = performance.now();
  for (const batch of trace) transact(batch);
  const elapsed = (performance.now() - started).toFixed(1);
  status.textContent = `Replayed ${trace.length} batches in ${elapsed} ms.`;
});

if (params.get("engine") === "js") engineSelect.value = "js";
const queryRows = Number(params.get("rows"));
if (SIZES.includes(queryRows)) sizeSelect.value = String(queryRows);
await resetFromControls();

if (benchmarking) {
  window.spreadsheetBenchmark = {
    reset,
    run: (batches) => batches.map(transact),
    snapshot: () => Array.from(workbook.snapshot()),
    lastInput: () => lastInput,
  };
}

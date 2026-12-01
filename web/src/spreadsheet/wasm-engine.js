import { checkRows, isValidProjection, MAX_BATCH, WIDTH } from "./workbook.js";

const actionWidth = 3;
const empty = new Int32Array();
const activeModules = new WeakSet();
const statNames = [
  "liveNodes", "attachments", "steps", "scannedNodes", "derivedComputations",
  "leftComputations", "rightComputations", "diamondComputations",
  "selectedComputations", "childComputations",
];

export function createWasmEngine(wasm, rows, { sharedSelector = false } = {}) {
  checkRows(rows);
  const start = sharedSelector ? wasm._sheet_start_shared : wasm._sheet_start;
  if (activeModules.has(wasm) || !start?.(rows)) {
    throw new Error("Could not start the Rizzo spreadsheet.");
  }

  activeModules.add(wasm);
  const actionAddress = wasm._sheet_tx_data();
  let actions;
  let cells;
  let disposed = false;

  function view(address, length) {
    return new Int32Array(wasm.HEAP32.buffer, address >>> 0, length);
  }

  function prepare(batch) {
    if (disposed || !Array.isArray(batch) || batch.length > MAX_BATCH) return -1;
    if (actions?.buffer !== wasm.HEAP32.buffer) {
      actions = view(actionAddress, MAX_BATCH * actionWidth);
    }
    let offset = 0;
    for (let index = 0; index < batch.length; index++) {
      const action = batch[index];
      if (!Array.isArray(action) || action.length !== actionWidth) return -1;
      const [kind, row, value] = action;
      if ((kind | 0) !== kind || (row | 0) !== row || (value | 0) !== value) return -1;
      actions[offset++] = kind;
      actions[offset++] = row;
      actions[offset++] = value;
    }
    return batch.length;
  }

  function applyPrepared(count) {
    return count < 0 ? -1 : wasm._sheet_apply(count);
  }

  function apply(batch) {
    return applyPrepared(prepare(batch));
  }

  function collect(start, count) {
    if (disposed || !isValidProjection(rows, start, count) || count === 0) return empty;
    const address = wasm._sheet_collect(start, count) >>> 0;
    if (address === 0) throw new RangeError("Could not collect spreadsheet cells.");
    const length = count * WIDTH;
    if (cells?.buffer !== wasm.HEAP32.buffer || cells.byteOffset !== address || cells.length !== length) {
      cells = view(address, length);
    }
    return cells;
  }

  function stats() {
    const values = view(wasm._sheet_stats_data(), statNames.length);
    return Object.fromEntries(statNames.map((name, index) => [name, values[index]]));
  }

  function dispose() {
    if (disposed) return;
    wasm._sheet_dispose();
    activeModules.delete(wasm);
    disposed = true;
    cells = undefined;
    actions = undefined;
  }

  const engine = { prepare, applyPrepared, apply, collect, stats, dispose };
  if (wasm._sheet_watch) {
    engine.watch = (row) => {
      if (!Number.isInteger(row) || row < -1 || row >= rows || !wasm._sheet_watch(row)) {
        throw new RangeError("Invalid watched row.");
      }
    };
    engine.trace = () => view(wasm._sheet_trace_data(), wasm._sheet_trace_count() * 4);
  }
  return engine;
}

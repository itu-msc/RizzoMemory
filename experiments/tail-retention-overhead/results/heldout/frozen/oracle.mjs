export const WIDTH = 8;
export const DETACHED = -2147483648;
export const SIZES = [128, 1280];
export const SCENARIOS = ["sparse", "dense", "switch", "churn", "diamond"];
export const MAX_BATCH = 64;
export const REPLAY_SEED = 0x9b3472a1;
export const REPLAY_BATCH_COUNTS = { sparse: 64, dense: 12, switch: 32, churn: 32, diamond: 32 };

const INPUT_MIN = -10000;
const INPUT_MAX = 10000;

export function checkRows(rows) {
  if (!Number.isInteger(rows) || rows < 1 || rows > SIZES[1]) {
    throw new RangeError("Invalid workbook row count");
  }
}

export function isValidBatch(batch, rows) {
  if (!Array.isArray(batch) || batch.length > MAX_BATCH) return false;
  for (let index = 0; index < batch.length; index++) {
    const action = batch[index];
    if (!Array.isArray(action) || action.length !== 3) return false;
    const kind = action[0];
    const row = action[1];
    const value = action[2];
    if (!Number.isInteger(kind) || kind < 0 || kind > 5) return false;
    if (!Number.isInteger(row)) return false;
    if (kind === 2 || kind === 3) {
      if (row !== 0) return false;
    } else if (row < 0 || row >= rows) {
      return false;
    }
    if (!Number.isInteger(value)) return false;
    if (kind < 4) {
      if (value < INPUT_MIN || value > INPUT_MAX) return false;
    } else if (value !== 0 && value !== 1) {
      return false;
    }
  }
  return true;
}

export function isValidProjection(rows, start, count) {
  return Number.isInteger(start) && Number.isInteger(count)
    && start >= 0 && count >= 0 && start + count <= rows;
}

function makeRandom(seed) {
  let state = seed | 0;
  return (limit) => {
    // Mulberry32 keeps the same 32-bit sequence across JS runtimes.
    state = (state + 0x6d2b79f5) | 0;
    let bits = Math.imul(state ^ (state >>> 15), state | 1);
    bits ^= bits + Math.imul(bits ^ (bits >>> 7), bits | 61);
    return Math.floor(((bits ^ (bits >>> 14)) >>> 0) * limit / 0x100000000);
  };
}

function differentValue(value, previous) {
  return value === previous ? (value === INPUT_MAX ? INPUT_MIN : value + 1) : value;
}

// Each scenario starts from a fresh workbook and its own seeded stream. A run
// of shorter length is a prefix of a longer run with the same rows and seed.
// Actions write absolute values, so a replay needs only the chosen batches.
export function makeTrace(rows, scenario, count, seed = 1) {
  checkRows(rows);
  if (!Number.isSafeInteger(count) || count < 0) throw new RangeError("Invalid trace length");
  const scenarioIndex = SCENARIOS.indexOf(scenario);
  if (scenarioIndex < 0) throw new RangeError("Unknown spreadsheet scenario");

  const random = makeRandom((seed | 0) ^ Math.imul(scenarioIndex + 1, 0x9e3779b9));
  const rowFlags = new Uint8Array(rows);
  const inputsA = Int32Array.from({ length: rows }, (_, row) => row % 31);
  const churnStart = scenario === "churn" ? random(rows) : 0;
  let global = 0;
  let disconnected = 0;
  const batches = [];

  for (let index = 0; index < count; index++) {
    const row = random(rows);
    const value = INPUT_MIN + random(INPUT_MAX - INPUT_MIN + 1);

    switch (scenario) {
      case "sparse":
        if (index % 16 === 7) {
          disconnected = differentValue(value, disconnected);
          batches.push([[3, 0, disconnected], [3, 0, disconnected]]);
        } else if (index % 16 === 15) {
          batches.push([[0, row, inputsA[row]]]);
        } else {
          inputsA[row] = differentValue(value, inputsA[row]);
          batches.push([[0, row, inputsA[row]]]);
        }
        break;

      case "dense": {
        const next = differentValue(value, global);
        if (index % 16 === 7) {
          batches.push([[2, 0, next], [2, 0, global]]);
        } else {
          global = next;
          batches.push([[2, 0, global]]);
        }
        break;
      }

      case "switch": {
        const next = 1 - rowFlags[row];
        const otherValue = INPUT_MIN + random(INPUT_MAX - INPUT_MIN + 1);
        batches.push([[4, row, next], [1 - next, row, value], [next, row, otherValue]]);
        rowFlags[row] = next;
        break;
      }

      case "churn": {
        const childRow = (churnStart + row % Math.min(rows, 16)) % rows;
        const previous = rowFlags[childRow];
        const next = 1 - previous;
        const batch = [[5, childRow, next], [0, childRow, value]];
        if (index % 4 === 3) {
          batch.push([5, childRow, previous]);
        } else {
          rowFlags[childRow] = next;
        }
        batches.push(batch);
        break;
      }

      case "diamond": {
        const previous = inputsA[row];
        const next = differentValue(value, previous);
        if (index % 4 === 0) {
          batches.push([[0, row, next], [0, row, previous]]);
        } else {
          const final = differentValue(INPUT_MIN + random(INPUT_MAX - INPUT_MIN + 1), next);
          batches.push([[0, row, next], [0, row, final]]);
          inputsA[row] = final;
        }
        break;
      }
    }
  }
  return batches;
}

export function createOracle(rows, { sharedSelector = false } = {}) {
  checkRows(rows);
  const inputsA = new Int32Array(rows);
  const inputsB = new Int32Array(rows);
  const selector = new Uint8Array(rows);
  const attached = new Uint8Array(rows);
  const output = new Int32Array(rows * WIDTH);
  const empty = new Int32Array(0);
  let global = 0;
  let disconnected = 0;

  for (let row = 0; row < rows; row++) {
    inputsA[row] = row % 31;
    inputsB[row] = -(row % 17);
  }

  function recompute() {
    for (let row = 0; row < rows; row++) {
      const base = row * WIDTH;
      const a = inputsA[row];
      const b = inputsB[row];
      const left = a * 2 + 1;
      const right = a * 3 - 2;
      const selected = selector[row] === 0 ? a * 7 + 3 : b * 11 - 4;
      output[base] = a;
      output[base + 1] = b;
      output[base + 2] = left;
      output[base + 3] = right;
      output[base + 4] = left + right;
      output[base + 5] = selected;
      output[base + 6] = global + row;
      output[base + 7] = attached[row] ? selected * 2 + 1 : DETACHED;
    }
  }

  function apply(batch) {
    if (!isValidBatch(batch, rows)) return -1;
    let effective = 0;
    for (const [kind, row, value] of batch) {
      switch (kind) {
        case 0:
          if (inputsA[row] !== value) effective++;
          inputsA[row] = value;
          break;
        case 1:
          if (inputsB[row] !== value) effective++;
          inputsB[row] = value;
          break;
        case 2:
          if (global !== value) effective++;
          global = value;
          break;
        case 3:
          if (disconnected !== value) effective++;
          disconnected = value;
          break;
        case 4:
          if (selector[row] !== value) effective++;
          if (sharedSelector) selector.fill(value);
          else selector[row] = value;
          break;
        case 5:
          if (attached[row] !== value) effective++;
          attached[row] = value;
          break;
      }
    }
    recompute();
    return effective;
  }

  function collect(start, count) {
    if (!isValidProjection(rows, start, count)) return empty;
    return output.subarray(start * WIDTH, (start + count) * WIDTH);
  }

  recompute();
  return { apply, collect };
}

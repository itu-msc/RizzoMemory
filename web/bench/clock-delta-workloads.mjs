import { makeTrace } from "../src/spreadsheet/workbook.js";

export const CLOCK_DELTA_BATCH_COUNTS = { "stable-dense": 12, "high-rewiring": 12, mixed: 64 };

export function usesSharedSelector(scenario) {
  return scenario === "high-rewiring" || scenario === "mixed";
}

export function makeClockDeltaTrace(rows, scenario, count, seed) {
  if (scenario === "high-rewiring") {
    // Each event rewires every S cell; the shared wait edge stays in place.
    return Array.from({ length: count }, (_, index) => [[4, 0, index % 2 === 0 ? 1 : 0]]);
  }
  if (scenario !== "stable-dense" && scenario !== "mixed") {
    throw new RangeError("Unknown clock delta scenario");
  }

  let global = 0;
  const stable = makeTrace(rows, "dense", count, seed).map(([[, , value]]) => {
    // Keep each dense tick effective, including the old trace's revert batches.
    global = value === global ? (value === 10000 ? -10000 : value + 1) : value;
    return [[2, 0, global]];
  });
  if (scenario === "stable-dense") return stable;

  const sparse = makeTrace(rows, "sparse", count, seed);
  const churn = makeTrace(rows, "churn", count, seed);
  const diamond = makeTrace(rows, "diamond", count, seed);
  const branchInputs = makeTrace(rows, "switch", count, seed);
  return stable.map((batch, index) => {
    switch (index % 8) {
      case 0: return batch;
      case 1: return sparse[index];
      case 2: return [[4, 0, 1]];
      case 3: return churn[index];
      case 4: return diamond[index];
      case 5: return branchInputs[index].slice(1);
      case 6: return [[3, 0, batch[0][2]]];
      case 7: return [[4, 0, 0]];
    }
  });
}

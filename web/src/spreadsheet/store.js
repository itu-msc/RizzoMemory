import { isValidProjection } from "./workbook.js";

export function createWorkbook(engine, rows, { start = 0, count = Math.min(rows, 12) } = {}) {
  let snapshot = engine.collect(start, count).slice();
  const subscribers = new Set();

  function publish() {
    const next = engine.collect(start, count);
    let changed = false;
    for (let index = 0; index < next.length; index++) {
      if (snapshot[index] !== next[index]) {
        snapshot[index] = next[index];
        changed = true;
      }
    }
    if (changed) {
      for (const subscriber of subscribers) subscriber(snapshot);
    }
  }

  function apply(batch) {
    if (engine.apply(batch) < 0) throw new RangeError("Invalid spreadsheet batch.");
    publish();
  }

  function measure(batch) {
    const before = performance.now();
    const prepared = engine.prepare?.(batch);
    const coreStart = performance.now();
    const effective = engine.applyPrepared ? engine.applyPrepared(prepared) : engine.apply(batch);
    const coreEnd = performance.now();
    if (effective < 0) throw new RangeError("Invalid spreadsheet batch.");
    publish();
    const total = performance.now() - before;
    const core = coreEnd - coreStart;
    return { core, bridge: total - core, total };
  }

  return {
    apply,
    measure,
    setWindow(nextStart, nextCount) {
      if (!isValidProjection(rows, nextStart, nextCount)) {
        throw new RangeError("Invalid spreadsheet window.");
      }
      if (start === nextStart && count === nextCount) return;
      snapshot = engine.collect(nextStart, nextCount).slice();
      start = nextStart;
      count = nextCount;
      for (const subscriber of subscribers) subscriber(snapshot);
    },
    // Snapshot storage is reused across batches. Copy it when retaining a history.
    snapshot: () => snapshot,
    subscribe(subscriber) {
      subscribers.add(subscriber);
      return () => subscribers.delete(subscriber);
    },
    subscriberCount: () => subscribers.size,
    dispose() {
      subscribers.clear();
      engine.dispose();
    },
  };
}

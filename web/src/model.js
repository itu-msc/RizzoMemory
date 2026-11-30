export function createModel(wasm, onSubscriberCountChange) {
  const subscribers = new Set();
  let disposed = false;
  let snapshot;

  function readSnapshot(publications) {
    return Object.freeze({
      total: wasm._web_total(),
      doubled: wasm._web_doubled(),
      publications,
    });
  }

  function requireActiveModel() {
    if (disposed) throw new Error("The Rizzo model is disposed.");
  }

  function getSnapshot() {
    return snapshot;
  }

  function subscribe(listener) {
    requireActiveModel();
    const subscription = () => listener();
    subscribers.add(subscription);
    onSubscriberCountChange(subscribers.size);

    return () => {
      if (subscribers.delete(subscription)) {
        onSubscriberCountChange(subscribers.size);
      }
    };
  }

  function dispatch(deltas) {
    requireActiveModel();
    if (!Array.isArray(deltas)) throw new TypeError("Deltas must be an array.");

    const batch = Array.from(deltas);
    for (const delta of batch) {
      if (!Number.isInteger(delta) || delta < -2147483648 || delta > 2147483647) {
        throw new RangeError("Each delta must be a signed 32-bit integer.");
      }
    }
    if (batch.length === 0) return;

    for (const delta of batch) wasm._web_step(delta);
    snapshot = readSnapshot(snapshot.publications + 1);
    for (const notify of subscribers) notify();
  }

  function dispose() {
    if (disposed) return;
    disposed = true;
    wasm._web_dispose();
    if (subscribers.size > 0) {
      subscribers.clear();
      onSubscriberCountChange(0);
    }
  }

  try {
    wasm._web_start();
    snapshot = readSnapshot(0);
  } catch (error) {
    dispose();
    throw error;
  }

  return { getSnapshot, subscribe, dispatch, dispose };
}

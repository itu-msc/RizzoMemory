export function createModel(wasm, onSubscriberCountChange) {
  const subscribers = new Set();
  let disposed = false;
  let snapshot;

  function readSnapshot(publications) {
    const count = wasm._web_list_snapshot();
    if (count < 0) throw new RangeError("Could not allocate the Rizzo list snapshot.");

    let listKeys = [];
    if (count > 0) {
      const address = wasm._web_list_snapshot_data() >>> 0;
      const keys = new BigInt64Array(wasm.HEAPU8.buffer, address, count);
      listKeys = Array.from(keys, String);
    }
    return Object.freeze({
      total: wasm._web_total(),
      doubled: wasm._web_doubled(),
      listKeys: Object.freeze(listKeys),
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
    publish();
  }

  function dispatchList(operations) {
    requireActiveModel();
    if (!Array.isArray(operations)) throw new TypeError("List operations must be an array.");

    const batch = Array.from(operations);
    for (const operation of batch) {
      if (!Number.isInteger(operation) || operation < 1 || operation > 3) {
        throw new RangeError("Each list operation must be an integer from 1 to 3.");
      }
    }
    if (batch.length === 0) return;

    for (const operation of batch) wasm._web_list_step(operation);
    publish();
  }

  function publish() {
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

  return { getSnapshot, subscribe, dispatch, dispatchList, dispose };
}

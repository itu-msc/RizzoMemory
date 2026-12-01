const storageKey = "rizzo-todos-v1";
const maxTitleLength = 240;
const exhaustedId = 2147483647;
const rowWords = 5;
const operations = new Map([["add", 1], ["edit", 2], ["toggle", 3], ["delete", 4], ["filter", 5]]);

function validId(id) {
  return Number.isInteger(id) && id > 0 && id < exhaustedId;
}

function validFilter(filter) {
  return filter === 0 || filter === 1 || filter === 2;
}

function trimTitle(value) {
  const title = typeof value === "string" ? value.trim() : "";
  return title.length <= maxTitleLength ? title : "";
}

function validSave(save) {
  if (save?.version !== 1 || !validFilter(save.filter) || !Array.isArray(save.rows) ||
      !Number.isInteger(save.nextId) || save.nextId < 1 || save.nextId > exhaustedId) {
    return false;
  }

  let upperId = save.nextId;
  for (const row of save.rows) {
    if (!validId(row?.id) || row.id >= upperId || typeof row.completed !== "boolean" ||
        !row.title || trimTitle(row.title) !== row.title) {
      return false;
    }
    upperId = row.id;
  }
  return true;
}

function updateVisibleIds(ids, id, visible) {
  let first = 0;
  let last = ids.length;
  while (first < last) {
    const middle = Math.floor((first + last) / 2);
    if (ids[middle] > id) first = middle + 1;
    else last = middle;
  }

  if ((ids[first] === id) === visible) return ids;
  const next = ids.slice();
  if (visible) next.splice(first, 0, id);
  else next.splice(first, 1);
  return Object.freeze(next);
}

export function createTodoModel(wasm, { storage, onTiming } = {}) {
  const encoder = new TextEncoder();
  const decoder = new TextDecoder("utf-8", { ignoreBOM: true });
  // The snapshot map's insertion order runs oldest first so new rows append.
  const rows = new Map();
  const summarySubscribers = new Set();
  const rowSubscribers = new Map();
  let storageWarning = storage ? "" : "To-do storage is unavailable.";
  let summary;
  let disposed = false;

  function readWords(address, count) {
    const heap = wasm.HEAPU8;
    return new Uint32Array(heap.buffer, heap.byteOffset + (address >>> 0), count);
  }

  function snapshotWords() {
    const count = wasm._todo_snapshot();
    if (count < 0) throw new RangeError("Could not allocate the Rizzo to-do snapshot.");
    return count ? readWords(wasm._todo_snapshot_data(), count * rowWords) : [];
  }

  function readRow(words, offset) {
    const address = words[offset + 3];
    const length = words[offset + 4];
    return Object.freeze({
      id: words[offset],
      title: decoder.decode(wasm.HEAPU8.subarray(address, address + length)),
      completed: words[offset + 1] === 1,
    });
  }

  function writeTitle(title) {
    const bytes = encoder.encode(title);
    const address = wasm._todo_input(bytes.length) >>> 0;
    if (!address) return 0;
    wasm.HEAPU8.set(bytes, address);
    return bytes.length;
  }

  function restore() {
    if (!storage) return;
    let raw;
    try {
      raw = storage.getItem(storageKey);
    } catch {
      storageWarning = "Could not read saved to-dos.";
      return;
    }
    if (raw == null) return;

    let save;
    try {
      save = JSON.parse(raw);
    } catch {
      storageWarning = "Saved to-dos are invalid.";
      return;
    }
    if (!validSave(save)) {
      storageWarning = "Saved to-dos are invalid.";
      return;
    }

    for (let index = save.rows.length - 1; index >= 0; index--) {
      const { id, title, completed } = save.rows[index];
      const length = writeTitle(title);
      if (!length) {
        wasm._todo_dispose();
        wasm._todo_start();
        storageWarning = "Could not restore saved to-dos.";
        return;
      }
      wasm._todo_step(7, id, Number(completed), length);
    }
    wasm._todo_step(6, save.nextId, 0, 0);
    wasm._todo_step(5, save.filter, 0, 0);
  }

  function persist(filter) {
    try {
      storage.setItem(storageKey, JSON.stringify({
        version: 1,
        nextId: Number(wasm._todo_summary(0)),
        filter,
        rows: Array.from(rows.values()).reverse(),
      }));
      storageWarning = "";
    } catch {
      storageWarning = "Could not save to-dos.";
    }
  }

  function subscribeSummary(listener) {
    if (disposed) return () => {};
    const notify = () => listener();
    summarySubscribers.add(notify);
    return () => summarySubscribers.delete(notify);
  }

  function subscribeRow(id, listener) {
    if (disposed) return () => {};
    let subscribers = rowSubscribers.get(id);
    if (!subscribers) {
      subscribers = new Set();
      rowSubscribers.set(id, subscribers);
    }
    const notify = () => listener();
    subscribers.add(notify);
    return () => {
      if (subscribers.delete(notify) && subscribers.size === 0) rowSubscribers.delete(id);
    };
  }

  function dispatch(type, idOrFilter, title) {
    const timing = onTiming && { type, update: 0, transfer: 0, commit: 0, persist: 0 };
    try {
      const op = operations.get(type);
      if (disposed || !op) return false;
      const key = type === "add" ? 0 : idOrFilter;
      if (type === "filter" ? !validFilter(key) : type !== "add" && !validId(key)) return false;

      let length = 0;
      if (type === "add" || type === "edit") {
        const cleaned = trimTitle(title);
        if (!cleaned) return false;
        const started = timing && performance.now();
        length = writeTitle(cleaned);
        if (timing) timing.transfer = performance.now() - started;
        if (!length) return false;
      }

      let started = timing && performance.now();
      wasm._todo_step(op, key, 0, length);
      if (timing) {
        const stepped = performance.now();
        timing.update = stepped - started;
        started = stepped;
      }

      const delta = Number(wasm._todo_summary(4));
      if (delta === 0) {
        if (timing) timing.transfer += performance.now() - started;
        return false;
      }

      let { visibleIds } = summary;
      let changedId;
      const filter = Number(wasm._todo_summary(1));
      const remaining = Number(wasm._todo_summary(2));
      const total = Number(wasm._todo_summary(3));

      if (delta === 3) {
        let words;
        try {
          words = snapshotWords();
        } catch (error) {
          wasm._todo_step(5, summary.filter, 0, 0);
          throw error;
        }
        const next = [];
        for (let offset = 0; offset < words.length; offset += rowWords) {
          if (words[offset + 2] === 1) next.push(words[offset]);
        }
        if (next.length !== visibleIds.length || next.some((id, index) => id !== visibleIds[index])) {
          visibleIds = Object.freeze(next);
        }
      } else {
        const words = readWords(wasm._todo_change_data(), rowWords);
        changedId = words[0];
        const isVisible = delta === 1 && words[2] === 1;

        if (delta === 1) rows.set(changedId, readRow(words, 0));
        else rows.delete(changedId);
        visibleIds = updateVisibleIds(visibleIds, changedId, isVisible);
      }
      if (timing) timing.transfer += performance.now() - started;

      if (storage) {
        started = timing && performance.now();
        persist(filter);
        if (timing) timing.persist = performance.now() - started;
      }

      const summaryChanged = visibleIds !== summary.visibleIds || filter !== summary.filter ||
        remaining !== summary.remaining || total !== summary.total || storageWarning !== summary.storageWarning;
      if (summaryChanged) summary = Object.freeze({ visibleIds, filter, remaining, total, storageWarning });

      started = timing && performance.now();
      try {
        const subscribers = rowSubscribers.get(changedId);
        if (subscribers) for (const notify of subscribers) notify();
        if (summaryChanged) for (const notify of summarySubscribers) notify();
      } finally {
        if (timing) timing.commit = performance.now() - started;
      }
      return true;
    } finally {
      if (timing) onTiming(timing);
    }
  }

  function dispose() {
    if (disposed) return;
    disposed = true;
    summarySubscribers.clear();
    for (const subscribers of rowSubscribers.values()) subscribers.clear();
    rowSubscribers.clear();
    rows.clear();
    wasm._todo_dispose();
  }

  try {
    wasm._todo_start();
    restore();
    const words = snapshotWords();
    const visibleIds = [];
    for (let offset = words.length - rowWords; offset >= 0; offset -= rowWords) {
      const row = readRow(words, offset);
      rows.set(row.id, row);
      if (words[offset + 2] === 1) visibleIds.push(row.id);
    }
    summary = Object.freeze({
      visibleIds: Object.freeze(visibleIds.reverse()),
      filter: Number(wasm._todo_summary(1)),
      remaining: Number(wasm._todo_summary(2)),
      total: Number(wasm._todo_summary(3)),
      storageWarning,
    });
  } catch (error) {
    dispose();
    throw error;
  }

  return {
    getSummary: () => summary,
    getRow: (id) => rows.get(id),
    subscribeSummary,
    subscribeRow,
    dispatch,
    getStats() {
      let rowSubscriptions = 0;
      for (const subscribers of rowSubscribers.values()) rowSubscriptions += subscribers.size;
      return {
        summarySubscriptions: summarySubscribers.size,
        rowSubscriptions,
        liveSignals: Number(wasm._todo_live_signals()),
      };
    },
    dispose,
  };
}

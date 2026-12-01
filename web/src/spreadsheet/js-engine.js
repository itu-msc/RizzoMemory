import { checkRows, DETACHED, isValidBatch, isValidProjection, MAX_BATCH, WIDTH } from "./workbook.js";

const A = 0;
const B = 1;
const L = 2;
const R = 3;
const J = 4;
const S = 5;
const D = 6;
const C = 7;

const FANOUT_CAPACITY = [3, 1, 1, 1, 0, 1, 0, 0];
const RANK = [0, 0, 1, 1, 2, 1, 1, 2];
const OBSERVED = (1 << J) | (1 << S) | (1 << C);
const EMPTY = new Int32Array(0);

function addEdge(graph, source, target) {
  graph.edges[graph.offsets[source] + graph.fanout[source]++] = target;
}

function removeEdge(graph, source, target) {
  const first = graph.offsets[source];
  const last = first + graph.fanout[source] - 1;
  for (let slot = first; slot <= last; slot++) {
    if (graph.edges[slot] === target) {
      graph.edges[slot] = graph.edges[last];
      graph.edges[last] = -1;
      graph.fanout[source]--;
      return;
    }
  }
  throw new Error("Missing spreadsheet edge");
}

function createGraph(rows) {
  const globalNode = rows * WIDTH;
  const nodes = globalNode + 2;
  const offsets = new Int32Array(nodes);
  let capacity = 0;
  for (let node = 0; node < globalNode; node++) {
    offsets[node] = capacity;
    capacity += FANOUT_CAPACITY[node % WIDTH];
  }
  offsets[globalNode] = capacity;
  offsets[globalNode + 1] = capacity + rows;

  const graph = {
    globalNode,
    offsets,
    values: new Int32Array(nodes),
    selector: new Uint8Array(rows),
    edges: new Int32Array(capacity + rows),
    fanout: new Uint16Array(nodes),
    queues: [null, new Int32Array(4 * rows), new Int32Array(2 * rows)],
    queueSizes: new Uint16Array(3),
    queued: new Uint8Array(nodes),
  };
  for (let row = 0; row < rows; row++) {
    const base = row * WIDTH;
    addEdge(graph, base + A, base + L);
    addEdge(graph, base + A, base + R);
    addEdge(graph, base + A, base + S);
    addEdge(graph, base + L, base + J);
    addEdge(graph, base + R, base + J);
    addEdge(graph, globalNode, base + D);

    graph.values[base + A] = row % 31;
    graph.values[base + B] = -(row % 17);
    for (let column = L; column <= D; column++) {
      graph.values[base + column] = formulaValue(graph, base, column);
    }
    graph.values[base + C] = DETACHED;
  }
  return graph;
}

function formulaValue(graph, base, column) {
  const { values, selector, globalNode } = graph;
  switch (column) {
    case L: return values[base + A] * 2 + 1;
    case R: return values[base + A] * 3 - 2;
    case J: return values[base + L] + values[base + R];
    case S:
      return selector[base / WIDTH] === A
        ? values[base + A] * 7 + 3
        : values[base + B] * 11 - 4;
    case D: return values[globalNode] + base / WIDTH;
    case C: return values[base + S] * 2 + 1;
  }
  throw new Error("Invalid spreadsheet formula");
}

function storeValue(graph, diagnostics, base, column, value) {
  const node = base + column;
  if (graph.values[node] === value) return false;
  graph.values[node] = value;
  if (diagnostics && diagnostics.watchedBase === base) {
    diagnostics.mask |= (1 << column) & OBSERVED;
  }
  return true;
}

function recompute(graph, diagnostics, node) {
  const column = node % WIDTH;
  const base = node - column;
  if (diagnostics) diagnostics.computations[column]++;
  return storeValue(graph, diagnostics, base, column, formulaValue(graph, base, column));
}

function enqueueDependents(graph, source) {
  const { offsets, fanout, edges, queued, queues, queueSizes } = graph;
  const first = offsets[source];
  const end = first + fanout[source];
  for (let slot = first; slot < end; slot++) {
    const node = edges[slot];
    if (queued[node]) continue;
    queued[node] = 1;
    const rank = RANK[node % WIDTH];
    queues[rank][queueSizes[rank]++] = node;
  }
}

function propagate(graph, diagnostics, source) {
  if (graph.fanout[source] === 0) return;
  const { queues, queueSizes, queued } = graph;
  enqueueDependents(graph, source);
  // Every edge points to a higher rank. A node reached twice, such as J,
  // stays queued until both predecessors have finished.
  for (let rank = 1; rank < queues.length; rank++) {
    const queue = queues[rank];
    const size = queueSizes[rank];
    if (diagnostics) diagnostics.scannedNodes += size;
    for (let index = 0; index < size; index++) {
      const node = queue[index];
      queued[node] = 0;
      if (recompute(graph, diagnostics, node)) enqueueDependents(graph, node);
    }
    queueSizes[rank] = 0;
  }
}

function applyAction(graph, diagnostics, kind, row, value) {
  const { values, selector, globalNode } = graph;
  const base = row * WIDTH;
  if (kind === 4) {
    const previous = selector[row];
    if (previous === value) return false;
    const selected = base + S;
    removeEdge(graph, base + previous, selected);
    addEdge(graph, base + value, selected);
    selector[row] = value;
    if (recompute(graph, diagnostics, selected)) propagate(graph, diagnostics, selected);
    return true;
  }
  if (kind === 5) {
    const child = base + C;
    if ((values[child] !== DETACHED) === (value === 1)) return false;
    if (value === 1) {
      addEdge(graph, base + S, child);
      recompute(graph, diagnostics, child);
    } else {
      removeEdge(graph, base + S, child);
      storeValue(graph, diagnostics, base, C, DETACHED);
    }
    return true;
  }

  const input = kind <= B ? base + kind : globalNode + kind - 2;
  if (values[input] === value) return false;
  values[input] = value;
  propagate(graph, diagnostics, input);
  return true;
}

export function createJsEngine(rows, { instrument = false } = {}) {
  checkRows(rows);
  let graph = createGraph(rows);
  let projection = EMPTY;
  const diagnostics = instrument ? {
    steps: 0,
    effectiveActions: 0,
    scannedNodes: 0,
    computations: [0, 0, rows, rows, rows, rows, rows, 0],
    watchedBase: -WIDTH,
    mask: 0,
    traceLength: 0,
    traceData: new Int32Array(MAX_BATCH * 4),
  } : null;

  function apply(batch) {
    if (diagnostics) diagnostics.traceLength = 0;
    if (!graph || !isValidBatch(batch, rows)) return -1;
    let effective = 0;
    for (let index = 0; index < batch.length; index++) {
      const action = batch[index];
      const kind = action[0];
      if (diagnostics) {
        diagnostics.scannedNodes++;
        diagnostics.mask = 0;
      }
      if (!applyAction(graph, diagnostics, kind, action[1], action[2])) continue;
      effective++;
      if (diagnostics) {
        if (kind !== 5) diagnostics.steps++;
        const base = diagnostics.watchedBase;
        if (base >= 0) {
          const record = diagnostics.traceLength;
          diagnostics.traceData[record] = diagnostics.mask;
          diagnostics.traceData[record + 1] = graph.values[base + J];
          diagnostics.traceData[record + 2] = graph.values[base + S];
          diagnostics.traceData[record + 3] = graph.values[base + C];
          diagnostics.traceLength += 4;
        }
      }
    }
    if (diagnostics) diagnostics.effectiveActions += effective;
    return effective;
  }

  // The returned buffer is reused until the requested length changes.
  function collect(start, count) {
    if (!graph || !isValidProjection(rows, start, count)) return EMPTY;
    const first = start * WIDTH;
    const length = count * WIDTH;
    if (projection.length !== length) projection = new Int32Array(length);
    for (let index = 0; index < length; index++) {
      projection[index] = graph.values[first + index];
    }
    return projection;
  }

  // Live counts describe active nodes and edges. Detached child slots can be
  // reused, and dispose releases the graph and its scratch buffers.
  // A step is an effective input write or switch. Attach/detach acts directly.
  // Scans count one target check per action and each distinct queued visit
  // within that action. Computations include initialization and attachment.
  function stats() {
    let liveNodes = 0;
    let attachments = 0;
    let liveEdges = 0;
    if (graph) {
      for (let base = 0; base < graph.globalNode; base += WIDTH) {
        attachments += graph.fanout[base + S];
      }
      for (const count of graph.fanout) liveEdges += count;
      liveNodes = rows * (WIDTH - 1) + 2 + attachments;
    }
    const computations = diagnostics?.computations;
    const leftComputations = computations?.[L] ?? 0;
    const rightComputations = computations?.[R] ?? 0;
    const diamondComputations = computations?.[J] ?? 0;
    const selectedComputations = computations?.[S] ?? 0;
    const denseComputations = computations?.[D] ?? 0;
    const childComputations = computations?.[C] ?? 0;
    return {
      liveNodes, attachments, liveEdges,
      steps: diagnostics?.steps ?? 0,
      effectiveActions: diagnostics?.effectiveActions ?? 0,
      scannedNodes: diagnostics?.scannedNodes ?? 0,
      derivedComputations: leftComputations + rightComputations + diamondComputations
        + selectedComputations + denseComputations + childComputations,
      leftComputations, rightComputations, diamondComputations,
      selectedComputations, denseComputations, childComputations,
    };
  }

  // These diagnostics record changes inside apply. Callers read the tape only
  // after the synchronous batch returns. A record is [changed column mask, J, S, C].
  function watch(row) {
    if (!graph || !diagnostics || !Number.isInteger(row) || row < -1 || row >= rows) return 0;
    diagnostics.watchedBase = row * WIDTH;
    diagnostics.traceLength = 0;
    return 1;
  }

  function trace() {
    if (!diagnostics?.traceLength) return EMPTY;
    return diagnostics.traceData.subarray(0, diagnostics.traceLength);
  }

  function dispose() {
    graph = null;
    projection = EMPTY;
    if (diagnostics) {
      diagnostics.traceLength = 0;
      diagnostics.traceData = null;
    }
  }

  return { apply, collect, dispose, stats, watch, trace };
}

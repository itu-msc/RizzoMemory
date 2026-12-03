#!/usr/bin/env python3
"""Derive the original Node replay with counted runtime snapshots."""
from pathlib import Path
import sys
source, target = map(Path, sys.argv[1:])
text = source.read_text()
def replace(old, new):
    global text
    assert text.count(old) == 1, old
    text = text.replace(old, new)
replace('const capacity = [], schedulerIndex = [], counts = [];',
'''const capacity = [], schedulerIndex = [], counts = [], runtimeStats = [];
      const counterFields = counted && name !== "js"
        ? JSON.parse(await readFile(join(scratch, name, "counter-fields.json"))) : null;
      const snapshot = () => {
        const wasm = factory.wasm;
        const ptr = wasm._sheet_frontier_stats_data() >>> 0;
        const words = new Uint32Array(wasm.HEAP32.buffer, ptr, counterFields.length * 2);
        return counterFields.map((field, i) => {
          const value = words[2*i] + words[2*i+1] * 2**32;
          assert.ok(Number.isSafeInteger(value), field);
          return value;
        });
      };
      if (!counted && factory.wasm) assert.equal(factory.wasm._sheet_frontier_stats_data, undefined);
      if (counterFields) assert.equal(typeof factory.wasm._sheet_frontier_stats_data, "function");''')
replace('const initialStats = counted ? engine.stats() : null;',
'''const initialStats = counted ? engine.stats() : null;
        const capture = counterFields && !individual;
        const stats = capture ? [snapshot()] : null;''')
replace('            before = after;', '''            before = after;
            if (capture) stats.push(snapshot());''')
replace('const disposed = engine.stats();', '''const disposed = engine.stats();
        if (capture) runtimeStats.push({rows, scenario, snapshots: stats, disposed: snapshot()});''')
replace('...(counted ? { counts } : {})', '...(counted ? { counts } : {}), ...(counterFields ? { counterFields, runtimeStats } : {})')
target.write_text(text)

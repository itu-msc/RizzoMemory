# Dashboard timing results

The serial replay used 12 adjacent AB/BA pairs for each workload,
target and baseline, pinned to CPU 4. All 192 executions matched
the retained full oracle outputs and configuration. Raw samples,
commands and binary hashes are in [native-timing.json.gz](native-timing.json.gz)
and [wasm-timing.json.gz](wasm-timing.json.gz).

The engine interval is the sum of the 256 step times in a fresh
process. Table values are medians in milliseconds. The ratio is
the median of paired candidate/baseline ratios, not a ratio of
independently summarized medians.

| Target | Workload | Reference | Reference ms | Lean ms | Paired ratio |
|---|---|---|---:|---:|---:|
| Native | Sparse | Published scan | 5.547 | 3.086 | 0.554 |
| Native | Sparse | Published ready | 3.751 | 3.054 | 0.811 |
| Native | Dense | Published scan | 42.217 | 38.751 | 0.919 |
| Native | Dense | Published ready | 49.819 | 38.647 | 0.776 |
| Node/Wasm | Sparse | Published scan | 19.781 | 22.663 | 1.100 |
| Node/Wasm | Sparse | Published ready | 25.132 | 21.159 | 0.911 |
| Node/Wasm | Dense | Published scan | 95.998 | 86.155 | 0.903 |
| Node/Wasm | Dense | Published ready | 107.382 | 86.195 | 0.799 |

Native sparse is 45% faster than published scan. The dense
engine is faster on both targets. Sparse Node/Wasm is noisy:
its individual ratios against scan range from 0.637 to 1.687.
The median is unfavorable, so no sparse Wasm speedup is
established. Against published ready, lean improves the
median in both workloads on both targets.

The separate process-wall interval includes startup, graph
initialization, value oracles, serialization and disposal.

| Target | Workload | Lean / published scan | Lean / published ready |
|---|---|---:|---:|
| Native | Sparse | 0.766 | 0.910 |
| Native | Dense | 0.940 | 0.798 |
| Node/Wasm | Sparse | 1.051 | 0.992 |
| Node/Wasm | Dense | 0.934 | 0.860 |

These are not browser navigation or isolated Wasm startup
measurements. See the [count report](README.md) for requested
allocation and peak memory. Lean reduces event allocation
bytes and RC traffic but peak requested bytes are higher than
published scan. Published ready already carries a similar peak.
This workload has no DOM rendering path, so no browser or
JS/React dashboard comparison is claimed.

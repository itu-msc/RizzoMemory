# Spreadsheet benchmark

Run these commands from the repository root after setting the cached browser lane variables. [Browser lane setup](../README.md#browser-lane-commands)

```sh
npm --prefix web run test:spreadsheet-core
npm --prefix web run bench:spreadsheet -- --output bench/results/spreadsheet-node.json
```

The DOM-free test uses the same transaction store as the app. It checks every cell after every batch against a full recomputation, checks the exact snapshot and count of subscriber calls, and compares per-tick diamond traces in the counted engines. It also checks branch rewiring, attachment count plateaus, teardown, input limits, and whole-batch rejection. The benchmark runs the correctness checks on its own seed before collecting samples.

## Workbook and transactions

The workbook has 128 or 1,280 rows. Each row has two integer inputs A and B, two derived branches `L = 2A + 1` and `R = 3A - 2`, and the join `J = L + R`. Its selected output S switches between `7A + 3` and `11B - 4`. Its dense output D adds its zero-based row index to the shared global input. Attaching C creates a derived node with `C = 2S + 1`. Every row can attach or detach independently. Inputs range from -10,000 to 10,000. All calculations fit in signed 32-bit integers. The disconnected input has no dependents.

| Trace | Work it exercises |
| --- | --- |
| Sparse | Edit one row's A input. Include unchanged writes and effective writes to a disconnected channel. |
| Dense | Edit the shared input. Every D formula depends on it. Some batches restore the prior value. |
| Switch | Rebind one S, then edit its old and new input in the same batch. |
| Churn | Attach or detach C in a pool of at most 16 rows and edit A. Some batches restore the prior attachment state. |
| Diamond | Edit one A twice in a batch. Some batches restore the prior value. |

Effective edits run in order. A diamond settles after each A edit. Each batch publishes the settled 96-cell projection once if any projected value changed. An unchanged write starts no tick. Attachment changes take effect immediately without a tick. The projection comparison filters unchanged values in both engines. Runtime update flags can fire for a formula that evaluates back to the same value. JavaScript can skip further propagation when the formula returns an unchanged value.

Rizzo owns the formulas and reactive dependencies. The selected signal retains both input roots, but waits on just the selected input's tail and its switch channel. The C host creates and releases graph roots, translates integer edits into channel events, and copies requested cells into a reusable buffer. The benchmark supports rebinding between the two compiled formulas. Arbitrary formula text, arbitrary cell references, cycles, and simultaneous multi-channel Rizzo ticks are outside this model. JavaScript changes edges in a reverse adjacency graph and evaluates queued nodes by rank.

A Rizzo node visit is one linked-signal check in `rz_heap_update`. A JavaScript node visit is an action target check or a distinct dirty queue visit in one action. These counts describe the work in each scheduler. Formula counts measure actual evaluations in the counted builds, including new child initialization. After startup, Rizzo has `7 × rows + 1` linked signals plus attached children. JavaScript has `7 × rows + 2` active nodes plus attached children, because its disconnected input also occupies a graph slot. Both release their active graph and app subscriptions on teardown. The counted run does not measure comparable allocation rates, retained bytes, or garbage collection costs.

The single-sided Rizzo sync paths leaked the reset sync object before this experiment's runtime fix. A native AddressSanitizer reproduction reported 80 leaked sync objects before the fix and passed afterward. The fix reuses that allocation in the Left and Right cases. The benchmark uses the fixed runtime and retains its full heap traversal.

## Node results

Node 24.21.0 on the AMD Ryzen 5 8600G ran both production engines serially. Each warm data point sums the transaction times in one replay, with three unmeasured preconditioning replays and 21 measured replays. The reset between replays restores touched sources and attachment states outside timing. Each cold data point uses a fresh Node process. It covers engine load, workbook setup, and the first batch, with seven samples per condition. The median averages the middle pair where applicable. The p95 is the nearest-rank estimate, which is the maximum of seven cold samples. Engine order alternates.

Core is the incremental JS call or one call into Wasm after input packing. The Wasm call includes host validation and dispatch. Total adds input packing, collection and comparison of 96 cells, and a synchronous subscriber callback when they change. The raw report includes core, bridge, total, cold phases, all samples, and the separate counted runs. [Node raw samples](results/spreadsheet-node.json)

| Rows | Trace | Batches | JS total median / p95, ms | Wasm total median / p95, ms | JS visits | Wasm visits | Formula calls per engine |
| ---: | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| 128 | Sparse | 64 | 0.034 / 0.081 | 0.494 / 0.662 | 292 | 53,820 | 224 |
| 128 | Dense | 12 | 0.030 / 0.037 | 0.341 / 0.358 | 1,677 | 11,661 | 1,664 |
| 128 | Switch | 32 | 0.017 / 0.026 | 0.632 / 0.751 | 224 | 86,112 | 160 |
| 128 | Churn | 32 | 0.017 / 0.027 | 0.250 / 0.270 | 218 | 28,846 | 169 |
| 128 | Diamond | 32 | 0.017 / 0.054 | 0.451 / 0.574 | 320 | 57,408 | 256 |
| 1,280 | Sparse | 64 | 0.025 / 0.030 | 3.874 / 3.953 | 292 | 537,660 | 224 |
| 1,280 | Dense | 12 | 0.149 / 0.164 | 3.353 / 3.402 | 16,653 | 116,493 | 16,640 |
| 1,280 | Switch | 32 | 0.014 / 0.015 | 5.836 / 5.967 | 224 | 860,256 | 160 |
| 1,280 | Churn | 32 | 0.013 / 0.014 | 2.008 / 2.144 | 220 | 286,982 | 172 |
| 1,280 | Diamond | 32 | 0.012 / 0.014 | 4.087 / 4.210 | 320 | 573,504 | 256 |

For the large sparse trace, median core was 0.010 ms for JS and 3.816 ms for Wasm. Cold median through the first batch was 1.765 ms for JS and 7.435 ms for Wasm. Rizzo executed the same number of formulas at both sizes, but checked almost ten times as many linked signals at the larger size.

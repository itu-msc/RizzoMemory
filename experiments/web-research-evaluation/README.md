# Web research evaluation

This local branch starts directly at the reviewed research candidate
`7f8980f`, whose product source matches compiler pin `966f97f`.
The published experimental reference is the existing local Git ref
`c299016`. No hosted demo, remote ref or production source changes.

## Comparison contract

The three workloads have different comparison boundaries.

- Spreadsheet: the existing JavaScript and compiled Rizzo Wasm
  engines implement the same predefined workbook, seeded edit traces
  and 96-cell projection. The common production grid performs the
  same synchronous render/subscription responsibilities. This is a
  matched model-engine comparison, not a general comparison with
  arbitrary spreadsheets.
- Todo: the direct DOM and React routes both use the compiled Rizzo
  model and the same storage format. React is a view comparison,
  not a competing JavaScript model engine. Compare each rendering
  path against itself across compiler/runtime revisions.
- Dashboard: the compiled dashboard in
  `experiments/combined-frame/dashboard.rizz` exercises dynamic
  source selection and bounded immutable list histories. It is not
  an existing browser DOM application. Native and Wasm engine
  comparisons do not measure rendering.

The product web UI code is unchanged between the two references.
Their web diff contains only the spreadsheet host, build export,
Node benchmark and test changes for extra scheduler counters and
flags. Use isolated builds with the same frontend, run independent
ordinary oracles and check the effective profile. Do not mistake
an instrumented count build for the production timing build.

## Timing interpretation

The existing spreadsheet store measures engine preparation,
application, projection and publication. Synchronous subscribers
write the grid during publication. The browser app adds row-control
and input updates. Its transaction total excludes later browser
style/layout/paint; the double-rAF interval is a rendering
opportunity proxy rather than completion of paint.

The todo model has separate application, transfer, persistence and
commit timings. The benchmark measures click activation, microtask
completion and intervals between animation callbacks. Its forced
geometry pass is separate from the natural frame measurements.
Synchronous commit does not establish completed React rendering
or actual paint. The experiment records any additional measurements
with their exact boundaries, not a sum of unrelated timing spans.

Wasm download size, linear-memory capacity, JS heap and requested
allocator bytes are different quantities. None alone establishes
total browser memory or peak resident process memory. We report
them separately where the existing runtime and browser APIs
provide valid measurements.

## Results

### Spreadsheet: scheduler improvements do not close the JS gap

[Spreadsheet results](spreadsheet/results.md) compare all five
seeded scenarios at both 128 and 1,280 rows. The following is
production Chromium replay outer time, in ms, for 1,280 rows.
Each cell is the median of 21 warm replays. The JS column is the
same lean bundle's paired JS engine. The published-ready column
helps distinguish the scheduler change from the later profile.

| Scenario | Published scan | Published ready | Lean ready | JS engine |
|---|---:|---:|---:|---:|
| Sparse local edit | 3.875 | 0.185 | 0.165 | 0.080 |
| Dense global fanout | 3.600 | 4.135 | 3.550 | 0.220 |
| Source switch | 6.105 | 0.160 | 0.150 | 0.065 |
| Child churn | 2.170 | 0.135 | 0.120 | 0.060 |
| Diamond | 4.045 | 0.155 | 0.135 | 0.040 |

The ready scheduler removes most of the scan cost on local edits.
The candidate improves that control in the recorded median core
times. Dense fanout remains expensive. JS wins every matched
warm replay comparison, including small workbooks.

The separately instrumented browser frontend retains the same
Wasm and rendering path and splits preparation, engine, projection,
publication and DOM writes. For 1,280-row sparse lean Wasm, its
median core is 0.090 ms and synchronous DOM work is 0.020 ms;
for dense, these are 3.360 and 0.085 ms. Do not subtract the
instrumented phase medians from the production timing. Trusted
Enter input double-rAF medians across both engines and builds
are 30.140 to 30.525 ms.

Fresh-context browser readiness is around 40 to 42 ms for JS and
52 to 54 ms for Wasm. The Wasm loader wait is around 9 to 12 ms
and includes local fetch, compilation, instantiation and scheduling.
The lean module grows from 37,125 to 54,465 raw bytes versus scan;
its actual recorded Wasm resource transfer is 21,688 bytes. All
measured Wasm modules retain 16,908,288 bytes of linear-memory
capacity. The ready index uses about 464 KB for the 1,280-row
graph. There is no equivalent retained JS memory comparison.

### Todo: the rendering and storage paths dominate

[Todo results](todo/results.md) compare the same six actions on
500 and 5,000 rows for each view. Two timing blocks reverse
revision and renderer order. These are compiled Rizzo models
in both views. There is no general model update speedup. At
5,000 rows, direct DOM edit synchronous median improves from
9.60 to 8.81 ms across the two blocks. Returning to All still
takes about 100 ms between animation callbacks in the direct
DOM view and 117 ms in React. Both render the entire visible
set and both persist the complete state on a change. No gain
in actual paint or keyboard-to-photon latency is established.

At 5,000 rows, readiness medians are 99.21/100.32 ms for the
baseline/candidate DOM view and 146.74/146.86 ms for React.
The ranges overlap and startup had one block. The Wasm asset
grows from 51,802 to 66,111 raw bytes, with unchanged
17,891,328-byte linear-memory capacity. Separate V8 heap,
embedder heap and DOM counter snapshots do not establish a
consistent memory reduction.

### Dashboard: realistic dependency churn and list histories

[Dashboard results](dashboard/results.md) compare the identical
engine model, not a browser renderer. Each workload uses 256
panels and 256 events, including active and inactive inputs,
source switches, global changes and unused channels. Independent
oracles check the history order and length after every event.

| Target / engine time | Lean / published scan | Lean / published ready |
|---|---:|---:|
| Native sparse | 0.554 | 0.811 |
| Native dense | 0.919 | 0.776 |
| Node/Wasm sparse | 1.100 | 0.911 |
| Node/Wasm dense | 0.903 | 0.799 |

The paired medians show no established sparse Wasm improvement;
its ratios against scan vary widely. Event requested allocation
bytes drop about 34 to 37% and RC mutations drop 22 to 32%
against scan, but the ready index increases peak requested
bytes by 13 to 24%, depending on the target and case. Published
ready has similar peak memory to lean. No DOM or JS/React
dashboard baseline exists in the original experiment.

## Correctness and reproduction

- Spreadsheet: 24 existing production Chromium tests, 970 Node
  operations per engine over 20 lifetimes, and 344 browser batches
  per engine and mode matched the independent whole-workbook and
  visible DOM oracles. Instrumented browser variants match the
  original production DOM-verification artifacts.
- Todo: 20 existing valid-input Chromium test passes and 12
  deterministic verification cases. All state hashes match across
  revisions and view implementations for each input size, including
  stored-state reload and disposal.
- Dashboard: all 12 native/Node-Wasm counted/plain comparisons
  match archived logical counts and exact independent oracle
  outputs. All 192 timed fresh process executions matched the
  recorded non-timing fields and configuration.

The [spreadsheet preparation](spreadsheet/README.md),
[phase probes](spreadsheet/PHASES.md),
[todo preparation](todo/README.md) and
[dashboard count replay](dashboard/README.md) record the exact
commands, toolchain and local archive paths. The primary timing
sequence ran dashboard native then Node/Wasm, spreadsheet Node
then production browser then instrumented browser, and todo
action blocks followed by separate startup and memory
diagnostics. All were serial in the coordinated quiet window.
The spreadsheet browser mode order is fixed and no reverse
replication was collected. Machine load was not independently
recorded. All measurements use local loopback production
bundles, not a live deployed service.

The evidence supports lean ready for research into local
dependency updates and dense immutable histories, but not a
blanket browser performance or memory claim. It does not
justify another speculative optimization or a product default
change. The original candidate, hosted demo and published refs
remain unchanged.

# Prepared spreadsheet measurement matrix

No elapsed benchmark ran. All five modes passed the original workbook oracles. The
scratch path is in [scratch-path.txt](scratch-path.txt). The experiment copies from
the accepted publication archive at `/tmp/rizzo-publication-web.3q6hz3/archive`.
The repository revision is `89195917385e35cfecf68fab9669f60cf3674eb8`.
Both profiles use generated C and runtime from `07cd28629c216d8244e5d52abdb98ba15a521766`.
The compiler executable hash is
`2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`.
The experiment does not modify the approved archive or product files.

| Mode | Scalar continuations | Delay fusion and tail replacement | First-source shortcut | Interval activation |
| --- | --- | --- | --- | --- |
| integrated-dense-ordinary | int | 1 | 0 | 0 |
| integrated-dense-shortcut | int | 1 | 1 | 0 |
| integrated-dense-interval | int | 1 | 1 | 1 |
| integrated-ready-ordinary | off | 0 | 0 | 0 |
| integrated-ready-interval | off | 0 | 1 | 1 |

All use scheduler 4, destination passing, automatic HO destination,
deferred blocks, stable tail 2 and channel heads off.
The production Wasm and glue for both ordinary controls are byte-identical
to the accepted publication. The patched modes use
[frontier.patch](../prototype/frontier.patch) with SHA-256
`2b49e5b6cb77d1eac8a2135002abc23bae24e843cf3a1575dd89f4354ae2ab0e`.
The original scan, delta and sparse comparison evidence remains in
[publication results](../../research-publication/results/spreadsheet/)
and [historical baseline](../../spreadsheet-dense-followup/baseline/).

## Verification

- Native production and counted binaries checked every cell at every trace
  and reset batch and verified disposal for 100 cases (5 modes, 2 binaries,
  2 sizes, 5 scenarios).
- The complete counted and production Node oracle checked 970 operations
  in 20 lifetimes per engine and build. The workbook digest is
  `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
- Chromium checked 344 actual DOM batches per JS and Wasm engine in each
  of five bundles. It checked the fetched module against the production
  Wasm file. The DOM digest is
  `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.
- The counted host exposes the full runtime stats struct and experiment
  counters as pairs of 32-bit words. It resets the experiment counters
  on every start. The production host lacks this accessor and compiles
  without instrumentation. The Node oracle checks this explicitly.
- Native and Node per-batch deltas agree for candidate and scan visits,
  dependent-edge visits, enqueues, order steps, tree steps, block
  activations and every experiment counter. The Node runtime's original
  stats accumulate across workbook lifetimes, so absolute native and
  Node counters are not directly comparable. The original validation
  log contains the failed absolute comparison. The corrected comparison
  passed using per-lifetime initial snapshots.

See [compressed reports](reports/), [artifact hashes](wasm-artifacts.sha256),
[prepared manifest](prepared.sha256), and [count summary](count-summary.json).
All verification used the actual existing spreadsheet model, host, engine,
frontend and generated C. The earlier browser oracle discards any timing
records created incidentally while verifying DOM values.

For the 1,280-row dense replay, the ordinary, shortcut and interval modes
respectively report 242,827, 0 and 0 order steps and 74,672, 74,672 and
43,160 tree steps. The interval mode reduces tree steps by 42.2% relative
to the shortcut. Its 4,771 interval repair visits are included in tree
steps; 4,797 interval checks, 4,875 gate tests, 4,732 neighbor tests
and 195 endpoint rank steps are additional counted operations whose
cost cannot be inferred directly from the tree-step reduction.
The corresponding large sparse replay retains 1,826 tree steps and incurs
119 gate tests. No timings or historical native synthetic benchmark reruns
were collected.

## Run the prepared matrix

Both forward and reverse preflights passed, with fresh output directories.
After a confirmed quiet window, the wrapper runs production native, Node
and browser measurements serially, 21 warm retained samples each, with
the mode order reversed between the two runs. It checks the exact prepared
artifact and verification manifest first.

```sh
d=experiments/batched-frontier-research/measurement
scratch=$(cat "$d/scratch-path.txt")
out=$(mktemp -d)
FRONTIER_QUIET_WINDOW=confirmed "$d/time.sh" "$scratch" "$out/forward" forward
FRONTIER_QUIET_WINDOW=confirmed "$d/time.sh" "$scratch" "$out/reverse" reverse
```

The original publication driver and browser replay retain the same sample
aggregation and workload definitions. Native rotates mode order per case;
Node rotates per case and sample and includes JS. Browser runs separate
bundles in the specified order and alternates paired JS/Wasm samples.
The measurement targets only the spreadsheet; unrelated app modules in
each bundle remain the approved ones.

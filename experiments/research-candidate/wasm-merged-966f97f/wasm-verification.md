# Merged candidate Wasm verification

All checks passed on the pinned 966f97f compiler and runtime. The compiler SHA-256 is `b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`. Emscripten 4.0.10 and Node 24.21.0 were used. No timing benchmarks were run.

## Actual web tests

Nine full `npm test` runs passed. Each ran all 35 Playwright tests, the Wasm ABI smoke test (20,480 signed updates, 190 list steps, 10 lifetimes, snapshot growth to 1,027 keys), and the JS/production/counting spreadsheet core oracles.

| Revision | Compiler | Runtime | HO | Full npm tests |
|---|---|---|---|---:|
| 966f97f | Default | Default | Default | 1 |
| 966f97f | Default | Ready profile | Auto, 0 | 2 |
| 966f97f | Hybrid | Ready profile | Auto, 0 | 2 |
| 966f97f | All | Ready profile | Auto, 0 | 2 |
| c299016 | Default | Default | Default | 1 |
| 9faacb6 | Default | Default | Default | 1 |

Default is eager reuse, Perceus off, list performance off, typed backend off. Hybrid is hybrid reuse, Perceus off, list performance both, typed backend off. All is hybrid reuse, Perceus both-stores, list performance both, typed backend int. The ready profile uses scheduler 4, destination 1, deferral 1, singleton refresh 2, heads 0 and the force-included experiment HO header. Explicit HO=0 overrides the header. Default runtime does not force-include the header.

The six ready-profile web builds independently reported scheduler 4 and packed feature flags 11 in the production and counted spreadsheet modules. Each module passed 1,798 batches across 24 lifetimes in the extended core test. Six further attach, edit, switch, detach and dispose lifetimes per module ended with zero live nodes and attachments. Each counted run linked and unlinked 38,034 edges and ended with zero live edges.

All five generated C files and all five Wasm files matched byte for byte between auto and explicit HO=0 within each compiler configuration. No web generated C file contained the HO adapter macro. These are compatibility checks, not evidence of active HO reuse. Default 966f97f and default 9faacb6 outputs also matched byte for byte. The c299016 default outputs differed and passed their own suite.

The actual f782759 `profile-run.sh ready npm run build:wasm` wrapper passed the ABI smoke and extended spreadsheet oracles, including actual scheduler/feature export assertions. Its five generated C and five Wasm hashes matched the explicit hybrid auto web row.

All web builds used isolated Git archives and the matching pinned compiler. The original current web artifacts remained untouched. The before and after SHA-256 manifests match.

## Active HO and regression oracles in Node Wasm

The real pinned compiler generated the higher-order model under each compiler configuration. The 135 counted Wasm runs cover seven workloads at sparse and dense sizes and the shared-source/PAP controls for auto, explicit HO=0 and explicit HO=1. Every event digest matched the native reference and the relevant explicit HO comparison. The oracle asserted zero heap signals, zero live edges and no pending destination at teardown. Auto and explicit HO=1 had identical Wasm hashes and complete count results in each compiler configuration.

Managed list sparse: 32 active and 4,064 dormant roots, 64 events.

| Compiler | HO | Attempts | Hits | Signal allocations | Allocation requests | Requested bytes |
|---|---|---:|---:|---:|---:|---:|
| Default | Auto | 2,048 | 2,048 | 0 | 34,816 | 1,228,800 |
| Default | 0 | 2,048 | 0 | 2,048 | 36,864 | 1,409,024 |
| Hybrid | Auto | 2,048 | 2,048 | 0 | 26,624 | 966,656 |
| Hybrid | 0 | 2,048 | 0 | 2,048 | 28,672 | 1,146,880 |
| All | Auto | 2,048 | 2,048 | 0 | 26,624 | 966,656 |
| All | 0 | 2,048 | 0 | 2,048 | 28,672 | 1,146,880 |

Every dense managed-list auto run hit 65,536 of 65,536 attempts; every explicit HO=0 run hit zero. Every mixed dense auto run hit 32,768 of 65,536 attempts, and adjusted-argument dense controls hit zero and allocated 65,536 signals. These counts show both active reuse and fallback with deferral and singleton refresh enabled.

Six actual compiled list regression runs passed across the three compiler configurations and two HO policies. The oracle checks generated list values, mixed ownership, ordered callbacks, captures and signal retirement.

Nine actual compiled scheduler differential configurations passed. For each compiler configuration, scan reported `0 0 0 0 0`; ready auto and ready explicit HO=0 each reported `4 1 1 2 0`. Deterministic and three seeded 20,000-event traces matched scan across all configurations, and destination effect-output checks passed. The trace hashes also matched across compiler configurations.

The initial scheduler host compilation selected strict C11, which hid POSIX declarations from the existing host. The corrected run used GNU C11, matched the prior differential runner's GNU dialect, and passed all checks. The initial setup failure is preserved in the logs. It was not a product test failure.

## Evidence

- `wasm-web.sh`, `wasm-wrapper.sh`, `wasm-node.py`: reproduction scripts.
- `wasm-web-*.args`, `*.sha256`, `*-scheduler.json`, `*-cleanup.jsonl`: commands, generated artifacts and scheduler assertions.
- `wasm-node-results.json.gz`: exact commands, runtime hashes, generated code and Wasm hashes, full count results, oracle digests and differential trace hashes.
- `wasm-logs.tar.gz`: complete build and test output, including the initial scheduler setup error.

No product source or runtime defaults were modified.

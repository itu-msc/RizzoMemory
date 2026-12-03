# Native verification

Revision: `5bb255bfa6f92d3001f7ff1c05c2981036d85390`. The experiment uses the existing native compiler and test runner. It does not rebuild Dune or change the checked-in compiler or runtime. GCC 14.2.0 receives `-include` with the absolute path of `ho-auto.h`.

- Compiler SHA-256: `b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`.
- Test runner SHA-256: `49bf273fa95e03235bf7c0522820763e2b60bf2a8dd61c6cc328b45d20038bec`.
- Policy header SHA-256: `85420303f6dd264d3b79266b1d1cf1b126dd0f92c0cd0d045e5d1b3943d3c505`.

The JSON artifacts record exact commands, generated C hashes, runtime header hashes, and fixture and runner hashes. The following imported count instrumentation also contributes to the result:

| Source | SHA-256 |
|---|---|
| `experiments/list-performance/baseline/borrowed-feasibility.tar.gz` | `33495c5f3bc0f252591ffdb29b2e5854cb40e6f4f05bc650642623dd1eeb3545` |
| `experiments/list-performance/baseline/dashboard.json.gz` | `7e975cdd91461eef6c94a1f90250779b204e86dfe1aeb60cdc9fa94dd4fc7a8f` |
| `experiments/destination-higher-order/timing-generated-evidence.tar.gz` | `717e2bd03f34bdf1c0c143932bece6549e867625565dc757efedd1fae78dd640` |
| `experiments/perceus/bench.py` | `033beca017f65d06c44d8059436e22e8654dfff1257d92273c8b841aabe2c13a` |
| `experiments/perceus/profile.py` | `e4e597959bff517613668abdc39d61e1ec5a27995df078b06567fdcf238f41ef` |
| `experiments/perceus-stores/bench.py` | `5d6d5093a663053236a020fd9a79317f1b5b55bfacb19ef552a6a978620517dc` |
| `experiments/destination-higher-order/run.py` | `6e6dcbfeddc772da9b0cd5010cc9e2ff07eefb4d870bb4740f2a503df49c76d0` |

## Results

The three native suites each passed all 187 tests: list off, list both, and list both with hybrid reuse, both-stores Perceus and the typed integer backend. The GCC wrapper sets scheduler 4 and destination 1, with HO omitted. The wrapper does not modify generated C.

All 144 normal scheduler and effect configurations passed across those same three compiler modes, all five schedulers with destination on/off, HO omitted/explicit 0/explicit equivalent, and ready4 channel-heads/stable-tail/combined variants. Every deterministic trace matches the prior SHA-256 `482c51a737661f5e12f8d0159a80148fe1d89e2880ecd389f65d7adbe1befb25`; each nested update rejects with exit 1 and the exact expected error. All seeded effect output matches its exact expected bytes. Both separate channel-head and stable-tail probes pass in each compiler mode. Under ASan/UBSan, the combined compiler mode passed 24 destination-on scheduler configurations and all three prior 20,000-input churn seeds in each, with byte-identical trace hashes and independent empty heap and live-index-edge checks.

The managed-list and map/scan count matrix has 480 passing fixture runs. The archived dashboard count matrix has 180 passing runs. Each crosses schedulers 0 through 4, HO omitted, explicit 0 and explicit equivalent, and Perceus off/both-stores with list off/both. Destination is 1 throughout. All generated C, fixture sources and original hosts match their prior compiler-matrix hashes. The independent fixture oracles compare every output and check empty heaps. The counted runs check ordinary object and PAP allocation/free balance and the HO host checks zero live edges and no pending destination. All rows for HO omitted match the explicit equivalent row exactly, including counters and digests. They match explicit 0 on schedulers 0 to 3. For schedulers 0 and 4, the HO fixture also matches all prior counters, per-event digests and heap snapshots for its resolved explicit mode. Schedulers 1 to 3 can have different scheduler bookkeeping counters, so their forwarding and signal counts and complete event digests are checked instead.

On scheduler 4, both-stores/off has these event-region counts:

| Workload | HO omitted hits | Explicit 0 hits | Omitted signal allocations | Explicit 0 signal allocations |
|---|---:|---:|---:|---:|
| List sparse | 2,048 | 0 | 0 | 2,048 |
| List dense | 65,536 | 0 | 0 | 65,536 |
| List active-only | 2,048 | 0 | 0 | 2,048 |
| List dormant-only | 0 | 0 | 0 | 0 |
| Map/scan sparse | 6,144 | 6,144 | 0 | 0 |

The same forwarding counts hold with both-stores/both and off/both. Each dashboard digest matches the prior destination-off archive. With scheduler 4 and destination 1, list-heavy has 114,688 hits, dashboard sparse has 13,344 and dashboard dense has 172,064. HO omitted and explicit 0 have the same dashboard hit counts in all four compiler variants. The dashboard already has direct destination hits. Its archived host resets heap stats during teardown, so the independent cleanup runner checks linked heap sentinels, live edges and pending destination before that reset. These checks passed all 90 runs for both-stores/off and both-stores/both.

The HO regression checks fresh, direct, wrapper, double adapter, nonterminal, shared fallback, shared partial application, boxed head/tail ownership, retirement, seeded effects and ordinary recursion. It ran 48 normal configurations and 48 ASan/UBSan configurations across destination on/off, all five schedulers and ready4 channel-heads/stable-tail combinations. All output matches the prior resolved explicit mode. The normal runs also pass depth 4096 ordinary recursion. Managed-list/map-scan ASan/UBSan checks passed 160 fixture runs, and the dashboard passed 60, with leak detection and halt-on-error. These sanitizer runs have both-stores/off and both-stores/both, destination 1 and HO omitted or explicit 0. Their host timing fields are discarded.

## Reproduce verification

From the repository root, with the existing stable binaries:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
P=experiments/ho-auto-policy
python3 "$P/native-verify.py" suite --output /tmp/ho-native-suite.json
python3 "$P/native-verify.py" scheduler --output /tmp/ho-native-scheduler.json
python3 "$P/native-matrix.py" ho --jobs 2 --output /tmp/ho-native-ho.json.gz
python3 "$P/native-matrix.py" reactive --jobs 2 --output /tmp/ho-native-dashboard.json.gz
python3 "$P/native-matrix.py" regression --jobs 1 --output /tmp/ho-native-regression.json
python3 "$P/native-matrix.py" regression --sanitize --jobs 2 --output /tmp/ho-native-regression-sanitized.json
python3 "$P/native-matrix.py" ho --sanitize --jobs 2 --output /tmp/ho-native-ho-sanitized.json.gz
python3 "$P/native-matrix.py" reactive --sanitize --jobs 2 --output /tmp/ho-native-dashboard-sanitized.json.gz
python3 "$P/native-dashboard-cleanup.py" --jobs 2 --output /tmp/ho-native-dashboard-cleanup.json
python3 "$P/native-churn.py" --jobs 2 --output /tmp/ho-native-churn.json
```

## Timing runner

No benchmark sample was collected. All three timing groups support `--build-only`; this compiles the timing binaries and does not execute them. Run real timing only in the coordinated quiet window, on one allowed CPU. The runner uses uninstrumented GCC O3 binaries, compares each workload's digest and semantic oracle with the matching count artifact, and saves all adjacent AB/BA samples and the median right/left ratio. For double and shared fallback controls, the runner creates 1,024 fresh owners per round, measures only the event, verifies every owner and shared source and releases them before the next round. There are 64 rounds per sample.

Targeted commands for the coordinated timing window. To compile without timing, add `--build-only`:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
P=experiments/ho-auto-policy
CPU=$(python3 -c 'import os; print(min(os.sched_getaffinity(0)))')
# Adverse scan case: prior forced HO and the new omitted flag, each against explicit 0.
python3 "$P/native-matrix.py" ho --timing --counts "$P/native-ho-counts.json.gz" \
  --cpu "$CPU" --pairs 12 --scheduler 0 --variant both-stores/off --case map-scan-sparse \
  --output /tmp/ho-native-scan-timing.json
# Ready4 managed lists and map/scan control. Auto versus explicit 0.
python3 "$P/native-matrix.py" ho --timing --counts "$P/native-ho-counts.json.gz" \
  --cpu "$CPU" --pairs 12 --scheduler 4 --comparison off=auto \
  --variant both-stores/off --variant both-stores/both --variant off/both \
  --case list-sparse --case list-dense --case list-active32 --case list-dormant4064 --case map-scan-sparse \
  --output /tmp/ho-native-ready-timing.json
# Fallback controls, including explicit on in scan and omitted/optout at ready4.
python3 "$P/native-matrix.py" regression --timing --counts "$P/native-regression.json" \
  --cpu "$CPU" --pairs 12 --output /tmp/ho-native-fallback-timing.json
# Archived actual dashboard, all three application cases.
python3 "$P/native-matrix.py" reactive --timing --counts "$P/native-dashboard-counts.json.gz" \
  --cpu "$CPU" --pairs 12 --comparison off=auto --variant both-stores/off --variant both-stores/both \
  --output /tmp/ho-native-dashboard-timing.json
```

# Spreadsheet baseline preparation

The eight Wasm modes and JS control passed the production and counted workbook oracle. The five newly built modes also passed the production DOM oracle. The three existing modes reuse their verified artifacts, including the separate phase builds. Preparation and verification were untimed. The completed measurements are in [the results report](../results/README.md).

Prepared scratch: `/tmp/rizzo-spreadsheet-dense-baseline.wtSFYy`. Full Node verification is in `verification.json` there. The compact [verification summary](verification-summary.json) retains every exact seeded batch, effective edit count, publication count, actual per-formula evaluation count and mode-specific scheduler visit count. [Build manifests](manifests/) retain the compiler and Emscripten invocations and generated artifact hashes for the five newly built modes.

## Builds

All new modes use the source archive at 7df0527 and the compiler executable at `/tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe`. The compiler uses the archive's stdlib. Candidate compiler source is unchanged between 966f97f and 7df0527. The published reference uses the previously verified c299016 compiler and runtime. The JS engine, Wasm adapter, shared store, grid renderer, spreadsheet formulas, HTML and lock file are unchanged between the published and candidate commits.

| Mode | Compiler | Scheduler | Destination | Defer | Stable tail | Channel heads | HO |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| published-scan | published defaults | 0 | 0 | 0 | 0 | 0 | 0 |
| published-ready | published defaults | 4 | 0 | 0 | 0 | 0 | 0 |
| candidate-default-scan | candidate defaults | 0 | 0 | 0 | 0 | 0 | 0 |
| lean-scan | lean | 0 | 1 | 0 | 0 | 0 | 0 |
| lean-ready | lean | 4 | 1 | 1 | 2 | 0 | 1 |
| lean-delta | lean | 3 | 1 | 0 | 2 | 0 | 0 |
| lean-ready-no-ho | lean | 4 | 1 | 1 | 2 | 0 | 0 |
| lean-ready-no-dest | lean | 4 | 0 | 1 | 2 | 0 | 0 |

The lean compiler settings are `RIZZO_REUSE_MODE=hybrid RIZZO_PERCEUS=off RIZZO_LIST_PERFORMANCE=both RIZZO_TYPED_BACKEND=off`. The candidate default compiler has all four settings unset. The explicit scan scheduler flag in new scan builds selects the default algorithm and exports scheduler metadata. Ready and delta use the compatible flags in the existing candidate profile. The HO policy header selects destination HO only for scheduler 4 with destination enabled.

The explicit no-HO opt-out has byte-identical production and counted Wasm and loaders to lean-ready. It is not an independent timing mode for this workbook. The no-destination build differs and remains useful. None of the new modes changes the actual spreadsheet workload or host inputs. The regular Vite build uses the existing unrelated app artifacts from the prior lean-ready archive.

## Exact work

Each case starts with a fresh workbook, with the first twelve rows and eight columns visible. Ordered actions use the existing `makeTrace` and seed `0x9b3472a1`. A replay ends at the settled result of its last batch. Restoring final touched values to their original values occurs outside measured replay intervals.

| Rows | Scenario | Batches | Actions | Effective | Formula calls | Published projections |
| ---: | --- | ---: | ---: | ---: | ---: | ---: |
| 128 | sparse | 64 | 68 | 60 | 224 | 3 |
| 128 | dense | 12 | 13 | 13 | 1,664 | 11 |
| 128 | switch | 32 | 96 | 96 | 160 | 4 |
| 128 | churn | 32 | 72 | 72 | 169 | 20 |
| 128 | diamond | 32 | 64 | 64 | 256 | 3 |
| 1280 | sparse | 64 | 68 | 60 | 224 | 2 |
| 1280 | dense | 12 | 13 | 13 | 16,640 | 11 |
| 1280 | switch | 32 | 96 | 96 | 160 | 1 |
| 1280 | churn | 32 | 72 | 72 | 172 | 0 |
| 1280 | diamond | 32 | 64 | 64 | 256 | 0 |

Every mode has the same formula counts per batch and column. The dense case changes the single global source 13 times; batch index seven changes it and changes it back. That batch evaluates 2,560 dependent formulas at 1,280 rows and publishes nothing. All other dense batches evaluate 1,280 formulas and publish once. Each row starts with five formula calls, so initialization and replay counts are separate. JS counts action checks and dependency queue visits; Wasm counts runtime scheduler signal visits. Do not equate the two visit counters. For the 1,280-row dense replay all scan modes report 116,493 visits, ready and delta report 16,653. Formula calls remain 16,640 in all modes.

The Node verifier checks each batch and each individual action in separate lifetimes against the independent workbook oracle: full workbook values, actual effective action count, visible projection, publications, reset and disposal. Each variant passes 970 operations over 20 lifetimes in both production and counted modules, with SHA-256 `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Counted runs read actual generated formula body counters. Wasm's dense counter is derived from the total minus the five other formula counters because the original stats ABI does not export D separately.

The browser verifier checks all 344 replay batches with the actual production DOM, including cells, selector, attachment and global input controls. It checks the fetched Wasm bytes and confirms that the JS page fetches no Wasm. Every engine has digest `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`. Seven phase builds (all distinct modes) match their production DOM reports. Phase builds retain the exact production Wasm binary and loader and apply the prior experiment's frontend-only phase patch. No product source or installed bundle was changed.

## Prior measurements

The earlier matched [production and phase results](../../web-research-evaluation/spreadsheet/results.md) remain the historical comparison. The 1,280-row dense warm median replay times in milliseconds were:

| Mode | Node core / total | Browser core / total | Paired browser JS core / total |
| --- | --- | --- | --- |
| published-scan | 3.343 / 3.352 | 3.490 / 3.595 | 0.135 / 0.205 |
| published-ready | 3.775 / 3.783 | 4.040 / 4.135 | 0.145 / 0.215 |
| lean-ready | 3.019 / 3.029 | 3.455 / 3.540 | 0.145 / 0.220 |
| JS | 0.256 / 0.259 | see paired JS | see paired JS |

The earlier phase results separate the synchronous DOM work from engine execution. The new candidate scan and delta times are not known before the quiet period. The equal formula counts rule out different formula evaluation counts as the explanation for the previous dense gap, not differences in implementation cost per call.

## Reproduction and quiet period

At the repository root:

```sh
B=experiments/spreadsheet-dense-followup/baseline
S=$(cat "$B/scratch-path.txt")
# For a fresh build:
# S=$(mktemp -d /tmp/rizzo-spreadsheet-dense-baseline.XXXXXX)
# "$B/prepare.sh" "$S"
# "$B/run.sh" "$S" verify
# SHEET_MODES=js,candidate-default-scan,lean-scan,lean-delta,lean-ready-no-dest "$B/run.sh" "$S" phase-prepare
# Use only during the coordinated quiet window:
export SHEET_MODES=js,published-scan,published-ready,candidate-default-scan,lean-scan,lean-ready,lean-delta,lean-ready-no-dest
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
"$B/run.sh" "$S" node 21 0
# Focus browser runs on large dense and the candidate controls.
export SHEET_ROWS=1280 SHEET_SCENARIOS=dense
export SHEET_MODES=js,candidate-default-scan,lean-scan,lean-ready,lean-delta,lean-ready-no-dest
"$B/run.sh" "$S" browser 21 first
# If attribution is needed, use separate probe builds for lean-ready and the best alternative.
export SHEET_MODES=js,lean-ready,lean-delta
"$B/run.sh" "$S" phase 21 first
```

The Node runner rotates engine order per case and sample. The browser runner pairs JS and Wasm in the same production bundle, alternates first engine each round, and visits bundles serially in the requested mode order. Reverse the Wasm mode list for replication and select a new output suffix. There are three untimed preconditioning replays. Each of the 21 recorded samples captures one replay, starting and ending at oracle-checked visible projections. The Node runner also supports seven fresh-process cold trials with `node 21 7`; they are unnecessary for this steady-state dense question. Retain the raw JSON and medians and p95. Do not time while builds, counter verification, other browser jobs or benchmarks are running. Never combine historical timings and current samples into one distribution. A new browser run of the complete old matrix, trusted input trials, startup or profiles is not needed here.

The production runner uses the existing `store.measure` and `app.transact` without source changes. Core starts after Wasm packing and ends after application; bridge is total minus core. Node uses a no-op subscriber and has no DOM. Browser total includes synchronous rendering and control updates. Outer includes the replay loop and timing record creation, not resets, verification, layout or paint. Both runners retain per-batch core, bridge and total records.

The optional phase runner uses the earlier [phase instrumentation](../../web-research-evaluation/spreadsheet/PHASES.md). Preparation includes packing; projection includes collection/comparison; publication measures subscriber dispatch excluding callback duration; subscriber measures the actual grid callback; controls measures global and row-control updates; DOM equals subscriber plus controls. Other is the remainder including action bookkeeping and timing overhead. It checks the additive identities and expected publication flag for every batch. Probe overhead changes execution, so compare phase attribution within that report rather than subtracting across production and phase medians.

## Later experiment-local runtime variants

Build one variant at a time from the same pinned compiler with a directory of replacement runtime files relative to `src/runtime`. The archive gets the overlay; the repository runtime stays unchanged.

```sh
SHEET_BASE_MODE=lean-ready-rebuild SHEET_RUNTIME_OVERLAY=/path/to/runtime-overlay \
  SHEET_RUNTIME_FLAGS='-DVARIANT_FLAG=1' "$B/prepare.sh" "$S" ready-variant
export SHEET_MODES=js,lean-ready,ready-variant
"$B/run.sh" "$S" verify "$S/variant-verification.json"
# Only if attribution is needed:
"$B/run.sh" "$S" phase-prepare
# During quiet period:
export SHEET_VERIFICATION="$S/variant-verification.json"
"$B/run.sh" "$S" node 21 0 "$S/variant-node.json"
"$B/run.sh" "$S" browser 21 variant
```

Use `lean-delta` or `lean-scan` as the base profile if appropriate. The additional flags must not override the base scheduler or profile metadata. The build retains a runtime hash manifest when given an overlay. The new artifact must pass the complete Node and browser verification before timing. Outputs default to fresh scratch filenames and the runner refuses overwrite. The example overlay workflow has not been exercised with a new variant here; baseline builds and verification are complete.

### Import externally built modules

If a worker already has a named archive in the baseline scratch with a valid `MODE.sha256` manifest and `mode.json` declaring the scheduler and experiment flags, no registration or rebuild is needed. For example, `lean-ready-front-order` already has this layout.

For artifacts compiled in a different scratch directory, register the complete set of four modules by path:

```sh
"$B/run.sh" "$S" register lean-ready-retained-capture /path/to/worker/web/src/generated 4 11
```

The argument can be an archive root, a web root, the generated directory, or a file inside the generated directory. Registration copies the production and counted Wasm and loaders, checks the copied hashes, and builds the same unmodified production frontend with Vite. It retains the worker's original path and hashes and does not rebuild the compiler or runtime. If the worker has a combined archive, its existing native artifacts remain untouched.

Verify the actual variants against the lean-ready and JS controls in one report:

```sh
export SHEET_MODES=js,lean-ready,lean-ready-front-order,lean-ready-retained-capture
"$B/run.sh" "$S" verify "$S/alternatives-verification.json"
# Optional phase attribution preparation (before the quiet window):
"$B/run.sh" "$S" phase-prepare
# Only after all workers have stopped verification and builds:
export SHEET_VERIFICATION="$S/alternatives-verification.json"
export SHEET_ROWS=128,1280 SHEET_SCENARIOS=dense,sparse,switch,churn,diamond
"$B/run.sh" "$S" node 21 0 "$S/alternatives-node.json"
export SHEET_ROWS=1280 SHEET_SCENARIOS=dense
"$B/run.sh" "$S" browser 21 alternatives
```

The registration path has been smoke-tested with a read-only copy of the existing lean-ready modules. The actual variant oracles and timings must use the workers' distinct compiled modules.

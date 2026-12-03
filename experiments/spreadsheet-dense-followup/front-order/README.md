# First-node notification order

The isolated lean ready 4 candidate passed the valid-program differential checks. The preparation and verification were untimed. The completed serial timing is in [the results report](../results/README.md). The exact change is in `front-order.patch`, derived from `../scheduler/count.sh`. All runtime edits are in this experiment's ignored `artifacts/runtime` copy. The candidate archive links to that copy. The checked-in runtime, prior archives and active web were not changed.

## Proof scope

For a valid mode-4 candidate update, the list of live, linked signals and the ready-block slots encode the same order. The first live signal strictly precedes every other live signal, and does not precede itself. Hence the source's first-node test is equivalent to `rz_heap_block_before(source, owner)` for every installed dependency if the source is first. Otherwise the patch calls the original order predicate.

- `src/runtime/heap.h:169-234` removes a signal from its block and detaches subscriptions before unlinking it. A clock's Later owns the source. `heap_index.h:498-509` removes the transitioning owner's old edge when its consumed Later releases the source. Residual unexpected dependents disable the index in `heap.h:194-197`. Disabling the index also ends candidate use and clears the subscriptions in `heap_index.h:707-716`.
- During advance, new signals link immediately before the cursor and can defer block registration and subscription attachment. `heap.h:385-455` updates the current signal, refreshes its index, notifies, and then attaches survivors. `heap_index.h:863-877` attaches that prefix after notification. Deferred owners do not have installed subscriptions. A surviving earlier insertion makes the source's first-node test false, even if it has no block yet.
- `heap_blocks.h:278-320,379-403` keeps block slots in list order and compares slots, adjacent blocks or ranks. The notification loop has no callback or mutation of the linked heap. `heap_index.h:98-102` and `heap_blocks.h:405-443` only set ready bits, update ready-tree metadata and later pop the first ready signal. Thus computing first-node membership once per notification is sufficient. The dependent-list traversal, WATCH/SOME handling, trigger mask, enqueue calls, deduplication and candidate pop order are unchanged. Effects and retirement occur in advancement, outside this loop.

The argument assumes the existing valid-program ownership and active-index invariants. It is not a proof of every scheduler invariant or of behavior on malformed programs. The patch does not change scheduling modes 0 to 3 or the scan fallback. It does not establish an elapsed-time improvement.

## Reproduction

The scripts use the baseline scratch archive, its pinned compiler and its toolchain. The baseline and candidate production/count Wasm builds use byte-identical emitted C, workbook model, host and frontend. The candidate rebuilds the exact two original emcc commands with the isolated runtime. Separate count-only Wasm builds use the existing clock delta and ready block counter exports.

```sh
cd experiments/spreadsheet-dense-followup/front-order
# Prepare a new baseline scratch first; do not reuse or replace the recorded candidate.
scratch=$(mktemp -d /tmp/sheet-front-order-baseline.XXXXXX)
bash ../baseline/prepare.sh "$scratch"
export FRONT_ORDER_OUTPUT=$(mktemp -d /tmp/sheet-front-order-replay.XXXXXX)
bash prepare.sh "$scratch"
bash native-test.sh
bash regression.sh > "$FRONT_ORDER_OUTPUT/regression-results.txt" 2>&1
bash wasm-counts.sh
SHEET_MODES=js,lean-ready,lean-ready-front-order \
  bash ../baseline/run.sh "$scratch" verify "$scratch/verification-front-order.json"
SHEET_MODES=js,lean-ready-front-order \
  bash ../baseline/run.sh "$scratch" phase-prepare
```

The recorded phase verification used the same runner and existing phase-only frontend patch. The initial phase verification invocation omitted the JS control and failed its argument assertion. The phase build had succeeded; rerunning its verify-browser command with the JS control passed. Both browser verification JSON files are byte-identical.

The native driver emits the effective action count and all workbook cells on every action. Native optimized production, counted, sanitized production and sanitized counted binaries compare every emitted word with the independent oracle. The JS model also compares every word with the oracle. Native ASan and UBSan use non-PIE, halt on error and detect leaks. The source of every native build is the exact prepared spreadsheet C, not a handwritten model.

The ordinary scheduler regression uses the pinned compiler with the lean build flags and the existing scheduler model, C test, destination test and channel/stable-tail probes. Scan is the differential reference. All 17 mode-4 configurations in the regression script, including lean with higher-order destination adapters disabled, compare identical deterministic traces and three 20,000-input churn traces. The effect output matches the existing fixed expected sequence. Source retirement, watch masks, shared Later effects, model lifetimes, allocation fallback and heap/edge cleanup checks pass. The script does not run the nested-update rejection test or research malformed programs.

## Exact counts and outputs

Each scenario uses the 1,280-row workbook. Native and Wasm counts agree for the listed scheduler work.

| Scenario | Actions | Baseline order steps | Candidate order steps | Candidate visits | Dependent edge visits | Ready tree steps |
|---|---:|---:|---:|---:|---:|---:|
| Dense | 13 | 242827 | 0 | 16653 | 16640 | 74672 |
| Sparse | 68 | 280 | 280 | 280 | 280 | 1826 |
| Switch | 96 | 160 | 160 | 224 | 160 | 2517 |
| Churn | 72 | 483 | 483 | 180 | 180 | 1478 |
| Diamond | 64 | 320 | 320 | 320 | 320 | 2052 |

Native counts include every heap statistics field. The first-node test was true on all 13 effective global writes. The dense formula count remains 16,640 and the heap visits remain 16,653. All other native counters and all other exported Wasm counters match within their respective platform. Every output word matches in all 40 native scenario/build comparisons and 10 extra-export Wasm comparisons. Native and Wasm output SHA-256 hashes agree for all five scenarios. Each lifetime disposes to zero live nodes and edges where counted.

The baseline's full Node verification independently passed for JS and both lean modes, production and counted: 970 actions/batches and 20 lifetimes per mode/build, workbook/oracle hash `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. The regular and phase browser verifications each passed 344 batches and the DOM/oracle hash `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`. No oracle, workload or frontend changes were needed.

Evidence:

- `source-hashes.txt`, `front-order.patch`, `lean-ready-front-order.args`, `lean-ready-front-order.sha256` identify the exact sources, build commands and timing bundle.
- `native-results.json`, `wasm-counts.json`, and the accompanying binary manifests record the independent counts, complete output hashes and disposal state.
- `regression-results.txt` records the sanitizer differential trace hashes, error-free checks and probe results. Raw trace and effect files remain in `artifacts/regression`.
- `verification.json` and the two browser verification JSON files record full values and DOM checks from the unchanged baseline verification workflow.

## Timing handoff

Add `lean-ready-front-order` to `SHEET_MODES` in the existing baseline runner. The mode is in the scratch path in `scratch-path.txt`, with scheduler/experiment flags `[4,11]`. Its production Wasm SHA-256 is `a6ea00bcb78ab3dfc4676c0fb7aa7a2849958ebfe107461b85f98a0f2933434f`. Use `SHEET_VERIFICATION=$scratch/verification-front-order.json` for the Node runner with JS, lean-ready and lean-ready-front-order; use the regular and phase candidate archives for the browser runner. If combined with other baseline modes, use a combined verification file with all requested modes and matching artifact hashes. Native binaries remain in `artifacts/native`, but their full-word output driver is for checking values rather than timing the core.

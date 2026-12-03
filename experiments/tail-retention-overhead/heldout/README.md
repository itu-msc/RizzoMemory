# Held-out workbook controls

Prepared at `07cd28629c216d8244e5d52abdb98ba15a521766`. No product edits or builds. All eight production and counted modes reuse the pinned native executables and Wasm artifacts in `/tmp/rizzo-tail-automatic.MVgMNq`. The independent JS oracle is the archived `product-ready/web/src/spreadsheet/workbook.js`, SHA-256 `4baf2035bab9309ebfe1f17fef4389cd4c340ace3d675eee20d3c492b7bbb137`. The product compiler pin is 966f97f9eb490d6582877c2b299e084f88e9c874; the six new modes use the same scalar-specialized generated C. The exact loader, Wasm, native executable, source and manifest hashes are in `artifacts.json`.

## Held-out design

Three sizes (73, 431, 997 rows) differ from the training sizes (128 and 1280). Five deterministic plans at each size contain 80 valid transactions each. Every plan uses the same local actions for a given size, including switch changes, updates to both branches, child attachment changes, diamond updates and repeated writes to a row. Every effective global write occurs in the same transaction as local work. The burst and striped plans with 32 global writes differ only in the placement of those writes. One block has 16 active transactions and four controls: an empty transaction, equal global and local writes, a disconnected-channel write followed by an equal repeat, and an equal local write. Idle means no work inside a valid transaction, not elapsed idle time.

| Plan | Effective global writes | Global duty per transaction |
| --- | ---: | ---: |
| local-only | 0 | 0% |
| local-striped | 4 | 5% |
| broadcast-striped | 32 | 40% |
| broadcast-burst | 32 | 40% |
| broadcast-heavy | 56 | 70% |

The fixture contains the exact initial workbook, batch actions, effective count, and every cell after each transaction and each reset. Reset restores every changed input, selector, attachment and global/disconnected value in valid batches of at most 64 edits. All 15 fixture hashes and counts are in `manifest.json`. The runner checks the manifest before executing any artifact.

## Static profile selected before timing

The adaptive scheduler experiment at local commit 924906e concluded that the per-event edge budget did not establish a reproducible advantage over static selection. Even the impossible per-position oracle scarcely improved sparse dashboard mode 4; scan with an index still paid index maintenance, and the dense workbook favored delta over static scan while the dense dashboard favored scan. See `git show 924906e:experiments/adaptive-scheduler/README.md`, sections "Native timing and crossover" and "Cheap indicators and next steps". Density is not a universal scheduler threshold.

For mixed interactive applications, use ready4, scalar specialization and fusion. Preselect retention only for a declared certified stable scalar recurrence expected to account for at least 50% of successful root advances. The parent supplied the 50% cutoff before measurement. No speed samples informed this decision. The independent count sample uses the existing `profile-ready-f1-t1/lean-ready/native-profile` (SHA-256 `e4be9a033c97303d8c123ab4b86fe64c171458a168f3e468ef5f70c826d02b8d`) in verify mode. The profiler counts successful root advances after the tick check, and replacement hits after the eligibility check, before applying the retained tail. The denominator excludes setup, reset and disposal. Each hit count equals rows times the number of effective global writes, which independently checks the declared stable global recurrence. The runtime still checks actual eligibility on each advance.

| Rows | Local only | Local striped | Broadcast striped | Broadcast burst | Broadcast heavy |
| --- | ---: | ---: | ---: | ---: | ---: |
| 73 | 0% | 37.48% | 81.94% | 81.94% | 88.35% |
| 431 | 0% | 78.08% | 96.42% | 96.42% | 97.83% |
| 997 | 0% | 89.18% | 98.42% | 98.42% | 99.05% |

The frozen `profile-selection.json` records the integer counts and selection for each case. Four cases choose ready-f1-t0, eleven choose ready-f1-t1. A 5% global write duty need not be a 5% eligible-advance fraction. Keep both product baselines, scalar/fusion retention pairs and scan controls in the full comparison; do not select a fresh threshold or switch per event after seeing held-out speeds.

## Verification evidence and commands

All 15 fixtures passed 240 native production/counted checks, 270 Node production/counted checks including JS, and 270 Chromium production/counted checks including JS. The browser fixture uses the identical pinned Wasm and the actual workbook/store/engine wrappers, served on a temporary loopback listener that closes after verification. Node and browser check effective actions, the complete workbook after every batch, visible projection, publication count and values, reset, and disposal. Native checks every cell and effective count against the binary oracle. Counted Wasm additionally checks no live scheduler edges after disposal. The product DOM permits only the two training sizes in its reset API; the Chromium fixture tests core and store bridge, not DOM, layout or paint. No product changes were made to accommodate held-out sizes.

Preparation collected no timing samples. Exact fixture and verification paths:

- `/tmp/rizzo-tail-heldout-07cd286-v3-fixtures/manifest.json`: `4db6ad41c0509d07b08296c6f77ff3867521bd18818478f0be1e9b942d0c03c7`
- `/tmp/rizzo-tail-heldout-07cd286-count.json`: `f9a654cfb833ac272afb84fd075f7e9d918142cea92290e778cd075363569761`
- `/tmp/rizzo-tail-heldout-07cd286-verify.json`: `2203f40bcc458fa2211037c87d513813f92941df6ba597849f7018dfab8a30a4`
- `/tmp/rizzo-tail-heldout-07cd286-browser-verify.json`: `fb30ae734a58f6087c4c69c025c30155256bde423c36c4f0b3a3d30383f8efa7`

Reproduce correctness with fresh output names. Run only from this checkout with Node 24.21.0. Browser also pins the exact prior Chromium 159 executable.

```sh
H=experiments/tail-retention-overhead/heldout
S=/tmp/rizzo-tail-automatic.MVgMNq
F=$(mktemp -d)/fixtures
node "$H/generate.mjs" "$S" "$F"
cmp "$F/manifest.json" "$H/manifest.json"
node "$H/run.mjs" count "$S" "$F" "$F-count.json"
node "$H/run.mjs" verify "$S" "$F" "$F-verify.json"
node "$H/browser.mjs" verify "$S" "$F" "$F-browser-verify.json"
```

The serial timing used the following commands. [Held-out results](../results/heldout/README.md) retain the samples. Run only in the parent's agreed quiet window, serially. Use the verified existing fixtures or rerun the exact correctness checks above. Output must not exist. Each case gets three precondition replays and 21 warm samples. Reverse the mode order for the second block; rotate the eight Wasm/native modes by case index. Native uses the existing driver and monotonic nanoseconds around host apply. Node and Chromium use milliseconds from the actual store measure call, with core, bridge, total, outer and per-batch records. The common runner verifies every cell outside timing before each timed series, and checks full final and reset workbooks outside the timed interval. These are warm complete-trace samples, not cold-start or browser DOM measurements.

```sh
H=experiments/tail-retention-overhead/heldout
S=/tmp/rizzo-tail-automatic.MVgMNq
F=/tmp/rizzo-tail-heldout-07cd286-v3-fixtures
export HELDOUT_VERIFICATION=/tmp/rizzo-tail-heldout-07cd286-verify.json
export HELDOUT_BROWSER_VERIFICATION=/tmp/rizzo-tail-heldout-07cd286-browser-verify.json
# Set this only once the coordinator has confirmed the quiet window.
export CONTINUATION_QUIET_WINDOW=confirmed
O=$(mktemp -d)
for order in forward reverse; do
  node "$H/run.mjs" time "$S" "$F" "$O/native-node-$order.json" "$order" 21
  node "$H/browser.mjs" time "$S" "$F" "$O/chromium-core-$order.json" "$order" 21
done
```

Reports bind the exact fixture and artifact hashes and runner source hashes. The timing entry points require the matching held-out verification report, not the old training report. They retain all raw samples; no filtering or held-out policy fitting.

# Reviewed compiler and runtime profiles

The [experiment publication index](publication-index.md) maps the separate research histories and their reproduction instructions.

This experimental branch integrates the reviewed Rizzo compiler and runtime source used by the local publication candidate. It remains an experimental branch. The raw compiler and runtime defaults do not change.

## Scope and provenance

The integration starts at the existing experimental/rizzo commit `c29901622b79af3fc0fc033aefde8a5b49fd8168`. The source is selected from the reviewed local publication commit `89195917385e35cfecf68fab9669f60cf3674eb8`. The original source tree identities are:

- `src`: `9f7c450017fe9b513e2b1bf72b73a044ae791e86`
- `web`: `c103438b6df530b2510d12be878c5db735a7665b`

The local publication consolidates independent work on reuse policy, list performance, typed arithmetic, destination passing, automatic higher-order forwarding, deferred ready blocks, singleton clock refresh, Delay fusion, scalar continuations and unique tail replacement. Its three continuation implementation histories are `d6bd48ac531411d758e69d03b24de9c312fb5461`, `0bb98410bead0d1cee9c32349e287b16160a2654` and `07cd28629c216d8244e5d52abdb98ba15a521766`.

The local branches retain exact compiler binaries, generated C, raw timings, operation counts, oracles, sanitizer logs and Council reviews. Those large generated evidence archives are not included in this remote integration or its new ancestry. The local commit identifiers are provenance references, not a promise that those Git objects are reachable from the remote. [Reproduction instructions](publication-replay/README.md) describe fresh builds and representative checks with the included source. Exact historical binary and timing reproduction also depends on the original local toolchain and artifacts.

## Select a profile

The raw defaults remain eager reuse, Perceus off, typed backend off, list performance off, scalar continuations off, scan, destination off, HO off, Delay fusion off and tail replacement off. The modes and defaults are independent.

The local [profile wrapper](research-candidate/profile-run.sh) selects hybrid reuse, Perceus off, list performance both, typed backend off and channel heads off. The named profiles are opt-ins; none changes the user's global configuration.

| Profile | Scheduler | Destination | Defer blocks | Stable tail | Automatic HO | Scalar | Fusion | Retention |
|---|---:|---:|---:|---:|---:|---|---:|---:|
| scan | 0 | 1 | 0 | 0 | off | off | 0 | 0 |
| delta | 3 | 1 | 0 | 2 | off | off | 0 | 0 |
| ready | 4 | 1 | 1 | 2 | on | off | 0 | 0 |
| dense | 4 | 1 | 1 | 2 | on | int | 1 | 1 |

The automatic HO policy enables forwarding only when destination passing and scheduler 4 are selected. An explicit `RZ_HEAP_DESTINATION_HO` value overrides it. Explicit compiler options and C defines have precedence over profile-supplied flags. See the independent [HO policy header](ho-auto-policy/ho-auto.h) and [C wrapper](research-candidate/profile-cc.sh).

From the repository root, using the compiler and web toolchains described in the repository:

```sh
opam exec -- dune build src/bin/main.exe
P=experiments/research-candidate/profile-run.sh
"$P" scan _build/default/src/bin/main.exe examples/quit.rizz -o /tmp/rizzo-scan
"$P" ready _build/default/src/bin/main.exe examples/quit.rizz -o /tmp/rizzo-ready
"$P" dense _build/default/src/bin/main.exe examples/quit.rizz -o /tmp/rizzo-dense
# Dense compiler and continuation options with scan scheduling:
RZ_HEAP_SCHEDULER=0 "$P" dense _build/default/src/bin/main.exe examples/quit.rizz -o /tmp/rizzo-scan-dense
```

The typed backend and general Perceus stores remain independent choices, not enabled by these profiles. Use the matched scan and ready settings before measuring their scheduler tradeoffs; the auto policy can differ between them, so use explicit equal-HO controls where forwarding is active.

## What the compiler optimizations do

The lean list and reuse options reduce ownership work without implying that every object is unique. Reset and reuse retain their ordinary shared path. The typed backend only selects integer bodies that meet its typed arithmetic conditions. Destination passing retains the boxed ABI and falls back when the existing result cannot fill the destination. The HO certificate is an exact forwarding shape, not a generic callback optimization.

The dense options are three separable refinements:

- Delay fusion eliminates a temporary PAP from an exact compiler-certified root Delay thunk. The runtime acquires the capture before releasing its owner and advances the argument before invoking the same target.
- Scalar continuations specialize an exact map recurrence with a certified integer formula and immediate capture. The generic map remains available; typed raw arithmetic stays independent.
- Unique tail replacement retains the existing continuation graph only for the certified recurrence and four independently unique App, Delay, thunk PAP and Tail shells. The source is live, distinct, updated in the current epoch and has an immediate head. The formula runs anew at each tick; ordinary publication, notification and fallback remain.

See [the compiler recognizer](../src/lib/scalar_continuations.ml), [the C emitter](../src/lib/backend_c.ml) and [the runtime](../src/runtime/heap.h). A common clock or unchanged dependency descriptor does not imply that a continuation is equivalent. No unrestricted Later memoization, effect reordering or shared-tail retention follows from these changes.

The semantic scope is valid typed programs, defined signed Int64 arithmetic, single-threaded synchronous reactions and successful allocation. Allocation exhaustion equivalence, overflow outside defined operations, debug pointer-address output and universal runtime refinement are not claimed. A shape outside the certificate takes the ordinary path.

## Measured results and recommendation

All data in this section are historical local measurements of the pinned source, not a new benchmark of the remote integration. The timing evidence used serial paired or opposite-order runs on native and Node Wasm. Browser values are separate synchronous core measurements, not paint latency.

The large dense workbook performs 13 effective global writes and 16,640 formula evaluations at 1,280 rows. The prior native and Wasm count study agreed on:

| Configuration | Event allocation requests | Actual RC writes |
|---|---:|---:|
| Original lean ready | 83,252 | 316,368 |
| Delay fusion | 66,599 | 266,409 |
| Scalar and fusion | 66,599 | 199,849 |
| Scalar, fusion and unique retention | 39 | 169 |

The fresh publication timing at the same size gives the following dense/integrated-ready core median ratios in forward/reverse order:

| Runtime | Ratio |
|---|---:|
| Native | 0.375 / 0.372 |
| Node Wasm | 0.442 / 0.440 |
| Chromium | 0.444 / 0.424 |

The Node dense core remains approximately 5.35 times matched JavaScript. Sparse and churn controls have adverse medians or tails on some targets. Dense remains explicit rather than general.

The later independent workload challenge at local commit `c3bb926718898c0e4a4c054097a40c02a60c9d5a` revises the earlier recommendation of ready as a blanket general profile. It compares scan and ready at the same lean compiler settings, with dense options separately toggled for each scheduler. The existing C topology driver has no generated continuation certificate. Its ready/scan pooled individual-event median ratios are:

| Topology | Native forward / reverse | Node Wasm forward / reverse |
|---|---:|---:|
| Fixed 8 active, 0 dormant | 1.299 / 1.283 | 1.108 / 1.135 |
| Fixed 8 active, 100 dormant | 0.970 / 0.970 | 0.931 / 0.888 |
| Fixed 8 active, 1,000 dormant | 0.171 / 0.171 | 0.325 / 0.321 |
| Fixed 8 active, 100,000 dormant | 0.002 / 0.002 | 0.005 / 0.005 |
| Dense 8,192 active | 1.313 / 1.319 | 1.139 / 1.135 |
| Mixed 4,096 active, 12,288 dormant | 1.526 / 1.550 | 1.194 / 1.191 |

Below one favors ready. These are event medians, not paired process-mean ratios. At 100,000 dormant owners, ready won every adjacent process pair; Node paired scan/ready mean speedups were 43.21 and 39.95. The setup and index cost grows with the graph: the 100,000-dormant ready case requests 9,208,144 peak index bytes native and 5,406,944 Wasm. Requested bytes are not RSS. There is no universal density crossover: clustered and scattered cases with the same callback count differ, and the mixed case loses despite substantial dormancy.

The independently compiled reactive list-heavy and small map/scan cases favor scan on native. Native dynamic churn instead favors ready by cumulative step latency (paired ready/scan medians 0.475 and 0.459), with mixed Node results. Matching HO removes a confound: forced scan HO reproduces the managed-list allocation savings, and the measured equal-HO controls favor scan. That is not evidence to enable forced HO generally.

The dense list-heavy allocation count falls from 1,060,864 to 946,176 under either scheduler. The stock quarter-density map/scan count falls from 491,520 to 425,984. Thus the compiler savings do not require indexing. Pure-list controls have identical generated C, per-target allocation counts and no scheduler activity. Ready adds 6.8% linked native size and 14.5% Wasm size in that fixture, not a universal size constant. Elapsed negative controls vary even with identical instruction bytes. Do not attribute those time differences to scheduler work.

**Recommendation:** keep the raw scan default. Consider lean scan first for small, continuously active, allocation-heavy or memory-sensitive programs; ready for long-lived sparse graphs with a large dormant population and for demonstrated churn wins. Select dense explicitly where the certified recurrence occurs and the measured benefit justifies it. Test actual mixed graphs rather than choosing a scheduler by a single density threshold. The new independent challenge has no browser timing; the reviewed existing browser results remain separate evidence.

## Excluded research

The shared-dispatch/guard experiment (`74ca09f`), direct publication (`90a4ada`) and batched frontier (`6eac5d5`) remain separate local results. They are not integrated. The interval activation prototype cut ready-tree visits by 42.2% against first-live shortcut alone, but improved large dense native/Node medians only 2.0–3.5%, with inconsistent Chromium results and repeated sparse regressions. The combined drain remains a model-only result. The earlier adaptive policy did not establish an advantage over the best static scheduler. No default or adaptive behavior changes follow from those results.

## Formal work and limits

Separate local Lean research uses the pinned [Rizzo semantics by Patrick Bahr](https://github.com/pa-ba/rizzo-metatheory/blob/fcc4ea1478bbe9bbc88324eba4bf6450721bfae4/Rizzo/Semantics.lean), Lean 4.30.0 at `d024af099ca4bf2c86f649261ebf59565dc8c622` and Mathlib `c5ea00351c28e24afc9f0f84379aa41082b1188f`. Its independently reviewed local handoff is `ee89c35e835b5b76018dcc9c54ce99ef3a656b22` (separate repository; 75 modules and 893 named axiom reports). The handoff records abstract order and queue laws, rooted ownership and byte-memory models, and a restricted two-reaction Wait continuation representation and publication refinement for a scalar map fixture. It relates handwritten semantics and RC execution models rather than verified compiler output or actual C execution. Correspondence to generated C through the consumed-field interval remains open. The Rizzo tests supply empirical evidence, not that missing proof.

No separate Bahr source, proof repository or third-party license assumption is included in this integration. Reproducing the formal work requires lawful access to its separately pinned sources and local artifacts. Its commit is a provenance identifier, not an accessible download on this branch.

## Fresh integration verification

The source-only integration commit `5a79a7e6e665f31d573929c6541e4d295d974377` was verified before the final documentation review. Its product source and wrapper settings are identical to the approved publication source.

- Fresh native compiler with OCaml 5.3.0, Dune 3.20.2 and GCC 14.2.0: SHA-256 `cd9753d0e9680bf88a53a1a28a14f0f6423d06f73ac4aeffd4200a65f08694a9`. All four full Dune suites (raw default, scan, ready, dense) passed 194/194. Runtime macro checks confirmed the raw defaults and requested profiles.
- Five representative native ASan/UBSan scheduler profiles passed deterministic and ordered-effect traces, dynamic switching and three 20,000-input seeds. The 4,511-event block probe passed in five configurations. The archived exhaustive scheduler and continuation-specific matrices remain prior local evidence, not fresh repetitions. The Windows-only case is a no-op on Linux.
- Fresh scan, ready and dense web builds passed Wasm ABI smoke, the full spreadsheet oracle and 35/35 Playwright tests each. The extended clock-delta replay checked 2,214 batches across 36 lifetimes per production and counted variant. All actual fetched module hashes matched their builds; the dense module also matched the approved publication artifact. The Wasm build used the approved compiler executable SHA-256 `2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`.
- The new portable verification-only replay ran from the integration checkout using a fresh compiler build. All ten fixtures in native production and counted variants across four equal-HO profiles passed (80 checks). Node verified 970 operations and 20 lifetimes per engine/artifact. Each of four Chromium bundles passed 344 DOM batches per JS/Wasm engine with matching fetched Wasm hashes. The six compiled reactive and pure-list control cases passed across all five requested builds, including the compiler-policy control. The new replay was not timed.

Full logs, commands and artifact hashes are retained locally. These finite checks do not establish a universal C/Lean refinement, statistical latency guarantee or Windows runtime validation.

# Serial scalar continuation timings

The source-generated clone reduces the dense replay median in all 48 matched comparisons across native, Node and Chromium, both sizes, both fusion states, both typed settings and both run orders. With fusion enabled, large dense core medians fall by 8% to 16% in native, 10% to 15% in Node and 14% to 18% in Chromium. The typed integer option alone does not show a comparable repeatable large-dense benefit. Sparse and other controls show mixed results, including adverse tails. This supports testing conservative compiler specialization, not a claim that an automatic transform has been verified or timed.

## Measurement and provenance

The run used the source clone and original built from `d6bd48a` with compiler SHA-256 `5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`. All native and Node measurements use the same scratch pin. Chromium uses separately registered bundles containing the identical production Wasm modules and loaders. No counted artifact was timed.

Four blocks ran serially on 2026-12-03, 04:59:17 to 05:00:03 local time, on an AMD Ryzen 5 8600G, Linux 6.12.117, GCC 14.2, Node 24.21.0 and Chromium 159.0.8154.6. The log records increasing load averages (0.33 to 1.12 on the one-minute measure), not CPU isolation. Block order was fusion 1 forward, fusion 0 forward, fusion 0 reverse, fusion 1 reverse. Mode order was original-off, original-int, clone-off, clone-int, then reversed. Native rotates that order per case. Node inserts JS first and rotates per sample and case. The browser runs the modes serially; each bundle pairs and alternates its own JS and Wasm engines.

Each case has 21 retained warm samples after three untimed precondition replays. Both sizes run dense, sparse, switch, churn and diamond. The native interval sums the time inside `sheet_apply` across the trace. Node and Chromium report core, bridge, total (core plus bridge) and outer replay time. Node and Chromium include the 12-row visible projection, and Chromium includes DOM work in bridge. Native has no JS comparator. These targets have different timing boundaries and are not direct native-to-Wasm speedup comparisons. No cold, setup, memory or wrapper-only elapsed measurements were taken.

The analysis recomputed every recorded median and nearest-rank p95 (the 11th and 20th sorted values of 21) without removing samples or pooling blocks. It decoded the native fixtures, checked matching actions and resets against every Node and browser case, checked all batch sums and reported summaries, checked order and timestamps, and checked every artifact and verification binding. The reset edits restore the original inputs and the fixture reset ends in the initial full workbook state. The pinned runners assert the initial and final snapshots on every replay; native checks full cells and effective counts and disposes the workbook. Node and browser runners check visible snapshots in the timing loop. The full oracle verifications predate timing and are bound to the artifacts. They check 970 operations across 20 lifetimes for Node production and counted builds, and 344 DOM batches per engine for browser production. The browser runner also checks that JS fetches no Wasm and Wasm fetches one matching module.

The original scratch compiler and input manifest passed SHA-256 checks. The exact 16 copied browser timing reports match the original browser outputs byte for byte. The 546 archived browser members also match their manifest. See [verification.log](verification.log), [artifact hashes](stats/artifacts.csv) and [case orders](stats/orders.csv). Node and browser sample order is inferred from the pinned runner and metadata, not independently timestamped per sample.

## Dense improvement

Ratios below are candidate latency divided by reference latency. Values below 1 are better. Each cell shows forward median/p95, then reverse median/p95. Clone comparisons hold the typed option fixed; typed comparisons hold the source fixed. Times are trace sums, not time per batch.

| Target | Rows | Fusion | Clone/off | Clone/int | Typed/original | Typed/clone |
|---|---:|---:|---|---|---|---|
| native | 128 | 1 | 0.90/0.97; 0.88/0.90 | 0.88/0.82; 0.83/0.69 | 0.99/1.19; 1.04/1.26 | 0.97/1.00; 0.99/0.96 |
| native | 128 | 0 | 0.83/0.84; 0.84/1.01 | 0.85/0.85; 0.89/0.77 | 0.99/1.00; 1.00/1.06 | 1.01/1.01; 1.06/0.82 |
| native | 1280 | 1 | 0.84/0.82; 0.84/0.87 | 0.92/0.87; 0.86/0.83 | 0.97/0.99; 0.98/1.10 | 1.05/1.04; 1.00/1.05 |
| native | 1280 | 0 | 0.84/0.85; 0.84/0.86 | 0.82/0.87; 0.86/0.91 | 0.99/1.00; 0.99/0.98 | 0.97/1.01; 1.00/1.04 |
| node | 128 | 1 | 0.78/0.82; 0.79/0.84 | 0.87/0.80; 0.84/0.80 | 0.91/1.05; 0.93/0.93 | 1.01/1.03; 0.98/0.89 |
| node | 128 | 0 | 0.81/1.16; 0.82/0.81 | 0.88/0.75; 0.90/0.75 | 0.92/1.32; 0.87/1.07 | 1.00/0.85; 0.96/0.98 |
| node | 1280 | 1 | 0.85/0.88; 0.87/0.95 | 0.86/0.87; 0.90/0.90 | 0.98/0.99; 0.99/1.01 | 0.99/0.98; 1.02/0.95 |
| node | 1280 | 0 | 0.93/0.91; 0.89/0.90 | 0.90/0.90; 0.88/0.90 | 1.04/1.04; 0.97/0.96 | 1.01/1.02; 0.96/0.97 |
| chromium | 128 | 1 | 0.83/0.92; 0.80/0.90 | 0.74/0.71; 0.82/0.77 | 1.08/1.15; 0.94/0.97 | 0.95/0.89; 0.98/0.83 |
| chromium | 128 | 0 | 0.88/0.90; 0.91/0.75 | 0.98/1.01; 0.89/0.92 | 1.02/1.03; 1.15/0.91 | 1.14/1.17; 1.12/1.11 |
| chromium | 1280 | 1 | 0.86/0.90; 0.82/0.84 | 0.86/0.83; 0.84/0.88 | 1.01/1.00; 0.97/1.01 | 1.01/0.92; 1.00/1.07 |
| chromium | 1280 | 0 | 0.88/0.86; 0.89/0.90 | 0.90/0.91; 0.81/0.86 | 0.95/0.99; 1.06/1.03 | 0.97/1.04; 0.97/0.99 |

For 1,280 rows, fusion on, the original-off and clone-off absolute core times are below. Each entry is median/p95 in milliseconds.

| Target | Original forward | Clone forward | Original reverse | Clone reverse |
|---|---:|---:|---:|---:|
| Native | 1.617/1.809 | 1.364/1.489 | 1.643/1.676 | 1.383/1.458 |
| Node | 2.695/2.752 | 2.283/2.419 | 2.696/2.778 | 2.345/2.646 |
| Chromium | 2.720/3.080 | 2.340/2.785 | 2.895/3.170 | 2.370/2.660 |

The gain extends to total time: with fusion on, matched clone/original total median ratios range from 0.79 to 0.87 at 128 rows and 0.85 to 0.90 at 1,280 rows in Node; in Chromium the corresponding ranges are 0.74 to 0.88 and 0.82 to 0.87. Every dense clone core median improves; three of 48 core p95 comparisons worsen: native small unfused reverse off (1.01), Node small unfused forward off (1.16), and Chromium small unfused forward int (1.01). Node's corresponding total p95 is 1.20 in the adverse case. The dense effect is most consistent at large size.

Typed int improves the original small-dense Node core median by 7% to 13%, but not its p95 consistently. Large-dense original and clone core median ratios for typed int are near 1 across engines (0.95 to 1.06). Small-dense unfused Chromium clone-int is 12% to 14% slower than clone-off. Do not count typed gains twice or use typed int as a requirement for the clone gain.

### Fusion interaction

The two optimizations overlap in ownership work. Large-dense native clone-off core ratios are about 0.84 with and without fusion; Node is 0.85/0.87 fused versus 0.93/0.89 unfused, and Chromium is 0.86/0.82 fused versus 0.88/0.89 unfused. The clone works with fusion enabled and disabled. The interaction in measured latency is not consistently additive or multiplicative. The per-order interaction ratio in [fusion.csv](stats/fusion.csv) is (clone/original with fusion) divided by (clone/original without fusion), with separate typed-mode and p95 results. For 1,280-row core clone-off this is 1.01/1.00 native, 0.91/0.98 Node and 0.97/0.92 Chromium. The inverse direction in parts of the data does not contradict static counts; counts are not elapsed-time predictions.

## Sparse and other controls

The table gives the minimum and maximum ratio over both orders, both fusion states and both fixed typed/source settings. All control scenarios are included. This is an observed range, not a confidence interval.

| Target | Rows | Scenario | Clone median | Clone p95 | Typed median | Typed p95 |
|---|---:|---|---|---|---|---|
| native | 128 | sparse | 0.81 to 1.01 | 0.79 to 1.35 | 0.80 to 1.14 | 0.80 to 1.25 |
| native | 128 | switch | 0.81 to 1.18 | 0.77 to 1.24 | 0.79 to 0.99 | 0.77 to 1.21 |
| native | 128 | churn | 0.80 to 1.33 | 0.73 to 1.22 | 0.80 to 1.33 | 0.88 to 1.48 |
| native | 128 | diamond | 0.93 to 1.04 | 0.83 to 1.14 | 0.92 to 1.06 | 0.84 to 1.11 |
| native | 1280 | sparse | 0.95 to 1.03 | 0.97 to 1.18 | 0.94 to 1.04 | 0.83 to 1.28 |
| native | 1280 | switch | 0.96 to 1.25 | 0.97 to 1.59 | 0.86 to 1.06 | 0.84 to 1.47 |
| native | 1280 | churn | 0.93 to 1.02 | 0.81 to 1.18 | 0.99 to 1.07 | 0.86 to 1.16 |
| native | 1280 | diamond | 0.98 to 1.02 | 0.81 to 1.10 | 0.98 to 1.01 | 0.89 to 1.31 |
| node | 128 | sparse | 0.94 to 1.02 | 0.90 to 1.20 | 0.94 to 1.03 | 0.81 to 1.04 |
| node | 128 | switch | 0.86 to 1.04 | 1.00 to 1.25 | 0.91 to 1.10 | 0.89 to 1.14 |
| node | 128 | churn | 0.96 to 1.03 | 0.88 to 1.11 | 0.94 to 1.03 | 0.80 to 1.13 |
| node | 128 | diamond | 0.92 to 1.03 | 0.90 to 1.28 | 0.94 to 1.07 | 0.83 to 1.23 |
| node | 1280 | sparse | 0.96 to 1.03 | 0.77 to 1.49 | 0.96 to 1.03 | 0.84 to 1.26 |
| node | 1280 | switch | 0.97 to 1.02 | 0.93 to 1.16 | 0.96 to 1.02 | 0.89 to 1.05 |
| node | 1280 | churn | 0.97 to 1.01 | 0.95 to 1.10 | 0.96 to 1.01 | 0.86 to 1.05 |
| node | 1280 | diamond | 0.95 to 1.02 | 0.92 to 1.03 | 0.96 to 1.02 | 0.90 to 1.09 |
| chromium | 128 | sparse | 0.90 to 1.18 | 0.79 to 1.31 | 0.95 to 1.11 | 0.79 to 1.18 |
| chromium | 128 | switch | 0.94 to 1.06 | 0.91 to 1.26 | 0.88 to 1.13 | 0.90 to 1.33 |
| chromium | 128 | churn | 0.88 to 1.27 | 0.86 to 1.13 | 0.92 to 1.17 | 0.94 to 1.19 |
| chromium | 128 | diamond | 0.80 to 1.18 | 0.87 to 1.32 | 0.89 to 1.12 | 0.79 to 1.19 |
| chromium | 1280 | sparse | 0.89 to 1.11 | 0.85 to 3.70 | 0.80 to 1.06 | 0.26 to 1.26 |
| chromium | 1280 | switch | 0.88 to 1.06 | 0.79 to 1.20 | 0.88 to 1.07 | 0.83 to 1.21 |
| chromium | 1280 | churn | 0.80 to 1.08 | 0.84 to 1.20 | 0.86 to 1.15 | 0.79 to 1.12 |
| chromium | 1280 | diamond | 0.95 to 1.17 | 0.96 to 1.12 | 0.86 to 1.06 | 0.82 to 1.05 |

Large sparse native core medians are 0.035 to 0.040 ms across modes; Node is 0.065 to 0.072 ms, Chromium 0.080 to 0.100 ms. Small sparse medians are 0.031 to 0.040 ms native, 0.069 to 0.076 ms Node, and 0.085 to 0.100 ms Chromium. Browser timestamp changes often occur in 0.005 ms increments, a substantial fraction of these traces. The control results do not establish equivalence of speed or absence of regression. Important adverse examples:

- Native small unfused churn reverse clone-int is 1.33 times the original-int median; large unfused switch forward clone-off is 1.25 times the original-off median. The large fused switch reverse clone-int p95 is 1.59 times the original-int p95.
- Node large sparse unfused reverse clone-int core p95 is 1.49 times its original-int comparator. Node small fused switch forward clone-int total p95 is 1.50 times original-int. Large unfused switch reverse clone-off total median is 1.12 times original-off.
- Chromium small fused sparse clone-off core medians are 1.06 and 1.18 times original-off. Small fused churn clone-int medians are 1.27 and 1.08 times original-int. Large unfused sparse forward clone-off p95 is 0.425 ms versus 0.115 ms original-off (3.70 times), with a total p95 ratio of 4.09. Reverse core p95 is 0.96 times, so this tail is not repeated. Large unfused churn reverse clone-off total median is 1.19 times original-off.
- The identical browser JS control itself has non-dense total median ratios as high as 1.27 and p95 ratios as high as 1.84 between bundles. Differences in their JS-only timing cannot be attributed to scalar continuation code.

Sparse, switch, churn and diamond do not update the dense global input and the prior counted experiment finds unchanged event allocation and RC counts. The differing setup allocations, layout, compiler output, runtime noise and timer resolution can affect timing even when event counts agree. The campaign has only two order blocks per fusion state. It cannot separate those effects or establish a non-regression bound. The full results include adverse values rather than selecting the faster order.

## Gap to matched JavaScript

The table reports core and total median Wasm/JS ratios as forward/reverse. Node uses the JS engine from its same block; Chromium uses each mode's own paired JS page. Values above 1 mean Wasm is slower.

| Target | Rows | Case | Fusion | Original-off core | Clone-off core | Clone-int core | Original-off total | Clone-off total | Clone-int total |
|---|---:|---|---:|---|---|---|---|---|---|
| node | 128 | dense | 1 | 7.8/7.6 | 6.1/6.1 | 6.2/5.9 | 6.9/6.8 | 5.4/5.5 | 5.4/5.5 |
| node | 128 | dense | 0 | 8.9/9.6 | 7.2/7.9 | 7.2/7.5 | 7.8/8.2 | 6.3/6.6 | 6.3/6.4 |
| node | 128 | sparse | 1 | 7.1/7.8 | 6.9/7.5 | 6.8/7.4 | 3.8/4.0 | 3.5/3.9 | 3.5/3.9 |
| node | 128 | sparse | 0 | 7.6/8.2 | 7.8/8.2 | 7.4/7.9 | 3.8/4.0 | 3.9/4.0 | 3.7/3.9 |
| node | 1280 | dense | 1 | 10.5/10.4 | 8.9/9.1 | 8.8/9.2 | 10.4/10.3 | 8.8/9.0 | 8.7/9.1 |
| node | 1280 | dense | 0 | 11.7/12.0 | 10.9/10.7 | 11.0/10.3 | 11.6/11.9 | 10.8/10.6 | 10.9/10.2 |
| node | 1280 | sparse | 1 | 7.0/7.0 | 7.1/7.0 | 6.8/6.8 | 4.2/4.1 | 4.3/4.1 | 4.0/4.0 |
| node | 1280 | sparse | 0 | 7.3/7.3 | 7.3/7.2 | 7.2/7.1 | 4.4/4.3 | 4.4/4.3 | 4.3/4.2 |
| chromium | 128 | dense | 1 | 8.8/7.7 | 6.3/5.4 | 6.0/6.0 | 3.5/3.4 | 2.6/2.7 | 2.4/2.6 |
| chromium | 128 | dense | 0 | 8.1/6.8 | 8.3/7.0 | 7.1/9.2 | 3.4/2.9 | 3.2/3.1 | 2.9/3.1 |
| chromium | 128 | sparse | 1 | 6.0/5.7 | 6.3/6.7 | 4.5/4.8 | 1.8/2.2 | 2.0/1.9 | 2.1/1.9 |
| chromium | 128 | sparse | 0 | 5.0/6.3 | 6.7/6.0 | 6.3/6.3 | 2.3/2.2 | 1.8/1.9 | 2.3/2.4 |
| chromium | 1280 | dense | 1 | 18.8/20.7 | 16.1/16.3 | 14.3/14.8 | 13.7/14.2 | 11.4/11.7 | 10.3/10.0 |
| chromium | 1280 | dense | 0 | 23.4/22.3 | 20.0/19.2 | 18.2/18.5 | 15.9/15.8 | 13.8/13.8 | 12.5/14.0 |
| chromium | 1280 | sparse | 1 | 6.7/6.0 | 6.3/5.7 | 5.3/6.0 | 2.2/2.1 | 2.3/1.9 | 1.8/1.9 |
| chromium | 1280 | sparse | 0 | 4.5/6.3 | 6.7/5.7 | 6.0/6.0 | 1.9/2.5 | 2.4/2.1 | 2.1/2.1 |

At 1,280 rows with fusion on, clone-off still takes 8.9 to 9.1 times Node JS core time and 16.1 to 16.3 times Chromium JS core time. The clone closes part of the JS gap; it is far from parity. Browser total includes DOM and bridge work, so its gap differs from core. Sparse has no repeatable clone improvement to claim.

## Counts and static findings, separate from timings

The [source clone count report](../clone/README.md) shows unchanged dense event allocations: 66,599 requests fused and 83,252 unfused at 1,280 rows. Actual RC writes decrease from 266,409 to 199,849 fused (four per dependent update) and from 316,368 to 216,528 unfused (six per dependent update). Setup removes 1,280 retained callback PAPs, or 40,960 requested bytes. The clone still constructs the four escaping continuation objects per dependent tick. It captures the immediate row instead of a managed callback and calls the exact formula directly. Typed off and int have identical actual RC and allocation counts. The [static report](../static/README.md) compares linked wrapper instructions and a disposable raw-wrapper control; that control was not timed here.

The source patch demonstrates feasibility for this one formula and workbook. It does not establish that a compiler can infer the same transform safely. The conservative automatic specialization prototype needs its own generated code review, regressions and oracle checks, count validation, and matched timing using newly verified artifacts. None of this run's times measure the compiler prototype. Keep the general callback ABI, evaluation order and ordinary escaping closures unchanged.

## Exact reproduction

[raw.tar.gz](raw.tar.gz) contains 24 exact timing JSON reports, the serial log, native production/counted binaries, fixture bytes, build/verification reports, native/Node input manifests and their members. [raw.sha256](raw.sha256) hashes every archive member. The separate [browser archive](../clone/browser/evidence.tar.gz) retains the bundle bytes and manifests, so the raw archive does not duplicate them. No reports were rewritten and no measurements or builds were run during analysis.

From the repository root, the following reproduces the CSV files and verification checks from the archives, not new timing:

```bash
set -euo pipefail
R=$(realpath experiments/scalar-continuations/results)
T=$(mktemp -d /tmp/rizzo-scalar-analysis.XXXXXX)
mkdir "$T/raw" "$T/browser"
tar xzf "$R/raw.tar.gz" -C "$T/raw"
tar xzf "$R/../clone/browser/evidence.tar.gz" -C "$T/browser"
(cd "$T/raw" && sha256sum -c "$R/raw.sha256")
(cd "$T/browser" && sha256sum -c "$R/../clone/browser/evidence.sha256")
python3 "$R/analyze.py" "$T/raw" "$T/browser" "$T/recomputed"
diff -r "$R/stats" "$T/recomputed"
rm -rf "$T"
```

The script checks the pinned runner hashes in the repository. If those scripts have changed, use the matching revision. It deliberately creates a fresh output directory rather than overwriting results. [stats.csv](stats/stats.csv) has 2,240 recomputed median/p95 pairs for every target, size, scenario, engine, metric and block. [ratios.csv](stats/ratios.csv) has 3,560 relative median/p95 pairs for the typed, clone, combined, JS-gap and JS-only comparisons. [fusion.csv](stats/fusion.csv) has 1,440 fusion and interaction ratio pairs. Ratios divide corresponding summary statistics, not individual sample timings; no across-block pooling or confidence interval is implied.

The exact timing campaign command, only for a separately approved quiet window and a fresh output path, is:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed SHEET_SAMPLES=21
S=/tmp/rizzo-scalar-clone.xWs9Sc
R=experiments/scalar-continuations/measurement
out="$S/scalar-comparison-$(date +%s)"
"$R/timing.sh" "$S" "$out" > "$out.log" 2>&1
```

This requires the original scratch tree, verified browser bundles, pinned toolchain and unused output paths. The archived data suffices for analysis without that scratch tree. Re-running will yield new elapsed timings, not the exact original observations.

# Native paired timing

The uninstrumented O3 binaries from the counted experiment were
run serially on CPU 4. Each timing pair uses the same compiled
model and two isolated copies of the candidate runtime.
The only runtime change is unique closure capture transfer.
The runner checks binary hashes and the host's semantic digest
and configuration for each sample. It alternates execution order.
Ratios use transfer elapsed time divided by baseline elapsed time.
The median is taken over adjacent paired ratios.

| Workload | Default, 12 pairs | Lean ready, 12 pairs |
|---|---:|---:|
| Dashboard sparse | 0.969 | 0.949 |
| Dashboard dense | 0.969 | 0.952 |
| Managed HO list sparse | 1.014 | 0.976 |
| Managed HO list dense | 1.043 | 0.944 |
| HO map/scan | 1.006 | 0.973 |

The 24-pair follow-up repeats selected workloads with the same
prepared binaries:

| Workload | Default, 24 pairs | Lean ready, 24 pairs |
|---|---:|---:|
| Dashboard dense | 0.960 | 0.956 |
| Managed HO list sparse | 1.026 | Not repeated |
| Managed HO list dense | 1.045 | 0.950 |

The default dense managed-list regression persisted on repeat.
With lean ready, the same workload took 5% less time. Dense
dashboard took 4.4% less time under lean ready. Allocation counts
did not change in either workload.

## Pure captured-call and shared controls

The pure repeat driver invokes the actual generated `rizz_probe`
32,768 times per trial (eight input values repeated 4,096 times).
Each invocation compares its returned string to the independent
expected text and consumes the value. It performs no printing in
the measured region and checks scoped teardown afterward.
The original single-pass counted lean pure-structures fixture has
32 shared applications and no unique applications. The capture
fixture has 64 unique and 24 shared applications, and transfers
160 pointer captures.

| Workload, lean ready | 24-pair median | Nearest-rank p95 |
|---|---:|---:|
| Shared-only structures | 0.990 | 1.045 |
| Captured string/list/closure | 0.882 | 0.934 |

The shared control shows no consistent latency change in this
larger probe. A small call-site cost remains possible. The
captured-call control has a material benefit. These timings do
not quantify the uniqueness guard's isolated cycle cost.

## Decision

The historical helper is a credible independent ownership
optimization. The results support retaining the experiment for
future opt-in integration, not changing the candidate or its
default profile. The default managed-list regression is a
reason to keep an opt-out even if a later integration is tested.
There is no evidence for a universal speedup. The shared and
mixed paths still pay for an early refcount check, and the
compiled application function is larger.

The native ASan/UBSan and Node Wasm checks passed 24 rows and 96
executions. All 192 resource snapshots matched the required
cleanup invariants. Wasm logical count comparisons match native,
but Wasm performance and actual browser performance were not
measured. The test uses generated entries, not an unchanged
application's full browser lifecycle. This remains a finite
successful-program experiment, not a proof of general refinement.

## Replay

From the experiment directory with the original prepared work
directory available:

```sh
w=/tmp/rizzo-owned-count.RLtZQq
python3 timing.py "$w" --cpu 4 --pairs 12 --policy lean --output /tmp/owned-lean.json
python3 timing.py "$w" --cpu 4 --pairs 12 --policy default --output /tmp/owned-default.json
python3 timing.py "$w" --cpu 4 --pairs 24 --policy default --case ho-list-dense --case ho-list-sparse --case dashboard-dense --output /tmp/owned-default-repeat.json
python3 timing.py "$w" --cpu 4 --pairs 24 --policy lean --case ho-list-dense --case dashboard-dense --output /tmp/owned-lean-repeat.json
python3 pure-repeat.py "$w" --cpu 4 --pairs 24 --output /tmp/owned-pure-repeat.json
```

Use the same GCC 14.2.0 toolchain and reconstruct the prepared
work directory with `count.py` if necessary. Supply its new
evidence path to the timing runners with `--evidence`. Fresh builds
produce their own binary hashes. New timing reports record the input
evidence digest and application binary hashes. The original count evidence
and its hashes remain unchanged. The raw paired samples are
retained in the timing JSON files. These are local wall-clock
measurements in a coordinated quiet window, not a controlled
cross-machine performance bound.

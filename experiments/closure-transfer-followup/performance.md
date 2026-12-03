# Paired native timing and decision

All measurements used uninstrumented O3 executables and CPU 4 during
the coordinated quiet window. The runner checked each binary hash
against the counted manifest, alternated adjacent baseline/variant
executions, and checked every host digest and configuration. Pure
hosts compared each returned string with an independent oracle.
The primary run has 48 comparisons with 24 pairs each. The factor
run has 36 comparisons with 12 pairs each. There are 1,584 pairs
and 3,168 successful timed executions in total.

Ratios below are paired elapsed time relative to the same
configuration without closure transfer. Lower is faster. Each
variant has its own baseline pairs; these are not direct pairwise
comparisons between variants.

## Primary comparisons

| Default workload | Blanket | Captured only | Retained bypass |
|---|---:|---:|---:|
| Managed list dense | 1.035 | 1.042 | 1.039 |
| Managed list sparse | 1.017 | 1.017 | 1.030 |
| Map/scan dense | 1.004 | 1.000 | 0.992 |
| Dashboard dense | 0.966 | 0.953 | 0.959 |
| Dashboard sparse | 0.984 | 0.967 | 0.975 |
| Heavy list | 0.985 | 0.959 | 0.981 |
| Repeated capture | 0.959 | 0.952 | 0.941 |
| Repeated structures | 1.004 | 1.011 | 1.016 |

| Lean ready, list both, HO on | Blanket | Captured only | Retained bypass |
|---|---:|---:|---:|
| Managed list dense | 0.957 | 0.954 | 0.987 |
| Managed list sparse | 0.979 | 0.957 | 0.991 |
| Map/scan dense | 0.975 | 0.953 | 0.962 |
| Dashboard dense | 0.934 | 0.936 | 0.943 |
| Dashboard sparse | 0.937 | 0.941 | 0.937 |
| Heavy list | 0.913 | 0.911 | 0.931 |
| Repeated capture | 0.869 | 0.869 | 0.868 |
| Repeated structures | 0.989 | 1.001 | 1.000 |

The default dense managed-list regression reproduces the prior
study. Both narrower alternatives still regress. Captured-only
preserves all the measured workload RC savings and improves some
default dashboard and heavy-list ratios. Under lean ready it is
close to blanket on dense dashboard, managed list, heavy list and
the captured-call probe. The smaller sparse cases are noisier.

The lean shared-only structures control shows no material
incremental gain from eliminating 131,072 known-shared tests.
The retained variant is less favorable than blanket for several
lean list-heavy cases. It changes helper emission and the
compiler's inlining choices, so fewer dynamic uniqueness reads
do not imply less elapsed time.

## Factor comparisons

| Configuration, dense managed list | Blanket | Captured only | Retained bypass |
|---|---:|---:|---:|
| Ready, list off | 1.002 | 0.980 | 1.006 |
| Ready, callback only | 0.967 | 0.971 | 0.972 |
| Ready, constructor transfer only | 0.990 | 0.979 | 0.991 |
| Scan, list both, destination off | 1.020 | 1.001 | 1.006 |
| Scan, list both, destination on | 0.989 | 0.991 | 1.011 |
| Ready, list both, HO off | 0.947 | 0.949 | 0.964 |
| Ready, list both, HO on (primary) | 0.957 | 0.954 | 0.987 |

The factor counts show that callback fusion removes most generic
callback applications and root-only HO removes one unique adapter
application per event. The timing results differ across the runtime
configurations even where operation savings agree. Neither the
guard's exact instruction cost nor a sole cause of the default
regression is established. Ready callback fusion and destination
forwarding have separate validated benefits in the earlier studies.

## Recommendation

Retain the narrower runtime alternatives as research. Captured-only
has the most promising code shape because it excludes empty
closures and separates its loops. It does not solve the reproduced
default managed-list regression. Retained bypass removes provably
unnecessary checks but establishes no additional benefit over the
prior transfer in the shared-only control. Neither warrants an
independent compiler ownership pass or a change to the recommended
local candidate. No product integration or default change was made.

The native sanitizer and Node Wasm [verification](verification/README.md)
passed 224 executions with 112 counted comparisons. This confirms
ordinary finite value, ownership and cleanup behavior for the tested
inputs. Wasm timing and unchanged browser application performance
were not measured. The results are local timing evidence, not a
general performance guarantee or semantic refinement theorem.

## Replay

The same prepared binaries and evidence were used for all pairs.

```sh
d=experiments/closure-transfer-followup/matrix
w=/tmp/rizzo-closure-matrix.kObJXn/work
python3 "$d/timing.py" "$w" --cpu 4 --pairs 24 --config default --config ready-both \
  --case ho-list-dense --case ho-list-sparse --case ho-adverse-scan \
  --case dashboard-dense --case dashboard-sparse --case list-heavy \
  --case capture --case pure-structures --output /tmp/closure-primary.json
python3 "$d/timing.py" "$w" --cpu 4 --pairs 12 \
  --config ready-off --config ready-callback --config ready-transfer \
  --config scan-both --config dest-both --config ready-both-ho0 \
  --case ho-list-dense --case dashboard-dense --output /tmp/closure-factors.json
```

The [count replay](matrix/README.md) can reconstruct fresh binaries
with fresh evidence paths. Pass that evidence with `--evidence`.
The original [primary](matrix/timing-primary.json) and
[factor](matrix/timing-factors.json) files retain all samples,
orders, binary hashes and the evidence and runner hashes.

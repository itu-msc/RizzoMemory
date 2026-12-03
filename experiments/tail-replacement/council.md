# Council review

Both independent reviewers approved exact commit
`e225ac96f5aa6ecc3402fdb9c0d3c1fd288223a3` against its direct
parent `0bb9841`. The target was 9/10 per reviewer with no material
blocker.

| Criterion | Astra | Sol |
|---|---:|---:|
| Exact allocation and lifetime diagnosis | 2.0 | 2.0 |
| Certificate, ownership, effects and scheduler semantics | 2.0 | 2.0 |
| Valid correctness and compatibility coverage | 2.0 | 1.8 |
| Counts, serial timings and reproducibility | 1.5 | 2.0 |
| Scope, recommendation and preserved history | 2.0 | 2.0 |
| Total | 9.5 | 9.8 |

Both reviewers independently verified all four unique shell
histograms, the exact 66,560 allocation and 199,680 RC reductions,
and the matching native/Wasm counts. Both accepted the certificate,
preflight, unique ownership requirement, fresh formula evaluation
and unchanged scheduler publication. Both verified the 64-row
regression and raw timing ratios. All 36 matched dense median and
p95 core comparisons improve, while 47 of the 48 non-dense Node
core medians worsen.

The reviews were read-only. Focused active-path coverage is strongest
for schedulers 0 and 4. Debug pointer-address output is outside the
release-format equivalence claim. Fresh build and measurement replay
depends on the pinned local toolchain and prior scratch archives.
Offline analysis is reproducible from the retained evidence.
Neither the finite correctness tests nor the two serial timing
orders constitute a general refinement or latency bound.

Keep the exact retention optimization independently opt-in.
The candidate and previous branch histories remain unchanged.

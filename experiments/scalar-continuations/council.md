# Council review

Both independent reviewers approved exact commit
`6ee11d75a8566923cf162545871b95a07849b813`, against its direct
parent `d6bd48a`. The pass target was 9/10 from each reviewer with
no material blocker.

| Criterion | Astra | Sol |
|---|---:|---:|
| Generated trace, typed overlap and resource attribution | 2.0 | 2.0 |
| Exact RC, arithmetic, ownership, fallback and ABI | 2.0 | 2.0 |
| Native, Wasm, browser, sanitizer and recognition checks | 1.9 | 1.5 |
| Serial timing, adverse controls and reproducibility | 1.8 | 2.0 |
| Scope, recommendation and preservation | 2.0 | 2.0 |
| Total | 9.7 | 9.5 |

Both verified 66,599 unchanged event allocations, 66,560 fewer fused
event RC writes and 1,280 fewer setup PAPs. Both accepted the narrow
RC proof, unchanged boxed ABI, arithmetic domain and generic fallback.
Both independently recomputed timing ratios and checked retained
verification evidence. Neither identified a material blocker.

The reviews were read-only. Execution coverage is strongest for
hybrid reuse and Perceus off. Other combinations have broader off-mode
compatibility coverage than scalar-on execution coverage. The positive
recognition test exercises capture-first caller parameter order, while
the matcher accepts either order. Machine-specific replay paths and
the anomalous forward native baseline limit the timing claim.
Five of the 48 dense p95 comparisons regress despite all dense medians
improving. This is not a bound on general correctness or latency.

Keep the scalar mode independently opt-in on this local branch.
The candidate tip, prior experiment branches and defaults remain
unchanged. No remote or deployment operations occurred.

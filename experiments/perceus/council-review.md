# Perceus Council

Independent Astra and Sol review assessed revision `e71ece2` against
`9d09006`. The rubric covered ordinary constructor ownership transfer,
shared fallback, signal retirement and layout; typed immediate provenance
and existing borrowing; opt-in integration and paper attribution; native
and Wasm verification; baseline, counters and timing.

| Reviewer | Score | Verdict |
|---|---:|---|
| Astra | 9.4/10 | APPROVE |
| Sol | 9.4/10 | APPROVE |

Both reviewers met the 9.0 target independently. Neither found a material
correctness issue. Both inspected the code, recorded hashes, counts and
timings without executing new builds or timing during the companion lane's
window. They agreed that the changes implement drop and reset
specialization distinct from frame-limited pairing, and that the evidence
does not support changing the default compiler policy.

Astra requested a reporting clarification: with 12 repetitions, the
nearest-rank p95 equals the largest observed paired ratio. The README now
states this. No behavior code changed after review.

Sol noted that the immediate-only fixture checks emitted RC counts and
successful compilation without executing every retained function. The
native regression supplies behavioral coverage for a subset. The
declaration-identity proof is conservative and depends on the current
lowering preserving original top-level name tuples; changes to lowering
must preserve or invalidate the provenance assumptions. The timing
comparison is local to one machine. Both reviewers recognize the limited
Wasm scope: generated specialization sites and actual browser behavior
are verified, but Wasm unique-path frequency has not been measured.

The approval covers the opt-in experiment, not general semantic
equivalence, formal verification or a production-default performance
claim.

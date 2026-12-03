# Council review

Both independent reviewers approved the experiment at
`8b8acc8329541acd592f92f2f60cdaedbfea3221` against `922f536`.
The target was 9/10 from each reviewer with no material blocker.

| Criterion | Astra | Sol |
|---|---:|---:|
| Compiler trace, lifetime and allocation evidence | 1.9 | 1.9 |
| Recognition, ownership, effects and ABI | 2.0 | 2.0 |
| Native, Wasm, differential, sanitizer and oracle checks | 2.0 | 1.8 |
| Counts, timing, controls and provenance | 1.7 | 1.8 |
| Scope, recommendation and history | 2.0 | 2.0 |
| Total | 9.6 | 9.5 |

Both verified the exact count reductions across all 80 off/on pairs,
the dense ready4 median ratios in both timing blocks and the archived
analysis. Both accepted the root ownership sequence and adapter
fallback. Neither found a material blocker.

The reviews were read-only. They did not execute compiled workloads.
The lifetime report cites source line numbers at its original compiler
pin, which differ from the modified runtime and backend. Sanitizer
coverage is focused rather than exhaustive. Only ready4 has a timed
same-new-compiler disabled control. Fresh builds require the local
toolchain; two serial repeats do not establish statistical confidence
or machine-wide CPU exclusivity.

Retain fusion as a separate opt-in research change. No product default,
candidate branch, published reference or deployment changes.

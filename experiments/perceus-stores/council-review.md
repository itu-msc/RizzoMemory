# Perceus §2.5 Council

Independent Astra and Sol reviewed revision `c1da7c2` against
`16bcd28`. The rubric covered exact field provenance and private
token matching, ordinary layout and shared fallback, signal
retirement and effects, representation classification and boxed ABI,
compiler opt-in and paper attribution, actual native/Wasm tests and
isolated measurement evidence.

| Reviewer | Score | Verdict |
|---|---:|---|
| Astra | 9.4/10 | APPROVE |
| Sol | 9.4/10 | APPROVE |

Both reviewers met the 9.0 target independently. Neither found a
material correctness or measurement issue. Both matched the 160
overlapping profiles and earlier generated-C hashes, verified source
and log evidence, and inspected the timing samples. Their reviews
were read-only during the sibling lane's serial timing window.

Minor findings were addressed without changing compiler/runtime
behavior:

- The March roadmap's attribution is now distinct from the additional
  nullary-constructor and zero-capture closure candidates identified
  by this audit.
- The pinned baseline scanner is explicitly a conservative syntactic
  approximation. It requires one occurrence of the retained variable
  in the destination, while the compiler only requires the original
  slot and no intervening use or rebinding. The measured narrow
  opportunities match the actual omitted writes on the fixtures.
- The [Wasm probe](wasm-probe.sh) retains the exact tested host and
  smoke extensions. It builds the actual model with disposable
  instrumented runtime copies. After the adaptive timing window
  ended, both modes passed again: 1,077 standard workload fallbacks,
  two unique direct hits and two shared direct fallbacks.
  [Transcript](council-wasm-probe.txt).
- The synthetic RC regression now explicitly checks both child and
  token rebinding rejection. The targeted both-stores/drop-guided
  rerun passed all eight native configurations and its generated-C
  check. [Transcript](council-rebind-verification.txt).

No behavior code changed after review. Earlier count and timing
evidence remains at its recorded revisions. Approval is for the
opt-in experiment and finite successful reactions on well-formed
typed programs. It is not a formal C proof, productivity guarantee,
hardware-store count or general reactive speedup claim.

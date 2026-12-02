# Council review

Both reviewers approved the opt-in compiler prototype at `38852cc`
against `e03ba81`. Astra scored 9.6/10 and Sol 9.3/10.
The default 9.0 target is met by both. Neither found a material
correctness issue.

They confirmed exact Int provenance, acyclic helper eligibility,
the guarded boxed entry and the preservation of closure and
polymorphic boundaries. Both inspected the stored source hashes,
native and Wasm verification records, and paired timing samples.
They independently recomputed the wide-call ratio of 0.209
against Perceus immediate. The reviews were read-only and did
not rerun builds, tests or timings.

Both reviewers identified a stale opening description and an
incomplete regression reproduction command. The README now
distinguishes the initial baseline from the prototype and supplies
a fresh logs directory.

The recursive negative control contains a branch, so it verifies
ineligibility without independently exercising the cycle rule.
The fixed-point code excludes cycles by construction. The
fallback is checked structurally against the original boxed
body; the regression does not attempt malformed foreign inputs.
These are accepted low-severity coverage limitations. No
claim of machine-checked C equivalence, general productivity,
arbitrary foreign-caller behavior, or general application speedup
is made.

Keep the compiler mode opt-in. There is no reason to change
the default ABI or to extend the result to Boolean, generic
equality, managed strings, recursive branches or signal layouts.

# Council review

The initial review at `7c0f5df` returned Astra 8.3/10 (changes) and
Sol 9.1/10 (approve). Both confirmed the dashboard allocation
attribution, ownership-preserving compiler integration and count and
timing records. Astra identified a material gap in the proposed static
Boolean pruning rule. Sol flagged the same invariant as a limitation.
The runtime does not enforce immutable Boolean singleton RC, so the
compiler cannot prove failed resets solely from the builtin result's
origin.

The fix removes the Boolean-specific rewrite entirely. Complete eager
groups on Boolean results remain unchanged. The ordinary positive-shape
alias and owning-tail rewrites remain. The regression now requires
hybrid and eager to emit the same complete Boolean reuse groups.
No runtime semantics or other compiler policies change.

Astra also noted that the first 24-configuration additional sanitizer
run used a preceding version of the regression source. The final
32-configuration run used the committed source. The follow-up
verification will use the final source for both matrices.

The initial measurements and logs remain available at `7c0f5df`.
The revised compiler requires its own count comparison, native and
Wasm verification, and timings.

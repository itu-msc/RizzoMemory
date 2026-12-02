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

## Revised evidence

The narrower compiler was recounted across all 80 profiles. The 60
historical policy profiles still match the original archived run
exactly. All allocation, successful reuse, pointer RC and output
counts match the initial hybrid. Six profiles differ in failed object
reset counts only. The complete Boolean groups account for the
additional 640 mixed, 2,560 sparse dashboard and 255,232 dense
dashboard failed resets in each scheduler configuration. All proven
signal-tail reset reductions remain.

Both native sanitizer matrices now use the final regression source.
The full native suites each passed 186 tests, all 12 scheduler modes
and all three sanitizer seeds. All 63 previous-mode generated C
comparisons matched. The three Wasm configurations passed 35
Chromium tests each, Wasm ABI, spreadsheet and lifecycle checks.
The web generated C is unchanged; the separate regression confirms
the retained Boolean groups. The preserved logs and source hashes
are linked in the README.

The revised timing run used 12 serial paired repetitions on CPU 4
with the companion lane idle. Generated C metadata and all 80
profiles match the revised counts exactly. Median combined dense
dashboard hybrid/eager is 0.991 and the maximum is 1.009. The
result still does not establish a general timing advantage.

## Final review

Astra and Sol independently approved `24e7c08`, both at 9.6/10.
Both confirmed resolution of the Boolean rule and regression source
provenance findings. Astra matched the 60 historical profiles,
80 revised count/timing profiles, source hashes and paired timing
arithmetic. Sol independently checked the same revised profile
and verification records. Neither performed fresh builds or timings.

Both reviewers noted that the detailed hybrid-specific RC assertions
are in the standalone experiment runner rather than the ordinary
native suite. This remains an accepted low-severity limitation for
an opt-in experiment. The two native sanitizer matrices execute
the final regression, and the ordinary test suite remains unchanged
except for exercising the new mode in its projection regression.
Neither review establishes universal semantic equivalence or a
general performance advantage.

The 9.0 Council target is met by both reviewers, with no remaining
material finding. Eager remains the default. Hybrid remains an
opt-in compiler research mode.

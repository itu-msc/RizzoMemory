# Council review

Astra and Sol independently reviewed `14c24b7` against `082dfd6`.
Astra scored 9.5/10 and Sol 9.4/10. Both approved the narrow
opt-in experiment. Astra found a low-severity preprocessor
compatibility issue with undefined flags and a gap in the
recursion-frame assertions.

The follow-up at `4dbd9e1` guards defined macros and checks
presence, size and classification of the selected ordinary
recursive frames. All 15 old/new preprocessed C comparisons
match with `-Werror=undef` on the revised input. The 187 native
tests, 20 sanitizer cases and four depth-4096 checks passed.
All 96 recounts match the historical results. The [README](README.md)
links the precise evidence.

Both reviewers independently re-approved `4dbd9e1` at 9.5/10.
The 9.0 Council target is met. Each reproduced the 15 preprocessor
comparisons and checked the stored count and timing arithmetic.
The earlier timing run remains applicable to the identical
preprocessed benchmark code. Neither reviewer reran the full
native or browser suite or performed new timing.

Remaining limitations are low severity. The ordinary stack test
asserts selected GCC frames, not every generated ownership wrapper
or the total recursive stack. The retained ownership-wrapper
frames show no growth. The partial application control executes
ordinary valid calls, since a well-typed signal root cannot return
a partial closure. Browser models have no eligible adapters;
positive Wasm hits are established by the separate Node fixtures.
These limitations are consistent with the scoped opt-in result.
There is no general recursion resource, productivity or universal
semantic-equivalence claim.

Keep both destination flags opt-in. Do not generalize the root
specialization to ordinary or recursive higher-order applications.

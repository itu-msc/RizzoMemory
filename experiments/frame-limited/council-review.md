# Frame-limited reuse Council

Independent Astra and Sol review used revision `bba7cbc`, compared with
`59f960a`. The rubric covers sound ownership, proven allocation capacity,
token linearity, evaluation and retirement order; compiler selection and
attribution; native and Wasm tests; isolated measurements and precise limits.

Round one: Astra 8.5/10, CHANGES; Sol 9.3/10, APPROVE. Astra found a
material name collision. The review pointed to the new token `var219` in
`type_known_outside_match`. Renaming the local `p` to `var219` reproduces
a C redefinition in the old compiler. The emitted declarations are:

```c
rz_box_t rizz_var219 = rz_call(rizz_make_pair, 2, (rz_box_t[]){rizz_a, rizz_b});
/* ... */
rz_box_t rizz_var219 = rz_make_ptr(rz_reset_object(rz_unbox_ptr(rizz_var219)));
```

GCC 14.2 rejects the second declaration. The original reproduction log is
`/tmp/frame-council-compare.cpg3JQ/collision-before.log`. Revision
`205dba3` collects all binders and referenced names in the counted IR,
including wrapper parameters, global names, and callee names. Every new
token is reserved, and the pass skips occupied names. The retained
regression reproduces the exact source rename, checks token distinctness
and requires successful native compilation.

Both reviewers also requested portable reproduction. The baseline script now
uses the active toolchain or an explicit environment-file argument.
Sol requested direct compiler API coverage for projection PAPs and targeted
return shape tests. The direct RC projection test now runs every reuse
mode; the native fixture checks that conflicting constructor sizes prevent
reuse and transitive direct-call summaries permit provable reuse.

The [native regression transcript](council-native-regression.txt) records
all 36 ASan/UBSan configurations after the fix. The regression also tests
the exact erasure of the guided RC into the disabled RC and the expected
positive and negative reuse sites.

The post-fix benchmark count run reports exactly the same generated and
instrumented C hashes for all three reuse policies, the same runtime
hashes, and the same complete profile objects for all 72 cases. The
recorded timing evidence was measured at `def51e1`; it concerns the same
generated code, not a new timing run. The freshness check adds no runtime
operations.

The sibling scheduler lane paused heavy work during the first timing
window. Its timing ran after our window; Council round one was read-only.
The sibling confirmed its timing completed before we ran post-fix checks.

Post-fix default and guided compiler suites both pass all 186 tests.
Guided scheduler differential passes all 12 normal and sanitizer modes,
including three 20,000-input seeds. The compiler-produced isolated and
combined Wasm configurations each pass all 35 browser tests and the
ABI/spreadsheet checks. All 28 compared generated C, Wasm and JavaScript
artifacts match the earlier web run byte for byte. The native and web
comparison logs and changed source hashes are in
[council-verification.json](council-verification.json).

## Final Council result

Both independent reviewers approved revision `7382db9` in round two.

| Reviewer | Score | Verdict |
|---|---:|---|
| Astra | 9.5/10 | APPROVE |
| Sol | 9.3/10 | APPROVE |

The default 9.0 target is met separately by each reviewer. Neither reported
a blocking issue. The new conflicting and transitive return-shape controls
check generated RC and successful C compilation; the native regression
does not execute those two specific functions. They complement the
executed outside-match pair reuse test. The reviews inspected source and
evidence without rerunning tests or timing. The empirical correctness
scope, allocation-failure limits, and unproven whole-program bounds
remain unchanged. Approval applies only to the opt-in experiment.

# Baseline RC counts

This baseline uses the compiler and runtime at `9d09006649dfcd826b3632d89c5f1d6b64fd32c8`. The profiler extracts their exact source with `git archive` into a temporary directory. It instruments copies of the generated C and runtime headers, not the compiler or tracked runtime. The baseline does not measure time.

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
python3 experiments/perceus/profile.py --output /tmp/perceus-counts.json
python3 experiments/perceus/profile.py --sanitize --output /tmp/perceus-sanitized-counts.json
```

The [baseline JSON](baseline.json) records all counters, generated C site witnesses, RC AST snippets with inferred ownership, source hashes, and value digests. [Sanitizer verification](baseline-verification.json) records a separate ASan/UBSan run. All 60 case-policy combinations passed their value checks. The sanitizer run matched every count and digest. The compiler policies are eager, drop-guided and disabled; all runs use scheduler 4 and disable destination passing.

## What the counts cover

- Box calls distinguish nonnull pointers, immediate boxes (Int, Unit, Channel and literal String), and null pointers. Raw pointer counts include calls from the box helpers and direct runtime calls; they must not be added to box pointer counts. Raw immediate counts are zero because raw RC has pointer arguments. Immortal pointer operations are tracked separately.
- Generated increments and decrements are the emitted FnInc and FnDec statements. Generated reset counts include only emitted RReset operations on dynamically ordinary objects, not built-in resets. Ordinary means `RZ_OBJECT` with positive RC; this can include Later values, but excludes signals, strings, PAPs and static negative-RC objects. Runtime ordinary drops include recursive destruction and the internal decrement of shared resets; do not add ordinary drops and resets as if disjoint.
- A candidate is a contiguous run of one or more distinct field projections, each followed by its own increment, immediately followed by a drop or reset of the same parent. The recognizer never crosses a call, branch, unrelated operation or repeated field index. At the parent operation, the profiler checks that the parent is an ordinary object and records whether its RC is one or greater than one. It counts pointer and immediate fields separately. A unique pointer field is an opportunity to avoid one increment and its matching recursive decrement, not a measured reduction.
- `proj_no_inc_pointer` and `proj_no_inc_immediate` count projections without an immediately following increment. They are not savings attributed to candidate specialization. The saved IR provides separate evidence for borrowing.
- Pure fixtures construct their inputs in native C. Counters cover only the Rizzo transformation, not preparation, result validation, or release. The shared fixture retains the original root, checks it unchanged after the call, then releases both results. The 64-element lists and two-field record/tuple contain heap strings, except for the integer map. A full depth-five tree contains 32 heap-string leaves.
- Reactive fixtures adapt the destination-passing driver and use its independent per-event oracle for values, update flags, and empty heap after release. They run 32 active models with no idle models. Counts in the table cover the event phase only.

## Eager results

| Case | Raw pointer inc + dec | Immediate box inc + dec | Generated unique / shared reset | Unique / shared adjacent candidates | Unique pointer fields |
| --- | ---: | ---: | ---: | ---: | ---: |
| Map strings, unique | 449 | 0 | 65 / 0 | 64 / 0 | 128 |
| Map strings, shared | 386 | 0 | 0 / 65 | 0 / 64 | 0 |
| Map Int, unique | 257 | 192 | 65 / 0 | 64 / 0 | 64 |
| Map Int, shared | 258 | 128 | 0 / 65 | 0 / 64 | 0 |
| Append strings, unique | 258 | 0 | 64 / 0 | 64 / 0 | 128 |
| Append strings, shared | 194 | 0 | 0 / 64 | 0 / 64 | 0 |
| Reverse strings, unique | 387 | 0 | 64 / 0 | 64 / 0 | 128 |
| Reverse strings, shared | 323 | 0 | 0 / 64 | 0 / 64 | 0 |
| Record swap, unique | 4 | 0 | 1 / 0 | 1 / 0 | 2 |
| Record swap, shared | 3 | 0 | 0 / 1 | 0 / 1 | 0 |
| Tuple swap, unique | 4 | 0 | 1 / 0 | 1 / 0 | 2 |
| Tree transform, unique | 220 | 0 | 63 / 0 | 63 / 0 | 94 |
| Tree transform, shared | 189 | 0 | 0 / 63 | 0 / 63 | 0 |
| mk signal | 68,096 | 25,216 | 0 / 0 | 0 / 0 | 0 |
| map signal | 154,112 | 50,304 | 0 / 0 | 0 / 0 | 0 |
| List-heavy signal | 691,712 | 319,104 | 0 / 32,256 | 0 / 57,344 | 0 |
| Mixed | 263,040 | 61,668 | 2,688 / 0 | 3,200 / 0 | 3,968 |

All policies find the same strict candidate counts for these cases. Drop-guided and disabled replace some or all resets with drops. The eager unique list-map has 65 unique resets and no emitted unique parent drops. Drop-guided has 64 unique resets and one unique drop; disabled has 65 unique drops and no reset. For the list-heavy event region, eager has 32,256 shared resets and 32,256 shared drops. Drop-guided has 28,672 shared resets and 35,840 shared drops; disabled has 64,512 shared drops.

The eager list-heavy signal has 57,344 retained-parent candidates. Every candidate parent is shared, so no balanced pointer pair can be removed on a unique path. In mixed, 512 unique candidates are drops and 2,688 are resets. The 3,968 pointer fields could eliminate up to 7,936 raw pointer RC calls, about 3% of the eager total.

## Concrete witnesses

The saved eager RC AST shows this exact pattern in `list_append`:

```
let ctor_field127 = proj_0 lst1 in
inc ctor_field127;
let ctor_field128 = proj_1 lst1 in
inc ctor_field128;
let var431 = reset lst1 in
```

The same sequence appears in generated C at lines 994 through 998. In disabled mode the final instruction is a decrement. The site executes 64 times on a unique list with two pointer children each and 64 times on a shared list, where none qualify. `pc_record` and `pc_tuple` each have one matching site. The unique record reset executes two child increments and two child decrements; the shared reset must retain both child increments. Both variants preserve the expected payload values and the shared fixture checks the original pair after the call.

Borrowing is already effective in `pc_borrow`, whose parameter is inferred Borrowed. Its two pointer projections have no increments and it performs no parent drop. The `borrow-swap` test counts exactly two non-incremented pointer projections, then the same two-field candidate as the ordinary record swap. This is not a new saving.

## Recommendation

Prototype static immediate-value RC omission first: the list-heavy reactive case alone has 175,616 generated immediate box operations, while mk and map have 10,752 and 25,088 respectively. This requires sound representation evidence. The total immediate box counts also include runtime-internal calls not removable by a compiler-only specialization.

Prototype unique ordinary parent child transfer for the strict adjacent pattern, with a shared fallback preserving increments. The upper bound is 256 pointer RC operations per 64-element unique append, out of 258 total, and 188 of 220 on the unique tree. It does not reduce the matching shared-parent operations. The mixed reactive case gives a smaller but real opportunity. Do not infer a generic reactive speedup from the pure unique fixtures or from the full list-heavy candidate count. Keep signal-specific destruction and reset outside this prototype.

# Higher-order destination baseline at 082dfd6

Revision: 082dfd64ce68073b406ce072c2e6614765506d30. No tracked files changed. The available existing compiler executable was `_build/default/src/bin/main.exe`, since opam was absent on PATH. The compiler's source copies in _build match src/lib/*.ml, src/lib/*.mli and src/bin/main.ml. GCC 14.2.0 compiled current src/runtime headers. Scheduler 4, RZ_HEAP_STATS, no other explicit experiment flags, -O2 for counts. No performance timings.

## Original counted fixture

Generated with:
```sh
_build/default/src/bin/main.exe --print-ast:rc experiments/destination-passing/terminal-call-opportunity.rizz -o "$d/model" >"$d/model.rc"
```

Used the existing council host with MODEL_HEADER=model.c or extended.c and flags:
```sh
cc -O2 -Isrc/runtime -I"$d" -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION="$dest" -DRZ_HEAP_STATS -DMODEL_HEADER="\"$model.c\"" experiments/destination-passing/terminal-call-opportunity.c -o "$d/$pair" -lm
```

| Variant | Owner advances | Attempts | Hits | Allocations | Requested bytes | Signal allocations |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Off, current | 65536 | 0 | 0 | 458752 | 17825792 | 65536 |
| On, current | 65536 | 65536 | 0 | 458752 | 17825792 | 65536 |
| On, adapter-only patch | 65536 | 65536 | 65536 | 393216 | 12058624 | 0 |

Advances count 1024 owners per event times 64 events. The original host verifies each owner's updated flag and head on every event, a persistent heap size of 1024, and zero signals and live edges on teardown. The on variants also run the runtime slot consistency assertions. Requests fall by 65536 (14.29%), and bytes by 5767168 (32.35%). All six optimized/sanitized runs completed; sanitized builds used -O1 -g -fno-omit-frame-pointer -fno-pie -no-pie -fsanitize=address,undefined, ASAN_OPTIONS=detect_leaks=1:halt_on_error=1, UBSAN_OPTIONS=halt_on_error=1. Each sanitized run returned zero, matched optimized stdout exactly and produced empty stderr.

Actual RC (ANSI removed):
```
c: Owned, x: Owned
fun destination_maker_ALL_OWNED86(c, x) =
  let var87 = destination_maker(c, x) in
  dec x;
  ret var87

c: Owned, unit_arg2: Borrowed
fun thunk_1(c, unit_arg2) =
  let var75 = pap destination_maker_ALL_OWNED86(c) in
  let var85 = pap destination_apply(var75) in
  ret var85

f: Owned, x: Owned
fun destination_apply(f, x) =
  let var84 = f x in
  ret var84
```

Actual C:
```c
rz_box_t rizz_destination_apply(size_t _, rz_box_t* args) {
    rz_box_t rizz_f = args[0];
    rz_box_t rizz_x = args[1];
    rz_box_t rizz_var84 = rz_apply1(rz_unbox_ptr(rizz_f), rizz_x);
    return rizz_var84;
}
```
The current thunk captures rizz_destination_maker_ALL_OWNED86 as an arity-2 PAP with one captured channel, then captures it in rizz_destination_apply, also arity 2 with one captured argument. The LaterApp saturates the adapter. The adapter saturates the owned wrapper, whose terminal call is already rz_call_destination(rizz_destination_maker, 2, (rz_box_t[]){rizz_c, rizz_x}, rz_dest), followed by rz_refcount_dec_box(rizz_x); return rizz_var87;. The maker's terminal constructor calls rz_destination_signal(rz_dest, rizz_x, rizz_var79) and returns rizz_var83 without other work. The adapter has no RC suffix beyond the unchanged result return. The only patch is a guarded exact entry claim and guarded replacement of rz_apply1 with rz_apply1_destination. See model.c, extended.c and model.rc. It does not establish safety for generalized dynamic recursive forwarding.

## Additional controls

See controls.rizz, controls.rc, controls.c, controls-extended.c, and controls-host.c. The controls use the same adapter shape and separate fresh/shared terminals. Only rizz_higher_apply was manually patched in controls-extended.c.

| Control | Off current attempts/hits | On current attempts/hits | On patched attempts/hits |
| --- | --- | --- | --- |
| Fresh higher-order | 0/0 | 1/0 | 1/1 |
| Fresh direct | 0/0 | 1/1 | 1/1 |
| Shared higher-order | 0/0 | 1/0 | 1/0 |

The fresh higher-order thunk uses rizz_fresh_leaf_ALL_OWNED121 (arity 1, zero captures) then rizz_higher_apply (arity 2, one capture). Direct uses rizz_fresh_leaf_ALL_OWNED119 instead of the adapter. Shared uses rizz_shared_leaf_ALL_OWNED117 (arity 2, one captured signal) then rizz_higher_apply. The shared wrapper uses ordinary rz_call; its leaf increments s and returns s. The host checks the shared source remains distinct, owned, and unchanged, and the owner receives its head.

The partial control emits a PAP of rizz_partial_leaf_ALL_OWNED129 (arity 2, zero captures) followed by an ordinary direct call to rizz_higher_apply. The adapter's single application is unsaturated and returns an arity-2 closure with one captured argument. Ordinary rizz_consume_partial saturates it and produces the expected signal head 42. An additional exact-call runtime check supplies an empty destination to rizz_higher_apply with that same PAP shape, asserts no slot fill or pending context after return, and invokes the result normally. This is a direct ABI control, not a signal scheduler workload. All controls passed optimized and sanitized in all three configurations, including cleanup and zero live edges.

Hashes:
0abe2a5cd689a0bab0ce2de8d33c09ef362e88953b5d1bee6e11e701e10f468d  model.c
c7e3bce390749d0ce51ba3311e57c79887361dcc89110198782ab8e4b001d609  extended.c
d697ded78717314f30f59326633a3bc04be0b00bd0139403217f55566f51bce3  controls.c
65c3db4e1e2ffb90bca8988e85fe1ae892434f6e14e60141a5314eb6b9690538  controls-extended.c

The exact source, generated C and RC, temporary patch and results
are retained in [baseline/compiled-evidence.tar.gz](baseline/compiled-evidence.tar.gz).
The manual patch is feasibility evidence only. The new compiler
experiment must not propagate the slot through arbitrary variable
applications or add destination-claim state to ordinary adapter calls.

## Chosen specialization

Restrict the experiment to an outer Later application of a compiler
proven, two-parameter adapter. The final counted body must apply the
first parameter to the second and return that result unchanged.
There can be no intervening operation or RC suffix. A direct wrapper
with the same two arguments in the same order and no other operations
can be selected by fixed point. This excludes wrapper cycles and
all adapters with post-call ownership cleanup.

The compiler emits an exact function-pointer membership predicate.
It does not modify the ordinary generated body or mark the adapter
as a destination-claiming function. A separate root advancement
path recognizes the adapter only after the original delayed function
evaluation and ordinary argument advancement. It requires the outer
closure to have arity two and one captured argument. This means the
outer application would saturate the adapter.

The ordinary saturated application acquires a reference to the
captured function, consumes its outer closure, and passes that
reference together with the owned argument to the adapter. The
adapter immediately applies the two values. The new root path
performs the same acquisition and consumption in the same order
and calls the existing destination-aware application directly.
An inner unsaturated application uses the existing partial path.
An existing-signal return uses the existing unfilled-slot path.

The root operation can skip at most one variable adapter per advance.
A second adapter cannot obtain a destination through the new root
operation. Ordinary calls and recursive application do not invoke
the root specialization. Existing terminal direct forwarding is
unchanged. No additional per-recursive-frame destination state,
closure field, signal field or ambient budget is needed.

The resource claim is limited: no new forwarding machinery is
executed along ordinary recursive calls. The compiler may still
make whole-translation-unit inlining choices, so stack usage tests
are required and cannot prove equal stack limits for all compilers
or programs. The earlier destination experiment has a separate
documented stack-resource limitation.

The refinement obligations are exact counted-IR adapter recognition,
closure saturation and exact-callee identity, preserved acquisition
and release order, one root-only hop, marker nonescape, fallback
ownership and unchanged heap publication. The proof scope is
well-formed programs with finite successful reactions. No general
productivity or arbitrary native stack-safety guarantee follows.

## Compiler and runtime integration

The implementation is at `0d2d170`. Compile ordinary generated
C with both `-DRZ_HEAP_DESTINATION=1` and
`-DRZ_HEAP_DESTINATION_HO=1`. The second flag defaults to zero and
has no effect without direct destination passing. Programs with no
eligible adapter emit no additional metadata. Programs with eligible
adapters emit the guarded predicate before ordinary function bodies.
The generated C must be included before the runtime headers, as in
the existing compiler and web host entry points.

The compiler's permanent synthetic backend test checks exact
adapters, two levels of no-work direct wrappers, correctly mangled
function pointer names and exclusions for cleanup, increments,
other work, rebinding, permuted arguments, repeated arguments,
cycles and arity. It also checks that the selected ordinary
functions contain no new claim or forwarding operation.

## Native and Wasm verification

All 187 native tests passed in default, direct destination and
higher-order destination builds. All 12 scheduler differential
configurations passed normally and with ASan/UBSan and leak
detection, for three 20,000-input seeds. The previous direct
destination tests retain their counts, ownership checks and effects.
Those existing differential fixtures do not contain an eligible
higher-order adapter; the original higher-order fixture separately
proves activation with 65,536 hits in both scheduler 0 and 4.
The disabled program's preprocessed C matched the prior revision
for four fixtures after normalizing diagnostic locations.

The standalone [regression](regression.py) passed 20 ASan/UBSan
configurations, including scheduler 0 and 4, all destination flag
combinations, and scheduler 4 channel-head and stable-tail options.
It checks fresh returns, exact direct wrapper hits, double-adapter
fallback, shared-signal returns, partial application, nonterminal
calls, managed payloads, structural equality, retirement and
ordered PRNG effects. Cleanup returns zero live signals/edges.

The generated regression C differs from the pinned baseline only
in guarded metadata. GCC 14.2 O3 stack-usage records for the ordinary
recursive controls show no measured frame increase relative to
direct destination passing:

| Function | Direct destination | Direct + higher-order |
|---|---:|---:|
| Ordinary direct recursive function | 48 bytes | 32 bytes |
| Ordinary dynamic recursive function | 48 bytes | 48 bytes |
| Dynamic callback | 64 bytes | 64 bytes |
| Application routine | 112 bytes, dynamic | 112 bytes, dynamic |

Both modes return the expected results at the fixed finite depth
4096 under an 8 MiB stack limit. The direct-frame reduction
is a C compiler choice, not a claim that the transformation
improves ordinary recursion resources. No failure thresholds were
searched. The existing direct-destination stack caveat remains.

The actual web pipeline passed 35 Chromium tests in each of
scheduler 0 and 4 with the new flag. ABI and spreadsheet oracles
and cleanup passed. The browser models contain no eligible
adapter, so those runs verify ordinary behavior only. Separately
the compiler-to-Wasm Node tests passed all 18 fixture variants
with exact metadata and no manual C patch, including 65,536
positive hits and shared/double adapter fallback.

Retained evidence: [native logs](native-verification.tar.gz),
[regression result and stack usage](regression-evidence.json),
[generated regression evidence](regression-generated-evidence.tar.gz),
[Wasm logs and commands](web-verification.tar.gz).

## Counted workload comparison

The [counted measurement report](measurements.md) records all 96
runs through the actual current compiler, and the complete
[results](counts.json) and [generated code and commands](count-generated-evidence.tar.gz)
preserve the evidence. Both scheduler 0 and 4 reproduce the original
allocation and byte counts. The dense managed-list callback case
removes 65,536 signal allocations too, but its ordinary list
allocation work reduces the relative gain to 5.56%. A mixed exact
and non-exact case removes 32,768 signals. The stock map/scan
control already has direct destination hits, so the new flag does
not remove any further allocation. The non-exact adapter and shared
return controls have no new hits. All per-event digests and cleanup
checks pass.

## Timing and conclusion

The final [serial timing comparison](measurements.md#serial-paired-timing-results)
uses 12 paired repetitions on CPU 4, with plain O3 builds and
`rz_step` timing. The ready-block scheduler takes 26.8% less time
at the paired median on the dense exact adapter, and 10.6% less
time on the dense managed-list callback. The scan scheduler's
sparse managed-list case is 12.7% slower at the median. Existing
stock map/scan and direct terminal calls have no additional
allocation benefit. The counted reduction is real on the eligible
paths, not a prediction for arbitrary higher-order programs.

Keep the new flag opt-in. No general representation change or
recursive destination forwarding is justified. The evidence does
not establish a general speedup or equal native resource bounds.

## Council compatibility follow-up

Both initial reviewers approved `14c24b7`. One confirmed a
pre-include guard warning with `-Werror=undef` when the flags
were omitted. The compiler now tests whether both macros are
defined before testing their values. The regression asserts
presence and non-growth of the recorded ordinary recursive
frames for this GCC toolchain.

All 15 preprocessor comparisons of the three generated models
match the timed revision byte for byte, with omitted flags,
direct only, both enabled, higher-order only and both disabled.
The revised preprocessor runs use `-Werror=undef`. The native
suite passed all 187 tests again, and the revised regression
passed all 20 sanitizer cases and four fixed-depth ordinary
checks including the explicit frame assertions.
[Comparison hashes](council-preprocessor.txt) and
[revised regression](council-regression.json) retain the evidence.
The timing and original count files remain historical at
`14c24b7`; the active preprocessed benchmark code is unchanged.
A fresh count-only run with the revised compiler passed all 96
profiles. Their results match the historical count records exactly.
The final source and compiler hashes are in
[council-counts.json.gz](council-counts.json.gz).

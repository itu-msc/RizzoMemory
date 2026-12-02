# Retained callback application

Two guarded helpers replace only the consecutive application sites in the archived
generated C. The operation is viable for both list functions. No compiler or
runtime file changed.

## Exact RC matches

The [linked archive](baseline/linked-code.tar.gz) contains the eager/both-stores
Perceus fixture. Its `rc.plain.txt:619` contains:

```text
inc f;
let var194 = f ctor_field133 in
let var195 = list_map(f, ctor_field134) in
```

Its generated `model.c:1092` contains:

```c
rz_refcount_inc_box(rizz_f);
rz_box_t rizz_var194 = rz_apply1(rz_unbox_ptr(rizz_f), rizz_ctor_field133);
```

The same fixture's `rc.plain.txt:551` contains:

```text
inc f;
let f367 = f acc in
let var190 = f367 ctor_field124 in
let var366 = list_fold(f, var190, ctor_field125) in
```

Its `model.c:975` contains:

```c
rz_refcount_inc_box(rizz_f);
rz_box_t rizz_f367 = rz_apply1(rz_unbox_ptr(rizz_f), rizz_acc);
rz_box_t rizz_var190 = rz_apply1(rz_unbox_ptr(rizz_f367), rizz_ctor_field124);
```

The fold intermediate has no subsequent use. The patcher checks the exact
RC and C sequences and the absence of subsequent uses before replacing them.
All 18 linked fixture/policy/mode combinations match. The archived dashboard
model has the same sequences at C lines 1378 and 1261, and RC lines 763 and 695.

## Ownership and effects

The helper guards the box kind, non-null pointer, PAP object type, zero
captures, and exact arity. It calls the exact stored `rz_fun *` with the same
owned arguments. The compiler inserts all-owned wrappers for partial
applications in
[refcount_insert.ml:114](../../src/lib/refcount_private/refcount_insert.ml#L114).
It does not bypass these wrappers.

For the saturated unary case, the explicit increment and the decrement in
[core.h:467](../../src/runtime/core.h#L467) cancel before the callback executes.
The caller retains its original reference.

For the binary case, the first generic application allocates a PAP containing
the owned accumulator without invoking the callback. The second acquires the
accumulator reference, frees the one-use PAP, then invokes the callback with
the owned accumulator and head. Passing those owned arguments directly removes
the temporary PAP and its accumulator reference transfer. This does not require
callback purity. It requires the two applications to be adjacent and the
intermediate to have no other use. In particular, a unary callback returning a
function must execute its first application before the second. Captured and
unsaturated callbacks keep the original increment/application sequence.

The normal `rz_apply1` passes a null destination
([core.h:491](../../src/runtime/core.h#L491)). For a null destination
`rz_call_destination` calls the function pointer directly. The helpers do not
claim, set, clear, or forward a destination. The exact function pointer has the
same destination behavior as before.

## Non-timed verification

[The helper](callback-feasibility.inc), [patch and count runner](callback-feasibility.py),
and [native oracles](callback-feasibility-oracles.c) use temporary copies of
archived generated C and runtime headers. They check expected values, effect
order, retained input identity and refcounts, shared callbacks, managed
accumulators, and balanced allocation/free counts after teardown.

All 18 linked fixture builds passed both variants with 18 checks per variant.
The ASan/UBSan run passed both fixtures with destination off and on, 18 checks
per variant. Destination-on probes also require the existing unrelated
destination marker to remain unchanged. Captured unary map, unsaturated
binary map, captured fold, unary fold returning a callable, and unsaturated
fold all use the original path and have identical counters.

On each 64-element unique or shared exact map, 64 PAP increments and 64 PAP
decrements disappear. Allocation requests do not change. On each exact fold,
64 PAP allocations, 64 frees, 2,048 allocation bytes, 64 PAP increments and
128 PAP decrements disappear. This holds for both actual generated integer
callbacks and native effectful managed-value callbacks.

The [dashboard runner](callback-dashboard.py) uses the unchanged original
model and host in the borrowed-feasibility archive. Count mode replaces the
host clock with a constant in a temporary copy. All three archived digests
match and teardown has zero signals. Event phase savings are:

| Workload | PAP allocations and frees | Allocation bytes | PAP increments | PAP decrements |
|---|---:|---:|---:|---:|
| List-heavy | 229,376 | 7,340,032 | 458,752 | 688,128 |
| Dashboard sparse | 30,080 | 962,560 | 33,664 | 63,744 |
| Dashboard dense | 320,768 | 10,264,576 | 577,536 | 898,304 |

Each removed allocation is a 32-byte PAP. The total runtime allocation and free
counts decrease by exactly the corresponding PAP counts. See
[linked verification](callback-feasibility-verification.json),
[sanitizer verification](callback-feasibility-sanitized.json), and
[dashboard verification](callback-dashboard-verification.json) for exact
source lines, hashes, and per-case counters.

The dashboard runner has an opt-in native paired benchmark mode using the
unmodified timing host. No timing mode was run. These counts establish
allocation and RC savings, not elapsed-time improvement.

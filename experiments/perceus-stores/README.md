# Perceus unchanged-field specialization

This independent experiment starts at local revision `16bcd28`, after
drop/reset specialization and typed immediate RC omission. It studies
§2.5 of Reinking, Xie, de Moura and Leijen,
[Perceus: Garbage Free Reference Counting with Reuse, PLDI 2021](https://doi.org/10.1145/3453483.3454032).
The [paper](https://www.microsoft.com/en-us/research/wp-content/uploads/2021/06/perceus-pldi21.pdf)
describes retaining fields of a uniquely reused ordinary constructor when
the new field is the old field at the same position. Unlike §§2.3–2.4,
which cancel child RC operations, this changes the stores at the
consuming reuse operation. It does not select new reuse pairs or eliminate
a new allocation. A unique input can already reuse the allocation;
a shared input still needs the original allocation and all field writes.

## Representation review

The March 18, 2026 roadmap is preserved in
`6ef1314:notes/docs/backend-representation.md`. It recommends a hybrid
backend with native primitive locals or direct-call helpers and boxed
constructor, signal, closure and polymorphic boundaries. Current Rizzo
already uses a tagged value ABI, not a single uniform heap allocation
for every value. Its C definitions distinguish:

| Value | Actual storage | RC and allocation |
|---|---|---|
| Int, Unit, Channel | Immediate integral payload of `rz_box_t` | No managed allocation; generic box RC has no effect |
| String literal | `RZ_BOX_STRING_LITERAL` with pointer to static character data | No managed string allocation; generic box RC has no effect |
| Dynamic String | `RZ_BOX_PTR` to `RZ_STRING`, byte length and storage | Managed allocation and real RC |
| Bool | Pointer box to one of two static objects with initial counter -1 | No managed allocation at construction; generic pointer RC currently mutates their counters |
| never | Static Later object; RZ_NEVER uses integer-kind box with object pointer payload; heap sentinels use pointer-kind boxes | No managed allocation; box-level RC bypasses integer-kind form, raw-pointer RC can mutate its counter |
| Nil and other ordinary constructors | `RZ_OBJECT` header and boxed slots, including zero-slot allocations | Managed allocation and RC unless an existing reuse token applies |
| PAP and closure | `RZ_PARTIAL_APP` and captured boxed arguments | Dedicated allocation and release logic |
| Signal | `RZ_SIGNAL` with identity, boxed payload, heap links and scheduler bookkeeping | Dedicated retirement and insertion; five logical and six debug slots |

Although Boolean and never objects have static storage, the Boolean
box is a pointer kind and the never representation has an exceptional
integer-kind pointer payload. Do not infer an immutable ownership
convention from the initial negative count. In particular, sync uses raw
pointer RC on Later objects, and heap sentinels can box never as a pointer. Literal and dynamic strings
compare by contents through the existing equality routine, but that does
not make their ownership interchangeable. In particular, an equal string
value is not proof that retaining an old field's storage preserves the
required owned reference.

The earlier immediate specialization uses proven Int, Unit, Channel and
literal provenance. It does not create native local C storage or typed
calling conventions. A native integer helper might avoid some box
copies and tag tests, but not a new heap allocation for an integer.
Boolean raw helpers would need explicit boxing on return and capture;
erasing the existing static pointer RC behavior is a separate change.
No new value layout, native-call ABI, monomorphization, closure layout,
string storage or signal payload change is proposed here.

The formal scope is finite successful reactions on well-formed typed
Rizzo programs and the existing ownership contract. General productivity
or termination is not guaranteed. Allocator failure, native stack
exhaustion, invalid host values and administrative/debug traces are
outside the equivalence claim. This is an empirical experiment, not a
formal verification of generated C.

Additional allocation candidates in the roadmap are nullary constructor
singletons and zero-capture closures. Both really allocate today, unlike
integers. A singleton implementation requires an explicit immutable
lifetime convention at box RC, raw RC and reset boundaries. A zero-field
tag is not such a convention. Partial applications can transfer captures
on a proven unique saturated call, but a partially applied closure
cannot grow beyond its original capacity without a new allocation.
Generic closure and polymorphic ownership wrappers remain boxed.
Signals and Later values retain their scheduler identity and advancement
semantics. Matching a Later descriptor does not prove that evaluation
has no effects or that repeated advancement can be memoized.

The March roadmap's native primitive locals and raw direct-call helpers
would need trustworthy representation annotations through lowering, plus
boxed wrappers at any higher-order boundary. They could remove box copies
and dispatch checks, but the native optimizer already eliminates some
of those. They are separate from this field-store experiment and need
their own emitted-code and instruction measurements.

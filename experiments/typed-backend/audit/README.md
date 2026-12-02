# Representation audit

This audit reads the March 18 roadmap at
`6ef1314:notes/docs/backend-representation.md` against compiler
`e03ba81`. The audit controls use GCC 14.2, O3, the ordinary C ABI,
and Perceus off and immediate. The compressed evidence retains
the source, generated C, assembly and compiler logs, not executables.

| Class | Current representation | Implication |
|---|---|---|
| Int, Unit, Channel | Immediate integer-kind box | No payload allocation or pointer RC |
| String literal | Non-owning literal-string box | No payload allocation or pointer RC, not an integer |
| Dynamic String | Managed string object | Allocation and ownership must remain |
| Bool | Pointer to static constructor | Runtime RC is mutable; do not infer immutable ownership |
| Constructors, signals, closures, PAPs | Managed objects with boxed fields | Keep generic layouts and ownership |

The current C ABI uses `rz_box_t(size_t, rz_box_t*)` for generated
functions and builtins. Saturated direct calls use the same signature
as generic closure calls, but GCC can inline the direct function
pointer through `rz_call`. On x86-64 each box has a kind and a
payload; the payload already contains the integer directly. The
Perceus immediate pass removes RC from proven immediate values using
declaration identity, matching arity and lexical facts. Its
`Immediate` fact includes literal strings, so that fact alone cannot
justify emitting an `int64_t` variable.

In the first audit control, GCC eliminated intermediate boxes and RC
operations in `arithmetic` in both modes. The non-inlined call from
`choose` still constructed a 32-byte argument array. The separate
raw-helper feasibility copy removes that internal array while
retaining the original boxed entry and closure targets. Both
executables returned 63. The literal/managed string and channel
equality control returned 2 in both modes.

A narrow typed helper can use exact original monomorphic Int
signatures and representation facts at saturated direct calls.
Unknown dynamic applications and polymorphic results remain boxed.
Raw locals are only useful when a surviving call boundary or
validation check prevents C from eliminating the representation work.

Keep Boolean, strings and generic equality boxed. Preserve the order
of RC instructions, evaluations and constructor/signal publication.
Do not move arithmetic across effectful operations. For arithmetic
the existing C runtime uses signed int64 operations, with explicit
diagnostics for division and modulo by zero and an abs boundary
check. Signed overflow and the exceptional signed division case
are inherited runtime issues, not new semantics for this experiment.
The manual feasibility copies operate only in the defined domain.

See `src/lib/perceus_immediate.ml` for the existing representation
proof, `src/lib/backend_c.ml` for the direct and closure call
emission, and `src/runtime/core.h` and `src/runtime/builtins.h`
for the box classes and arithmetic semantics.

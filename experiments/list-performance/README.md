# List performance

This experiment starts at local revision `739a2c4`. The initial
question is why the previous Perceus drop specialization improves
unique append and reverse while unique integer map regresses and
shared list paths pay for guards that fail. It does not follow from
a reduction in RC operations that the emitted C executes faster.

## Reproduced count baseline

The current compiler reproduces the existing list controls and
the archived 5c7d403 dashboard through the actual generated C.
The following table uses 64-element input lists and eager reuse,
comparing Perceus off with both. Allocations are ordinary constructor
allocations, not total runtime requests. RC columns count raw pointer
increments and decrements.

| Case | Specialized reset hits | Shared fallbacks | Allocations | Reuses | Pointer RC off | Pointer RC both |
|---|---:|---:|---:|---:|---:|---:|
| Append unique | 64 | 0 | 0 | 64 | 129/129 | 1/1 |
| Append shared | 0 | 64 | 64 | 0 | 129/65 | 129/65 |
| Reverse unique | 64 | 0 | 1 | 64 | 193/194 | 65/66 |
| Reverse shared | 0 | 64 | 65 | 0 | 193/130 | 193/130 |
| Int map unique | 64 | 0 | 0 | 65 | 128/129 | 64/65 |
| Int map shared | 0 | 64 | 65 | 0 | 128/130 | 128/130 |
| String map unique | 64 | 0 | 0 | 65 | 192/257 | 64/129 |
| String map shared | 0 | 64 | 65 | 0 | 192/194 | 192/194 |

Unique integer map removes fewer pointer operations than append
because the head is an immediate. Its immediate RC operations fall
from 64 increments and 128 decrements to zero and 64. Shared integer
map retains its 64/64 immediate operations. Shared controls gain
no child-reference transfers.

Regional counts in the dashboard support a different distribution
at each compiler site. Append and dashboard_take have successful
specialized resets. List map and fold take shared fallback on every
observed visit. The ordinary list-heavy model takes 229,376 shared
drop fallbacks in fold and 229,376 shared reset fallbacks in map,
with no successes. These counts justify measuring shared overhead
but cannot prove that a site is always shared on other inputs.

All 72 original-harness cases, 24 archived workload profiles and
36 sanitized control runs passed their oracles. See
[all counts](baseline/counts.tsv),
[compiler-site attribution](baseline/sites.tsv),
[pure evidence](baseline/pure.json.gz),
[sanitizer results](baseline/pure-sanitized.json.gz),
[dashboard replay](baseline/dashboard.py) and
[dashboard evidence](baseline/dashboard.json.gz). No other
worktree was used. No timing was collected in this phase.

## Generated code and linked native assembly

The [inspection report](baseline/REPORT.md) reproduces 18 linked
GCC O3 builds using the original Perceus and stores fixtures.
The linked driver is important: GCC may outline a helper there
that it inlines in a standalone translation unit. The common
two-field transfer uses an outlined 287-byte helper in the
original eager benchmark. Its successful mask-3 reset path
executes 44 selected instructions, including eight conditional
branches. A shared path exits the helper early, then repeats
the original increments and reset. The selected map Cons path
saves only ten static instructions for unique Int and 32 for
unique string. The shared paths add 32 selected instructions.
These traces exclude recursive calls and callback/closure
bodies and are not measured dynamic instruction counts.

The integer callback already has a native integer kind
check and addition; its successful native path has no RC.
The generic closure application remains on every element.
The generic map function is larger with drop specialization
(520 to 671 bytes in the linked eager model). This changes
code layout and register use in addition to the actual extra
checks. The prior observed slowdown cannot be assigned to a
single mechanism from these counts alone.

See [linked static sizes](baseline/static-sizes.md),
[static path traces](baseline/static-paths.txt) and
[compiled code and assembly](baseline/linked-code.tar.gz).

## Feasibility variants

A temporary manual fusion of the exact full-transfer Cons sites
was compared with the original compiler output. It retains the
same reuse consumer and store policy. The generic guarded
variant checks layout and falls back to the original code.
The shape-proven variant uses direct field projections and a
single uniqueness test for an ordinary two-field owner. On a
unique reset it retains the shell and transfers both field
references. On a unique drop it frees the shell without
releasing either field. On a shared path it acquires both
projected references before decrementing the positive owner
count once. There is no change to the generic closure ABI.

Static size fell in all six shape-proven standalone function
configurations, while duplicating the generic fallback grew
all six. The manual variants passed eight unique/shared list
oracles and sanitizer probes for a unique prefix with a
shared suffix, retained self-append, aliased managed heads
and balanced static Boolean head references. They do not
constitute a compiler proof. The temporary C and assembly
are in [fusion-feasibility.tar.gz](baseline/fusion-feasibility.tar.gz).

To justify this transformation in the actual backend, require
a proven ordinary two-field constructor layout, exact one-time
projection and increment of both fields, a last-use reset or
drop, stable local binding identity and correct token use. An
owned parameter convention does not prove uniqueness. Neither
a dynamic observed sharing distribution nor a tag alone proves
an ordinary layout. A runtime uniqueness test remains necessary.

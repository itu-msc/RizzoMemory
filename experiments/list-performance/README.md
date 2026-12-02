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

### First feasibility timing

GCC O3, CPU 4, 12 balanced serial repetitions, 2,048
transformations of 64-element lists per sample. Only the compiled
transformation is timed; checks and construction run outside
that interval. All results and retained inputs pass their oracles.
Each cell compares the paired median to Perceus off at the
same reuse policy.

| Workload | Eager both-stores | Eager guarded fusion | Eager shape-proven | Disabled both-stores | Disabled guarded fusion | Disabled shape-proven |
|---|---:|---:|---:|---:|---:|---:|
| append-unique | 0.768 | 0.754 | 0.908 | 0.820 | 0.816 | 0.908 |
| append-shared | 1.026 | 0.983 | 1.033 | 1.027 | 0.959 | 1.059 |
| reverse-unique | 0.679 | 0.689 | 0.665 | 1.116 | 0.919 | 1.133 |
| reverse-shared | 1.022 | 0.965 | 0.962 | 1.167 | 0.958 | 1.150 |
| map-int-unique | 0.809 | 0.853 | 1.255 | 0.906 | 0.919 | 0.908 |
| map-int-shared | 1.034 | 0.973 | 0.977 | 1.005 | 0.946 | 0.947 |
| map-unique | 0.954 | 0.953 | 1.140 | 0.911 | 0.896 | 0.910 |
| map-shared | 0.999 | 0.984 | 0.998 | 1.029 | 0.993 | 1.024 |

In this source composition, the current eager both-stores
mode already improves unique integer map relative to off.
The historical 15–16% regression is not reproduced by every
compiler translation unit. Guarded fusion reduces shared
integer-map time by about 5% relative to both-stores. The
shape-proven variant, which also removes checked projections,
takes 53.9% longer than eager both-stores for unique Int map.
Smaller standalone symbol sizes do not imply cheaper linked
execution. The aggressive shape variant is not justified.

The guarded variant improves the disabled-reuse reverse
control and most shared cases, but does not establish a
universal gain. The next comparison must separate projection
elision, shared fallback fusion and native optimizer layout
effects. Do not select a default or drop safeguards based on
this single feasibility run.

[Raw samples](feasibility-timing.json).

```sh
python3 experiments/list-performance/feasibility.py --cpu 4 --pairs 12 --iterations 2048 --output /tmp/list-feasibility.json
```

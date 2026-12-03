# Ordinary compiler and profile correctness corpus

The candidate `7f8980f` remains unchanged on
`dot/rizzo-research-candidate`. The new local branch
`dot/rizzo-profile-correctness` starts from that tip. The compiler and
runtime are unchanged. This study tests valid language programs,
ordinary host actions, and finite deterministic reactions. It does
not search for malformed values or security vulnerabilities.

## Independent oracles

The eight fixtures produce 125 expected semantic output lines per
configuration. Expected values are supplied by independent Python
functions, not by running the baseline compiler or reading generated C.

| Fixture | Ordinary behavior examined |
|---|---|
| pure-int | Eight input pairs, including empty and singleton lists, polymorphic compose, monomorphic compose, captures, partial application, map/map2/fold, append/reverse and retained originals. |
| pure-string | Eight input pairs, managed string concatenation, shared callables and captured values, immutable list history and reverse. |
| pure-structures | Eight input pairs, nested tuples, algebraic constructors, shared lists and structural equality. |
| reactive-history | 34 finite actions, branch choice and adjustment, shared history and mapped history, captures, two groups, retained immutable snapshots, detach and reattach. |
| reactive-switch | 32 finite actions, independent and same-channel merge, sample, watch, permanent switch and stateful switch, source retirement and renewed lifetimes. |
| output_basic | Initial/tick output order, repeated and dormant events. |
| output_composed | Actual console registrations with select, merge, switch, captured callbacks and scan history. |
| output_ho | Actual terminal adapter with fresh and shared result, ordinary partial application, registered output order. |

The generated programs use ordinary typed source constructions. The C
hosts supply only valid immediate arguments and channel events, inspect
the known result types, and manage their own references. They call the
actual compiled Rizzo functions. They do not invoke generated main;
global initialization and real process startup are covered separately.

The generators [pure](pure-generate.py), [reactive](reactive-generate.py)
and [output](output-generate.py) regenerate or preserve the 24 fixture
files byte for byte. [Fixture hashes](fixture-sha256.txt) identify them.
The reactive oracle tracks each instance's state, each updated flag and
the retained history snapshots independently.

The [entrypoint program](entrypoint/README.md) uses initialized global
strings and lists, polymorphic and monomorphic callable aliases,
captured and partially applied functions, and actual finite console
input followed by EOF. All nine native configurations produce five
expected output lines, exit zero and have empty stderr. Process-global
values live for the process lifetime; those runs do not claim zero
requested bytes after exit.

## Matrix and observed correctness

The runner uses pinned published `c299016` and candidate `966f97f`.
The candidate product source at `7f8980f` is identical to the merge.
Reference compilers and runtime archives are the same pinned builds
from the [candidate build manifest](../research-candidate/build-reference.json).
No remote ref or other worktree was changed.

The 15 settings include published scan and ready, candidate default,
lean ready, explicit HO=0, destination disabled, list off, transfer-only,
callback-only, eager reuse, deferral disabled, singleton disabled,
scan, delta and the all-on comparator. See [runner](RUNNER.md) for
the exact flags and execution commands.

| Target | Fixture/configuration pairs | Plain and instrumented executions |
|---|---:|---:|
| Native | 120 | 240 |
| Node Wasm | 120 | 240 |
| Native ASan/UBSan with leak detection | 32 | 64 |
| Total | 272 | 544 |

All rows pass exact stdout against their independent expected values.
No instrumented/plain output difference occurs. All scoped roots retire,
all signal and index-edge counts are zero at teardown, and requested
allocation bytes, allocation/free counts and PAP allocation/free counts
balance. All 1,155 recorded commands succeed. The run records 64
generated model pairs, 784 executable/launcher/module hashes and 1,088
resource records. The [compressed results](results/full-results.json.gz)
and [run log](results/full-run.log.gz) retain all of this evidence.
No timing samples were collected.

The separate [summary verifier](summarize.py) reads the evidence and
requires all 272 fixture/configuration/target rows and rechecks
semantic output, resource invariants and operation counts.
All 120 native/Wasm pairs agree on logical counters at every checkpoint,
including actual RC mutations, generic box operations, allocation/free
counts, PAP operations, fused callbacks, advances and HO forwarding.
Requested bytes and peak requested bytes depend on target layout and
are not compared for equality. All eight complete native count records
for candidate-default match published-scan exactly.

## Resource comparison

The following native totals sum the full lifetimes of the eight
independent fixtures, including setup and cleanup. Each fixture has its
own input lengths and trace length. This is a descriptive corpus sum,
not an aggregate performance objective or a latency measurement.

| Configuration | Allocation requests | Actual RC mutations | PAP allocations |
|---|---:|---:|---:|
| Published scan | 5,375 | 17,042 | 1,517 |
| Published ready | 5,551 | 17,042 | 1,517 |
| Candidate default | 5,375 | 17,042 | 1,517 |
| Lean ready | 4,860 | 12,963 | 1,088 |
| Lean ready, HO=0 | 4,861 | 12,964 | 1,088 |
| Lean ready, destination off | 5,115 | 13,836 | 1,088 |
| Lean ready, list off | 5,289 | 15,812 | 1,517 |
| Lean ready, transfer only | 5,289 | 14,910 | 1,517 |
| Lean ready, callback only | 4,860 | 13,865 | 1,088 |
| Lean ready, eager | 4,867 | 13,320 | 1,088 |
| Lean ready, deferral off | 4,860 | 12,963 | 1,088 |
| Lean ready, singleton off | 4,860 | 12,963 | 1,088 |
| Lean scan | 4,685 | 12,964 | 1,088 |
| Lean delta | 4,860 | 12,964 | 1,088 |
| All-on | 4,860 | 12,829 | 1,088 |

Actual RC mutations include pointer increments, decrements and unique
transfer parent-zero writes. The profile eliminates 429 PAP allocations
and records 139 unary and 429 binary retained callback hits. The transfer
and callback opt-outs preserve output while changing the relevant
resource costs. Deferral-off and singleton-off have the same totals
as lean ready. These totals do not establish whether the fixtures
effectively exercise either optimization. No fresh optimization is
needed to obtain these gains.

For specific full lifetime counts:

| Fixture | Published scan malloc / RC | Lean ready malloc / RC | Lean list-off malloc / RC |
|---|---:|---:|---:|
| Pure Int | 1,013 / 2,469 | 862 / 1,638 | 1,013 / 2,469 |
| Pure String | 912 / 2,548 | 788 / 1,694 | 912 / 2,548 |
| Pure structures | 587 / 1,596 | 532 / 1,077 | 580 / 1,589 |
| Reactive history | 1,361 / 5,429 | 1,220 / 4,456 | 1,303 / 4,855 |
| Reactive switch | 1,118 / 3,652 | 1,097 / 3,016 | 1,114 / 3,201 |

The ready index adds peak requested bytes on reactive fixtures relative
to scan; for example the reactive history peak is 7,448 bytes under
lean ready and 6,032 with lean scan. No memory reduction is claimed
for all workloads or against every profile. The two destination
attempts in `output_ho` both forward through the recognized adapter;
one fresh result fills the destination and the other is a shared
result fallback. HO=0 records zero forwarding and zero destination
hits for that fixture, with the same output. Ordinary partial
application is included in the value oracle.

## Findings and limitations

No candidate-specific ordinary semantic regression was observed in
this corpus or the real entrypoint comparison. It does not justify
changing product code or enabling another optimization. The
recommended lean profile remains the same local configuration.

An initial, unretained deferred output registration check reportedly
matched the expected stdout on the pinned published baseline but did
not meet the scoped host's empty-heap teardown assertion. The observation
is unverified. That check was excluded from the 272 rows and was not
investigated further. It establishes no baseline or candidate defect.
No claim is made about deferred registration cleanup.

The tests concern finite successful well-typed computations and
observable output/ownership/resource behavior on these inputs.
They are not a proof of universal compiler correctness, arbitrary
native callback behavior, allocation-failure equivalence, general
productivity, stack bounds or security properties. The candidate
proof obligations documented in the [consolidation report](../research-candidate/README.md)
remain open at the product-code refinement level.

## Reproduction

Follow [RUNNER.md](RUNNER.md) and the [reference rebuild instructions](../research-candidate/applications.md)
to activate the pinned toolchains and recreate archives if the
original temporary directories are gone. Regenerate fixture files
with the three Python generators and compare `fixture-sha256.txt`.
Run the corpus and the independent actual-entrypoint comparison
using their documented commands. Both runners require a manifest
and accept the fresh rebuild format. Use `summarize.py` to verify
the full retained matrix and reproduce [summary.txt](results/summary.txt).
The evidence collection does not require a quiet timing window.
All work remains local.

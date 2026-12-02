# Second list-transfer feasibility

Three manual variants of the archived linked C at revision `739a2c4`
are ready for timing. Both original fixture compositions are used:
Perceus and Perceus stores. No production file was edited. No performance
timing was run during preparation or verification.

## Variants

The runner patches only the Cons cases of `rizz_list_append`,
`rizz_list_reverse_acc`, `rizz_list_map` and `rizz_list_fold`.
It matches the original consecutive checked projections and exact
mask-3 transfer block before replacing it. The existing callback,
recursion, reuse consumer, preserving-store mask, Nil arm and
match-failure arm remain unchanged. The unmodified off, drop and
both-stores models are the controls. All three variants start at
both-stores.

- A retains both checked projections. A proven ordinary two-field
  owner with positive RC takes one RC equality test. When unique, a
  reset returns the original owner as a reuse token, or a drop frees
  the shell without decrementing the transferred fields. When shared,
  acquire each field in projection order, decrement the owner once and
  return a null reuse token if needed. A is a proof-dependent experiment,
  not a general runtime helper. Unknown layouts must retain original
  code at the compiler site.
- B keeps the original generic transfer and fallback. Before that,
  check pointer kind, nonnull pointer, RC greater than one, ordinary
  layout and exactly two fields. The successful shared path acquires
  the fields, decrements the parent without a recursive drop, and returns
  a null reuse token for reset sites. The unique path still runs the
  original generalized mask helper.
- C checks pointer kind, nonnull pointer, ordinary two-field layout
  and positive RC, then performs A's unique or shared transfer.
  Other layouts use the original field increments and ordinary reset or
  drop, without a second generalized mask helper. The original checked
  projections still execute first. On a wider ordinary unique owner,
  the fallback acquires both projected fields before resetting or
  dropping the owner, which releases the unprojected fields.

None changes the ownership convention. Shared counts must be positive;
a count greater than one cannot reach zero when the single owned
reference is removed. Both field increments happen before the owner
decrement, including when field values alias. A reset token still owns
storage with RC one, and a shared reset token is null. The preserving
store helper keeps its runtime layout checks.

## Verification

GCC 14.2.0, O3, scheduler 4, destination disabled. The runner built the
existing timing-driver translation units but did not execute them.
It also compiled separate copies of those drivers with only clock
calls removed, then ran all their independent value and retained-input
checks. All 168 fixture, mode, workload and sharing combinations passed.
Each invocation checked three transformations in two batches and returned
a matching digest across modes. The cases cover append, reverse, Int map,
string map and the original tree, record, tuple, borrow-swap, path and
BST controls as present in each driver.

All 12 extra native probe runs and 12 AddressSanitizer/UndefinedBehaviorSanitizer
probe runs passed. The probes check aliased managed heads, unique prefix
with shared suffix, retained self-append, ordered fold with owned managed
heads, RC three at the shared fold root, and exact teardown counts.
Variants B, C and the controls also test a manually constructed wider
ordinary owner through fold and reverse. A deliberately excludes those
out-of-type inputs. The existing checked projections are retained across
all three variants; these tests do not prove a compiler's shape analysis.

The static Boolean head probe reproduces a pre-existing failure in the
off baseline. Under ASan, the original eager-off reverse resets after
incrementing the static Boolean from RC zero to one, then decrements
it to zero and tries to free the global `RZ_BOOL_TRUE`.
The failing call stack is `rz_refcount_dec` at core.h:270,
`rz_reset_object` at core.h:297 and the archived
`perceus/eager-off/model.c:1027`. The off control excludes that probe;
drop, both-stores, A, B and C all pass it for a unique Cons. No claim
is made that all RC paths involving static values are safe.

The [verification manifest](second-feasibility-verification.json)
records source, binary, linked assembly, symbol listing and runtime
header hashes. The [archive](baseline/second-feasibility.tar.gz)
contains the 12 generated C files, linked disassemblies, full symbol
tables, actual timing-driver source, clock-free oracle source and
probe source. Its SHA256 is
`cd675db56e30a4e11e2c81bf1aa8ff297583f9ec09ae85bc9055e2d19c0dab0e`.
The three unmodified eager baselines in both fixtures reproduce the
archived linked function symbol addresses and sizes exactly. Five of
the six full symbol listings differ only in the address of
`__abi_tag`; the original Perceus both-stores listing is identical.

## Linked code generation

These are symbol sizes in bytes, not executed instruction counts.
Both fixtures use the original linked timing translation units.

| Fixture | Mode | Append | Reverse_acc | Map | Fold |
|---|---|---:|---:|---:|---:|
| Perceus | off | 429 | 538 | 520 | 472 |
| Perceus | drop | 540 | 615 | 671 | 508 |
| Perceus | both-stores | 619 | 685 | 671 | 508 |
| Perceus | A | 517 | 559 | 697 | 502 |
| Perceus | B | 810 | 802 | 733 | 637 |
| Perceus | C | 620 | 768 | 688 | 577 |
| Stores | off | 442 | 546 | 489 | 459 |
| Stores | drop | 571 | 637 | 657 | 484 |
| Stores | both-stores | 619 | 685 | 657 | 484 |
| Stores | A | 503 | 551 | 666 | 482 |
| Stores | B | 810 | 786 | 733 | 637 |
| Stores | C | 620 | 768 | 688 | 577 |

In the archive, the following addresses refer to the original Perceus
fixture's `evidence/perceus/eager-*/timing.asm`.

- Both-stores map calls the 287-byte generalized helper at 0x802e.
  The failed transfer runs field increments and calls reset at 0x805f.
  The function has a 104-byte stack reservation and two static sites
  for each of the callback and recursive calls.
- A eliminates the generalized helper from all four target functions.
  Map retains the checked projection instructions at 0x7fd1 through
  0x7fe7. The sole Cons owner RC test is at 0x7fed and the direct shared
  decrement at 0x801d. The Cons no longer calls reset, even on shared
  input. The Nil still calls reset. GCC reserves 88 bytes on the
  stack instead of 104. It duplicates map's callback and recursive
  call sequence into three static call sites instead of two.
  Map grows in both fixtures while append and reverse shrink.
- B retains the outlined mask helper and duplicates the shared branch.
  Map's first field projection becomes an out-of-line call at
  0x8350. The second field projection still checks the field count.
  GCC keeps the shared RC test at 0x838a and merges the type/count
  checks into a masked header comparison at 0x8394 through 0x839e.
  Shared decrement is at 0x83c7. Generic unique/fallback code starts
  at 0x8450 and calls the mask helper at 0x8465. The shared guard
  avoids that call and reset for an ordinary shared Cons. Map reserves
  120 stack bytes. B increases all four symbols in both fixtures.
  Append has two static generic helper call sites, though each
  activation needs at most one.
- C eliminates the mask helper calls from all four target functions.
  Map's first field projection also stays out of line at 0x834b.
  The compiler merges the shape checks at 0x8490 through 0x849b.
  It checks positive RC and uniqueness at 0x84a1 through 0x84af,
  then transfers the unique owner or acquires the shared fields and
  decrements at 0x84d6. The unknown-layout fallback calls reset at
  0x83a5. Neither valid Cons path calls reset. The map stack
  reservation is 104 bytes. It still has two static callback and
  recursive call sites. The four symbols are identical in size
  across the two C fixture compositions.

The generalized helper remains in the complete A and C binaries for
unchanged sites outside the four target functions. The generic callback
ABI and reuse-store consumers remain in all variants. The new code
changes compiler inlining, branch ordering, spills and code layout.
Do not infer the timing ranking from source RC counts or symbol sizes.

## Reproduction

Run from the repository root. Verification is the default; no timing
binary runs unless `--timing` is present.

```sh
python3 experiments/list-performance/second-feasibility.py \
  --policies eager --sanitize \
  --output /tmp/list-second-verification.json \
  --evidence /tmp/list-second-evidence.tar.gz
```

After coordinating exclusive measurement time:

```sh
python3 experiments/list-performance/second-feasibility.py \
  --timing --cpu 4 --policies eager --pairs 12 --iterations 2048 \
  --output /tmp/list-second-timing.json
```

Select fixtures, policies, modes, cases and sharing with the corresponding
plural arguments and `--sharing`. Every repetition runs the selected
modes serially on one CPU. The order rotates and reverses on adjacent
repetitions. The output retains raw samples, order, checked digest,
paired ratios and medians. Fold is checked separately because neither
original timing driver times fold. The archived drop-guided and hybrid
fixtures are selectable, but the completed second verification is eager
only.

## Proof limits

A backend change would need a stable binding identity, a proven ordinary
layout with two fields, positive owning count, both distinct coordinate
projections exactly once, the last consuming reset or drop and the same
non-escaping reuse token. An owned parameter does not prove uniqueness.
A tag or a measured list sharing distribution does not prove ordinary
layout. B and C avoid this layout assumption for the fast operations
through runtime guards, but the source patch recognizes only the exact
observed generated blocks. None establishes a general backend matcher,
proves signal-origin representation facts or changes production code.

# Traditional list path inspection at 5bb255b

The large list RC and PAP reductions do not require Perceus. The current
compiler's independent list transfer and callback flags already deliver
them. With all flags off, two narrower runtime changes have measurable
instruction-count savings but no reduction in allocations or RC
operations. Neither changes the destination forwarding mechanism.

## Exact baseline

The probe used the prebuilt compiler at HEAD 5bb255b. Its SHA-256 matches
the archived compiler matrix. Every freshly generated off/off C file
matches the matrix hash byte for byte. All generated code and final RC
dumps are in [code evidence](non-perceus-code.txt.gz). No fresh build was
claimed, since opam is unavailable.

In the original Perceus fixture, the emitted C has:

- `rizz_list_fold` lines 949–981: increment both projections, decrement
  the parent, increment the retained callback, apply it to the
  accumulator, apply the intermediate PAP to the head, recurse.
- `rizz_list_append` lines 983–1010: increment both projections, reset
  the parent, recurse, reuse the shell or allocate.
- `rizz_list_reverse_acc` lines 1012–1041: increment both projections,
  reset, increment the borrowed accumulator, reuse or allocate, recurse,
  drop the result of the intermediate construction.
- `rizz_list_map` lines 1051–1082: increment both projections, reset,
  increment and apply the retained callback, recurse, reuse or allocate.
  Both integer and string wrappers call this same generic function.
  Unique eager map also reuses the Nil.

The existing matched transfer recognition in
`src/lib/backend_c.ml:278–287,451–492` already eliminates the child
increment/decrement pairs on unique ordinary two-field owners. Shared
owners retain the same increments and positive-count decrement.
The existing retained application recognition at lines 288–299 and
516–523 already eliminates the callback retain/release pair for an
exact zero-capture PAP. It also eliminates the intermediate PAP in
consecutive exact arity-two applications. The runtime exact guards and
fallbacks are at `src/runtime/core.h:496–523`. The polymorphic map/fold
function has no proof that its argument's runtime arity or captures are
fixed. It cannot replace a general application with an unguarded direct
call.

The archived matrix is evidence of independent list flag gains with
Perceus off, not of changes to the flags-off baseline. Raw pointer RC
is the sum of raw increments and decrements. Pure rows use 64 nodes;
reactive rows cover the complete event region.

| Case | Off/off raw RC | Off/transfer | Off/callback | Off/both |
|---|---:|---:|---:|---:|
| Append unique | 258 | 2 | 258 | 2 |
| Append shared | 194 | 194 | 194 | 194 |
| Reverse unique | 387 | 131 | 387 | 131 |
| Reverse shared | 323 | 323 | 323 | 323 |
| Int map unique | 257 | 129 | 129 | 1 |
| Int map shared | 258 | 258 | 130 | 130 |
| String map unique | 449 | 193 | 321 | 65 |
| String map shared | 386 | 386 | 258 | 258 |
| Dashboard list-heavy | 5,533,696 | 5,533,696 | 4,329,472 | 4,329,472 |
| Dashboard sparse | 739,296 | 727,008 | 636,768 | 624,480 |
| Dashboard dense | 10,688,096 | 9,726,560 | 9,048,416 | 8,086,880 |
| Ready direct list sparse | 143,360 | 126,976 | 102,400 | 86,016 |
| Ready HO list sparse | 133,120 | 116,736 | 92,160 | 75,776 |

The dashboard list-heavy fold and map consume predominantly shared lists.
Callback alone halves PAP allocations there, 458,752 to 229,376.
Ready direct and HO list-sparse each fall from 16,384 to 8,192 PAPs.
The two destination modes still differ by 2,048 transient signal
allocations and 56,320 block-slot moves in the original sparse fixture,
independent of these list improvements. A baseline list change cannot
eliminate those operations.

## Independent baseline variants

[Probe](non-perceus-probe.py) uses disposable runtime copies. It changes
no generated C, compiler setting, compiler source or production header.
The probe counts with GCC O2 and separately compiles the same original
linked native drivers with GCC O3. It never executes those O3 binaries.

**Positive shared reset.** After the existing signal dispatch, test
`refcount > 1`, decrement the count and return NULL directly. Keep the
original count!=1 path for all other counts and the original unique
reset. The runtime is single-threaded; the count cannot change between
the load and decrement. For a positive count greater than one the
old decrement cannot invoke any deallocator. No dynamic uniqueness or
field-type assumption is needed. In particular, the change does not
transfer a child or alter the storage ownership. The signal path and
nonpositive counts retain the original code.

For the linked original Perceus pure fixture, baseline
`rz_reset_object` at 0x6840–0x6853 follows the shared path at
0x6898–0x68a6, including a call to the nonzero `rz_refcount_dec` path
0x63a0–0x63ba and 0x63e0–0x63ea. This executes 32 instructions, including
four conditional jumps. The variant follows 0x6840–0x6853 and
0x6898–0x68a4, 16 instructions with two conditional jumps. These are
static path traces, excluding the caller. The variant adds a
conditional jump to the unique path; reset symbol size grows from
1,078 to 1,101 bytes. Append, reverse, fold and map symbol sizes do not
change in this fixture.

For the fold's plain drop, `rz_refcount_dec` already subtracts and tests
zero. A generic additional count test inside that function cannot remove
the call frame or branch; it duplicates the existing decision.
A caller-local positive shared fast path could avoid the frame at the
cost of extra checks on unique inputs. The current transfer flag already
implements that shared branch at the precise matched owner site, with
the unique transfer as well. No separate drop-only variant was tested.

**Small saturated application.** Within the existing full-application
branch of `rz_apply1` or `rz_apply1_destination`, use fixed stack arrays
for zero or one captured arguments rather than dynamic alloca. This
does not retain the PAP or collapse two applications. It still copies and
increments the captured argument, if any, decrements the consumed PAP,
and calls the same function through the same ABI and destination call
helper. All other paths remain intact. An exact retained application
that also removes the PAP increment/decrement or consecutive partial
application is the already implemented callback flag, not a new baseline
optimization.

For the pure linked original fixture's zero-capture saturated path,
baseline `rz_apply1` executes 51 selected instructions
(0x6c80–0x6ce0 and 0x6d18–0x6d51). The small-app variant executes 45
(0x5d30–0x5d6f, 0x5f30–0x5f4d, 0x5f1b–0x5f27, 0x5e04–0x5e17).
Both traces include the calls but exclude the decrement and callback
bodies. The helper grows from 398 to 543 bytes, with larger fixed
stack storage. More than one capture adds two tests. This is a modest
native code simplification, compared with the existing callback flag's
allocation and RC savings. Other linked symbol layouts also change;
instruction counts alone cannot establish a speedup.

## Count verification

All 153 executable count cases passed: 51 cases across baseline, reset
and small-app. These include both original pure fixtures, three archived
dashboard cases, and all list/map-scan densities with scheduler 0 or 4
and direct or HO destination mode. Baseline phase profiles match the
archived off/off matrix exactly. The variants match every baseline
counter, site counter, digest, retained shared-list oracle and teardown
invariant, apart from the three new branch hit counters. The profiler
counts each inline positive shared decrement as a raw pointer decrement
and ordinary shared drop, as it did before. It does not attribute a
nonexistent box-level call.

| Case | Shared reset hits | Saturated zero capture | Saturated one capture |
|---|---:|---:|---:|
| Append unique/shared | 0/64 | 0 | 0 |
| Reverse unique/shared | 0/64 | 0 | 0 |
| Int map unique/shared | 0/65 | 64 | 0 |
| String map unique/shared | 0/65 | 64 | 0 |
| Dashboard list-heavy | 258,048 | 258,048 | 487,424 |
| Dashboard sparse | 4,608 | 3,584 | 55,744 |
| Dashboard dense | 289,536 | 256,768 | 632,128 |
| Ready direct list sparse | 0 | 8,192 | 10,240 |
| Ready HO list sparse | 0 | 8,192 | 8,192 |
| Ready direct list dense | 0 | 262,144 | 327,680 |
| Ready HO list dense | 0 | 262,144 | 262,144 |
| Ready direct/HO map-scan sparse | 0 | 2,048 | 10,240 |

No shared-reset improvement is possible in the measured HO event region,
since it has zero hits. The saturated application variant still touches
the same number of RC-managed values and allocates the same number of
PAPs. It is worth considering only as an independent broad runtime
micro-optimization. The larger improvements need either the already
existing transfer and callback paths, or a different ownership,
specialization or calling scheme. No further structural gain has been
demonstrated here.

[Actual counts](non-perceus-counts.json.gz) and
[generated code, RC and linked assembly](non-perceus-code.txt.gz).
Reproduce with `python3 experiments/ho-auto-policy/non-perceus-probe.py`.
No timing or product changes.

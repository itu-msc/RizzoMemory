# Local consolidated research candidate

This branch is a local consolidation, not a published default or a
release recommendation. It retains both previously reviewed histories.

| Reference | Exact local revision |
|---|---|
| Published experimental tracking ref (no fetch) | `c29901622b79af3fc0fc033aefde8a5b49fd8168` |
| Consolidated scheduler/compiler evaluation | `9faacb62b21c238e3261bc961f047f5e801e7c23` |
| Reviewed list, typed backend, HO and auto policy | `5f34c8e6ebb7b5fcf8d8e04a334960a7e7a60739` |
| Common ancestor of the two local histories | `e03ba81b77f95180d3f58a2ba7ea7d5fa29ca87e` |
| Clean merge of both local histories | `966f97f` |

The new branch is `dot/rizzo-research-candidate`. The merge has two
parents, 5f34c8e and 9faacb6, and required no conflict resolution.
The original `dot/rizzo-channel-index-experiment` and
`dot/rizzo-consolidated-evaluation` refs remain unchanged. The
published tracking refs and main are not changed. No push or PR.

The compiler source is the reviewed list and HO compiler from
5f34c8e. The merged runtime adds deferral and singleton refresh
from 9faacb6; the existing scheduler flags remain independent.
The exact parent changes in heap.h were mechanically merged.
The compiler/runtime defaults remain eager reuse, Perceus off,
typed backend off, list performance off, scan, destination off,
HO off and all additional scheduler switches off.

## Local profile

The opt-in `profile-run.sh` selects compiler options and C flags for
its child process only. It uses a temporary GCC/EMCC wrapper and the
existing force-included HO policy. No flags or environment settings
are installed globally. The initial candidate profile is hybrid reuse,
list performance both, Perceus off, typed backend off, with one of
these runtime settings:

| Profile | Scheduler | Destination | Defer blocks | Stable tail | Channel heads | Automatic HO |
|---|---:|---:|---:|---:|---:|---:|
| ready | 4 | 1 | 1 | 2 | 0 | 1 |
| delta | 3 | 1 | 0 | 2 | 0 | 0 |
| scan | 0 | 1 | 0 | 0 | 0 | 0 |

For example, after activating the current toolchain:

```sh
P=experiments/research-candidate
"$P/profile-run.sh" ready _build/default/src/bin/main.exe examples/simple.rizz -o /tmp/rizzo-example
RZ_HEAP_DESTINATION_HO=0 "$P/profile-run.sh" ready _build/default/src/bin/main.exe examples/simple.rizz -o /tmp/rizzo-example-no-ho
RIZZO_PERCEUS=both-stores RIZZO_TYPED_BACKEND=int "$P/profile-run.sh" ready bash -c 'cd web && npm test'
```

Every original switch remains independent. Set `RIZZO_REUSE_MODE`,
`RIZZO_PERCEUS`, `RIZZO_LIST_PERFORMANCE`, `RIZZO_TYPED_BACKEND`,
`RZ_HEAP_SCHEDULER`, `RZ_HEAP_DESTINATION`,
`RZ_HEAP_DEFER_BLOCKS`, `RZ_HEAP_STABLE_TAIL`,
`RZ_HEAP_CHANNEL_HEADS` or `RZ_HEAP_DESTINATION_HO` in the environment
to override the corresponding profile option. Explicit compiler CLI
options win over compiler environment selections. Explicit C define
arguments win over profile-supplied defines; use environment overrides
when running the web build so its requested scheduler and actual C
scheduler agree. The HO header applies only if the HO macro is absent.
Without the wrapper all original defaults remain unchanged.

The `profile-check.py` regression verifies 18 macro selections on GCC
and Emscripten and three actual compiled C comparisons against explicit
compiler settings. They pass, including HO opt-out, destination off,
independent defer/stable/head overrides, and explicit scan HO enable.
[Profile evidence](profile-verification.json).

## Pinned build references

[Build manifest](build-reference.json) records the exact four commit and
tree identities, all source/runtime/stdlib hashes, compiler executable
hashes, toolchain and build commands, and smoke checks. Each compiler
was built from its pinned source in a disposable archive (the candidate
compiler from the fresh local build), not by checking out other branches.
All four compiled the same smoke fixture and returned 42. The published
reference is the pinned locally available tracking ref, not a claim
about a newer remote revision.

## Proof boundary

The consolidation preserves the already reviewed mechanisms. See
[consolidated refinement map](../consolidated/refinement.md),
[list cost and ownership report](../list-performance/README.md),
[HO destination report](../destination-higher-order/README.md) and
[auto policy report](../ho-auto-policy/README.md). The combined runtime
adds interactions that need verification, not a new algorithm.

Known obligations include an injective generation-aware relation over
live ordered signal owners; exact decoded clock descriptor and ready
mask/order under retirement, insertion, deferral and allocation failure;
slot ownership, terminal nonescape, exact adapter identity, one-hop
limit, shared-return fallback and preservation of publication order;
branch-complete reset token consumption and ordinary layout proof;
sound ownership transfer of two distinct child references and preserved
shared acquire-before-consume; retained closure arity/captures,
single-use intermediate, all-owned ABI and effect order; typed
representation provenance and unchanged-field same-slot identity.
The pure semantics and the C effect order need a refinement relation,
not merely an allocation-count comparison.

The proof lane's abstract allocation, retirement, slot, descriptor
and block models are separate from the candidate product code.
No checked universal C/OCaml refinement is claimed. The local
evaluation covers well-formed values and finite successful reactions,
not general productivity, uniform stack bounds, allocator failure
equivalence or all possible effectful callbacks. The original
consolidated 695 measured rows remain historical evidence and are
not repeated here.

# Local consolidated research candidate

The later [local research publication candidate](../research-publication/README.md)
keeps this general profile and adds a separate explicit dense profile.
The measurements below remain historical evidence for this original candidate.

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

## Incremental application evidence

The [application experiment](applications.md) uses the exact archived
consolidated fixture source and independent actual application oracles.
The candidate includes the existing compiled spreadsheet host, dashboard,
Todo, counter/list FRP, pure list and managed HO models. The published
reference lacks some newer diagnostic fields; they remain unavailable,
not zero. All comparisons use the appropriate pinned compiler, stdlib
and runtime. The instrumentation counts direct fused shared decrements
as pointer mutations, unique-shell zero writes separately, actual
PAP allocation/capture ownership and live requested bytes. Memory
is requested runtime allocation size, not RSS or C stack size.

137 native and 113 Node/Wasm counted/plain profiles pass. 113
cross-target logical operation and trace comparisons match exactly.
Forty archived consolidated endpoint controls reproduce the selected
counts, and 90 archived managed HO trace controls reproduce.
The native candidate ready+destination without deferral/singleton
matches the 5f34c8e reference in all 12 selected event count profiles.
The 695 earlier consolidated profiles remain unchanged.

The following native counts compare actual published scan, previous
consolidated hybrid/off with combined ready blocks, and the lean
candidate at the same combined runtime. RC includes actual pointer
increments, decrements and parent-zero writes.

| Workload | Allocations: published / combined / candidate | RC: published / combined / candidate |
|---|---:|---:|
| Unique list | 256 / 256 / 256 | 99,072 / 99,072 / 33,536 |
| Shared list | 16,640 / 16,640 / 16,640 | 115,968 / 115,968 / 115,968 |
| List-heavy | 1,404,928 / 1,290,240 / 1,060,864 | 5,533,696 / 4,902,912 / 3,698,688 |
| Dashboard sparse | 158,240 / 145,408 / 114,304 | 739,296 / 691,072 / 576,256 |
| Dashboard dense | 2,192,800 / 2,037,120 / 1,683,584 | 10,688,096 / 9,909,760 / 7,308,544 |
| Sheet sparse | 2,016 / 1,760 / 1,760 | 8,208 / 7,120 / 6,704 |
| Sheet dense | 491,840 / 409,856 / 409,856 | 1,967,296 / 1,557,504 / 1,557,504 |
| Managed HO dense | 1,179,648 / 1,179,648 / 851,968 | 4,587,520 / 4,587,520 / 2,424,832 |

The dense dashboard allocation difference against either previous
combined compiler endpoint is exactly 353,536 PAP allocations.
List-heavy removes 229,376 PAPs. General Perceus both-stores still
removes 81,920 additional RC mutations in dense dashboard versus the
lean candidate, but no additional allocations. Shared reverse has
16,384 direct shared decrements rather than generic consumption;
there is no reduction in the number of RC mutations. The unique
reverse already obtains the same RC reduction as prior Perceus
both-stores. On the managed HO dense case, list fusion removes
262,144 PAPs; enabling HO rather than explicit 0 removes another
65,536 signal allocations and 327,680 RC mutations. These are separate
mechanisms and not a product of measured latency ratios.

The actual consolidated app has no HO adapter. Its auto and optout
counts are identical; the positive managed HO fixture is distinct.
The actual browser apps have the same property. Deferral and singleton
refresh remain independent. The new merge reproduces the old ready-only
counts exactly, and the new combined managed HO run proves compatibility
of deferral/singleton with forwarding. The measured allocation benefits
must not be interpreted as universal savings in every workload.

## Incremental timing and decision

Native and Node/Wasm timing ran serially on CPU 4 in one agreed quiet
window. The first focused run uses six adjacent AB/BA pairs over seven
application and four HO cases, restricted to available variants.
There are 86 native and 75 Wasm comparisons, not a rerun of 695 rows.
Each sample validates its oracle, compiled configuration and prepared
binary hash. The independent follow-up uses 12 pairs for direct lean
candidate vs published references, and repeats the problematic pure
list comparisons with 4,096 reversals rather than 256. It validates
fresh counted/plain profiles before timing the longer input. All
raw samples, event samples where available and pair orders are preserved
in [timing archive](results/timing-results.tar.gz). The first runner
records complete commands. The follow-up retains workload arguments
and references the prepared binary manifest, so its commands are
reconstructible; it does not retain complete commands or plain oracle
outputs for each sample.
The [runner](runner.py) and [repeat](repeat.py) use the existing
prepared verified executables, not timing instrumented counts.

The table uses directly paired medians, not ratios multiplied across
runs. Lower is better. Pure list in the follow-up is a longer run with
64 managed strings, not the earlier pure-map fixture.

| Workload | Lean vs published scan, native | Lean vs published ready, native | Lean vs published scan, Wasm | Lean vs published ready, Wasm |
|---|---:|---:|---:|---:|
| Unique list | 0.990 | 1.045 | 0.687 | 0.741 |
| Shared list | 0.948 | 0.957 | 0.792 | 0.774 |
| List-heavy | 0.870 | 0.745 | 0.940 | 0.793 |
| Dashboard sparse | 0.560 | 0.800 | 1.031 | 0.882 |
| Dashboard dense | 0.911 | 0.781 | 0.897 | 0.783 |
| Sheet sparse | 0.014 | 0.855 | 0.071 | 1.003 |
| Sheet dense | 1.032 | 0.823 | 1.121 | 0.861 |

| Workload | Lean vs previous combined/off, native | Stores candidate vs previous combined/stores, native | Stores vs lean, native |
|---|---:|---:|---:|
| Unique list, longer repeat | 1.030 | 0.922 | 0.915 |
| Shared list, longer repeat | 0.964 | 0.806 | 1.200 |
| List-heavy | 0.830 | 0.824 | 1.023 |
| Dashboard sparse | 0.891 | 0.870 | 1.017 |
| Dashboard dense | 0.860 | 0.841 | 1.016 |
| Sheet sparse | 0.977 | 0.936 | 1.003 |
| Sheet dense | 0.994 | 1.018 | 0.999 |
| Managed HO sparse | 0.803 | 0.745 | 0.940 |
| Managed HO dense | 0.741 | 0.747 | 0.959 |

The old shared-list adverse result is reduced against the matched
prior combined/stores baseline, but stores remains 20% slower than
lean in the longer native repeat. The lean path is close to the
published native baseline on unique and shared reverse. The initial
short Wasm shared-list stores comparison gave 2.779 against the prior
combined/stores baseline. In the longer 4,096-reversal repeat it is
0.864. Lean against previous combined/off is 0.725, while stores
against lean is 1.070. These large changes with sample duration are
a reason not to pick compiler policy from the short cold Node tests.
The longer unique Wasm stores/lean ratio is 1.108. The initial sparse
sheet Wasm stores/previous stores ratio was 1.293; the targeted
repeat gives 1.035. Some isolated differences are small relative
to run-to-run variation. The native and Wasm gains do not establish
a performance or memory advantage for every workload.

The separate paired scheduler/HO controls at the stores compiler
endpoint show the policy still works with the merged runtime:

| Comparison | Native ratio | Wasm ratio |
|---|---:|---:|
| Ready auto / explicit 0, managed sparse | 0.927 | 0.458 |
| Ready auto / explicit 0, managed dense | 0.933 | 0.918 |
| Ready auto / explicit 0, stock sparse | 1.000 | 1.075 |
| Ready auto / explicit 0, stock dense | 1.000 | 0.997 |
| Scan / ready auto, managed sparse | 3.074 | 1.781 |
| Scan / ready auto, stock sparse | 6.796 | 2.297 |
| Scan / ready auto, stock dense | 0.738 | 0.897 |
| Scan / ready auto, dashboard dense | 0.883 | 0.894 |
| Scan / ready auto, sheet dense | 0.896 | 0.888 |
| Delta / ready auto, dashboard sparse | 0.940 | 0.964 |
| Delta / ready auto, sheet sparse | 0.847 | 0.920 |

The sparse Wasm measurements are noisy; the previous longer HO repeat
provides a more stable independent check. The earlier forced-HO scan
regression remains avoided by identical auto/0 preprocessed C in
the new merge. The separate native count matrix also reproduces the
prior forced scan controls. The dashboard and sheet dense candidates
with scan use less peak requested memory: dashboard 633,360 vs
769,088 bytes, sheet 2,314,752 vs 3,055,968 bytes. Delta sparse sheet
uses 2,937,744 rather than 3,060,288 bytes. The matrix does not
establish a scheduler ranking for every case or for tails.

**Recommended local configuration.** Keep the lean profile
(hybrid, list both, Perceus off, typed backend off) as the initial
candidate. It retains the major RC/PAP reductions, avoids the
shared-list store regression and does not impose the general Perceus
guard when the exact list transfer suffices. Keep both-stores and
typed int as independent opt-ins. The combined typed-int configuration
passed correctness checks, but this incremental timing matrix does
not measure its performance. Ready blocks with destination and
conditional HO are the local sparse HO profile. Scan with destination
and no auto HO is a useful dense/list-heavy alternative; delta with
singleton and destination is a useful sparse workbook/dashboard
alternative. The specific scan/delta timing comparisons above use
both-stores; the lean alternatives have not been directly timed at
those scheduler settings. No universal default change follows.

## Merged regression evidence

- [Native report](../ho-auto-policy/native-merged-966f97f.md): five
  187-test native suites, all 27 scheduler modes in three compiler
  settings, 27 ASan/UBSan mode checks with three 20,000-input seeds,
  96 list/HO regression runs, 212 count controls and 18 separate
  scheduler probes. Includes exact auto/explicit preprocessing,
  ownership/effects/equality/retirement, debug layout, ordinary
  recursion and fallback. The expanded scheduler trace matches
  the scheduler parent.
- [Wasm report](wasm-merged-966f97f/wasm-verification.md): nine
  actual npm test invocations across candidate, published and local
  reference, 315 Chromium tests, positive Node HO checks (135),
  six list regressions and nine scheduler differential configurations
  with seeded traces. Profile-wrapper output hashes match explicit
  build flags. Original web artifacts remain unchanged.

The combined candidate is empirically compatible for the tested
programs. This is a local research branch, not a proof or a general
release configuration.

## Independent Council sign-off

Astra and Sol independently scored the exact consolidated evidence
revision `b5238d7` 9.7/10 each. Both approved local research use
with no material blockers. They independently recomputed all 205
paired timing medians, confirmed the original ancestry, checked the
pinned compiler and prepared binary hashes, and confirmed the lean
profile recommendation.

Minor follow-up: the report now distinguishes the first runner's
archived commands from reconstructible follow-up commands. The
application reproduction instructions include rebuilding all four
pinned references after temporary directories are removed. A
[profile follow-up](profile-followup.json) adds an actual conflicting
CLI/environment selection check, with identical generated C to the
explicit clean invocation. All 18 macro selections still pass.
No product source, measured binaries or historical timing evidence
changed for these refinements. The 9.0 acceptance target was met
by both reviewers.

The scope remains local. No change to the published experimental or
main refs, no push, PR or deployment.

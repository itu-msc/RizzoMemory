# Consumed closure application

Counts only. The product compiler and runtime are unchanged. All candidate
runs use the archived compiler at `966f97f9eb490d6582877c2b299e084f88e9c874`,
with the same product source as `7f8980f`. Compiler SHA256:
`b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`.
The temporary build directory for this run is
`/tmp/rizzo-owned-count.RLtZQq`. The historical archives and builds are in
`/tmp/rizzo-owned-history.fAhAed`. No historical branch was checked out.

## Mechanism and scope

The original helper at `d9701d9:src/runtime/core.h:383-412` tests for a
unique closure and copies its captures into either the all-owned argument array
or a new partial closure. It frees the old shell without releasing captures.
The shared path calls ordinary application.

Candidate `src/runtime/core.h:449-488` already consumes the callable and
the new argument. Its ordinary path adds one reference for each capture,
then decrements the callable; if unique, its destructor releases each
capture. The experiment changes that function only, including its existing
destination-enabled form, in disposable source copies. It tests the
callable's refcount once, skips capture increments on unique application,
and frees the shell without recursively dropping transferred captures.
It retains the existing arity test, argument copy, partial allocation,
destination call, boxed ABI, layout, and evaluation order. The shared
path preserves acquire-before-consume. There is no static uniqueness or
capture-kind assumption.

For a unique callable with n captures and m non-null pointer captures,
the predicted savings are n generic box increments, n generic box
decrements, m actual pointer increments, m actual pointer decrements,
and one shell decrement. Shared application saves nothing. The experiment
does not reduce PAP allocation/free counts. Empty unique callables save
one actual mutation. The instrumented histograms record
`[unique, saturated, captures, non-null pointer captures, calls]`
at each snapshot. Non-null pointer captures include static pointers,
whose RC operations also count in the current runtime.

Do not transplant the old owned advance. In
`d9701d9:src/runtime/heap.h:426-434`, the old unique path advances the
argument before the delayed callable. In candidate
`src/runtime/heap.h:548-579`, advance already consumes the later object
and evaluates the delayed callable before the argument. The old wider
change is neither needed nor equivalent without a separate effect-order
argument.

## Evidence

[counts.json.gz](counts.json.gz) contains all 195 command exit results,
compiled artifacts' hashes, configurations, snapshots, exact histograms,
and checked count differences. Each of 26 policy/workload rows compares
the original and transfer implementation, counted and uninstrumented.
Pure and reactive fixtures use independent expected output from the
reviewed profile correctness corpus. The new `capture.rizz` uses
managed dynamic strings, a list, a captured decorator, shared partial
application, unique partial application, and saturated application.
Its independent expected strings come from the arithmetic
`sum([n,n+1]) + x` with the three input offsets 0, 1, 2.
Dashboard and managed HO drivers check actual values against their
independent host oracles and matching trace digests. All 104 executions
pass; every instrumented row has zero live requested bytes, zero live
signals and balanced allocations, requested bytes and PAP counts at
teardown. The pure/reactive corpus also checks edge balance. No
instrumented versus plain semantic difference occurs.

The exact histogram predictions hold across all 26 rows. No allocation
counts or requested allocation/free bytes change. The following totals
cover full fixture lifetimes, including setup and cleanup.

| Lean workload | Unique calls | Shared calls | Transferred pointer captures | Actual RC mutations, baseline / transfer |
|---|---:|---:|---:|---:|
| Captured string/list/closure | 64 | 24 | 160 | 808 / 424 |
| Pure integers | 48 | 87 | 32 | 1,638 / 1,526 |
| Pure strings | 24 | 81 | 32 | 1,694 / 1,606 |
| Pure structures | 0 | 32 | 0 | 1,077 / 1,077 |
| Reactive history | 169 | 337 | 251 | 4,456 / 3,785 |
| Reactive switch | 125 | 131 | 141 | 3,016 / 2,609 |
| Dashboard sparse | 22,816 | 24,096 | 43,296 | 603,143 / 493,735 |
| Dashboard dense | 213,280 | 246,304 | 360,736 | 7,336,967 / 6,402,215 |
| Managed HO list sparse | 2,048 | 2,048 | 2,048 | 178,176 / 172,032 |
| Managed HO list dense | 65,536 | 65,536 | 65,536 | 2,450,432 / 2,253,824 |
| HO map/scan | 196,608 | 196,608 | 131,072 | 2,972,672 / 2,513,920 |

The lean new-capture histogram contains 32 unique partial applications,
32 unique saturated applications, eight shared partial applications,
and 16 shared saturated applications. All 64 unique calls have captures.
The shared-only pure-structures case has 32 guard checks with no RC
savings. In the representative dashboard, lean settings retain 934,752
saved mutations on the dense full lifetime. Default settings save
1,354,848 of 10,720,615 on that same workload. Event-only dense lean
counts are 7,308,544 / 6,374,560.

## Historical direct attribution

[historical-results.json.gz](historical-results.json.gz) retains exact
fork and branch compiler and binary hashes and command output. The
pinned fork is `f474acc96639f4f90e5cfe6d85c6f9c566b6ac2b`. The
original prototype is `d9701d93bbf7fe1128027c06c60bd3307ed2cca3`.
The branch tip is `10c131db72c82cbe33191ea8bbc3b4f637e9b64f`.
All three built from git archives. The same ordinary single-signal
fixture uses a managed string and list as captures and eight finite
integer events, with no effectful callback or multi-signal ordering
comparison. All three return the independent trace p3:7 through p3:15.
All counted variants free 77 allocations, 3,180 requested bytes, and
17 PAPs; no live bytes or signals remain.

| Historical variant | Actual RC mutations |
|---|---:|
| Fork baseline | 189 |
| Original full owned advance | 69 |
| Original branch with only closure transfer opted out | 149 |

The branch tip reproduces the two prototype rows. The helper alone
saves 80 mutations, exactly 16 unique shells plus 2 times 32 pointer
captures. The opt-out preserves the original wider advance behavior.
The remaining 40 saved mutations belong to other changes in old advance;
they are not evidence for the present candidate transplant.

## Guard cost and next decision

The shared guard must load the callable RC before the copy. Shared
captures still incur the original increments and the shell decrement;
the transfer yields no allocation saving. The `pure-structures` result
is a concrete adverse control. The lean dashboard contains more shared
than unique applications. Shared-only and mixed call sites can regress
if added branches, spills, or code size dominate saved mutations.
[guard-disassembly.txt](guard-disassembly.txt) records the GCC O3
standalone destination application symbol in the lean dashboard,
478 bytes baseline and 651 bytes transfer. GCC versions the copy loops
so the observed shared loop has no per-capture uniqueness test.
It still adds an early RC read and branch, and the partial path has
additional register preservation. This is static evidence, not
a latency measurement.

The counts justify an adjacent serial timing experiment, including
mixed and sparse controls, before proposing any product change.
No timing campaign was run here. The unchanged application hosts
report timing during uninstrumented oracle executions, which was
discarded. Counted hosts report zero time. The uninstrumented O3
binaries are already in the temporary build directory.

## Replay

Activate the pinned toolchain, then run from this directory:

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
root=$(mktemp -d /tmp/rizzo-owned-replay.XXXXXX)
python3 count.py /tmp/rizzo-research-candidate-build.RfXRJI "$root/count-work" "$root/counts.json.gz"
mkdir "$root/history-work"
python3 historical.py "$root/history-work" "$root/historical-results.json.gz"
```

The scripts require new evidence paths and never replace the retained
measurements. All runtime
variants and generated models live in the temporary build directories.
The optional `timing.py` is for the parent to run serially later. It
validates the binary hashes, checks each trial's semantic trace, pins a
specified CPU, and alternates the order of adjacent pairs. It does not
compile. Example, not executed:

```sh
python3 timing.py /tmp/rizzo-owned-count.RLtZQq --cpu 4 --pairs 8 --output /tmp/owned-application-timing.json
```

These finite successful ordinary programs establish resource-count
opportunity, not universal refinement or performance on unseen programs.

# Spreadsheet event allocation and ownership counts

The 1,280-row dense replay makes 16,640 dependent formula calls, the same as
the JavaScript engine. The compiled model still issues 83,252 allocator
requests for 2,530,944 bytes and performs 316,368 reference-count writes.
The allocation and RC counts are identical in scan, ready4 and lean ready4.
Every signal advance hits its destination. No temporary signal objects are
allocated in the event region.

## Reproduction

Use the existing compiler executable from pin `966f97f`. The generated C
SHA-256 is `3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8`.
It matches the prior spreadsheet web evaluation's lean-generated C exactly.
The unmodified generated C is retained in [generated-spreadsheet.c](generated-spreadsheet.c).
The archive contains the host, model, stdlib, runtime and JS modules at that pin.
Instrumentation changes only the disposable archive. It reuses the research
candidate's `instrument_runtime`, `generated` and allocator prefix, then adds
site counters and read-only host exports.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch="$(mktemp -d /tmp/rizzo-dense-followup-alloc.XXXXXX)/archive"
python3 experiments/spreadsheet-dense-followup/allocations/profile.py "$scratch" \
  --compiler /tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe
node "$scratch/web/replay-profile.mjs" > "$scratch/results.json"
```

The compiler uses hybrid reuse, Perceus off, list both and typed backend off.
All three instrumented builds enable destinations and disable channel heads.
Scan uses scheduler 0, ready4 uses scheduler 4, and lean ready4 uses scheduler
4, defer blocks 1, stable tail 2. HO auto is active as configured only for
ready4, but there are no compiler-marked HO adapters in this generated C.
The host uses the existing formula instrumenting convention. Actual calls to
the allocator and RC mutations are counted in the runtime and generated code,
not inferred from visits or constructor occurrences. RC mutations count pointer
increments, decrements and explicit zero writes, not object initialization.
The extra source counters
observe calls before compiler optimization. Requested bytes exclude allocator
overhead, the probe prefix, host startup buffers, JS allocations and stack.
The delta of the lifetime peak field is a high-water increment, not an event
peak. No timing was taken.

The existing seed `0x9b3472a1` and batch counts are unchanged. Each lifetime
checks the initial state, effective action count, all 10,240 cells after
each batch, 96-cell publication and subscription notifications against
`createOracle`. All variants have the same per-scenario full-workbook hash.
All dispose calls report zero live nodes, attachments and index edges.
The runtime retains 136 requested bytes in scan and 32,904 bytes in ready4,
identically after each lifetime. There is no net requested-byte change within
the event regions. These are runtime requests, not process memory.

[results.json](results.json) contains raw counter deltas, exact original source
site descriptions and the verification hashes. [summary.txt](summary.txt)
groups actual allocation sites. [commands.txt](commands.txt) records the
successful build commands.

## Event-region results

| 1,280 rows | Effective actions | Formula evaluations | Visits, scan | Visits, ready4/lean | Allocator requests, scan / ready4 | Requested bytes, scan / ready4 | PAP allocations | Actual RC writes |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Dense, 12 batches | 13 | 16,640 | 116,493 | 16,653 | 83,252 / 83,252 | 2,530,944 / 2,530,944 | 33,306 | 316,368 |
| Sparse, 64 batches | 60 | 224 | 537,660 | 280 | 1,624 / 1,624 | 54,656 / 54,656 | 616 | 6,664 |
| Switch, 32 batches | 96 | 160 | 860,256 | 224 | 1,280 / 1,312 | 43,776 / 44,800 | 480 | 5,248 |

JavaScript's formula evaluations are 16,640, 224 and 160 respectively. Its
visits have a different definition, so those are not compared to Rizzo's
heap visits. No JS allocation or RC comparison is claimed. Zero reallocations
occurred during all compiled event regions. The malloc and free counts and
bytes match in each region.

The destination hits are 16,653/16,653, 280/280 and 224/224 respectively.
The ready4 switch region allocates 32 subscription edges at
`heap_index.h:356`, with 32 matching unlinks. All other request counts and
actual RC mutations equal scan. No ready4 fallback or relabel is recorded in
these traces.

### Exact dense allocation sites

Original generated C line numbers:

| Site | Object | Allocations | Requested bytes |
|---|---|---:|---:|
| 344, `rizz_thunk_69` | Temporary PAP for `rizz_map` | 16,640 | 532,480 |
| 414, `rizz_map` | Later Tail | 16,640 | 399,360 |
| 416, `rizz_map` | Delay thunk PAP | 16,640 | 532,480 |
| 417, `rizz_map` | Delay | 16,640 | 399,360 |
| 418, `rizz_map` | Later App | 16,640 | 665,600 |
| 367, `rizz_thunk_71` | Temporary PAP for global input continuation | 13 | 416 |
| 374, `rizz_mk_sig` | Global Delay thunk PAP | 13 | 416 |
| 375, `rizz_mk_sig` | Global Delay | 13 | 312 |
| 376, `rizz_mk_sig` | Global Later App | 13 | 520 |

That is exactly five requests and 152 bytes per dependent update, plus four
requests and 128 bytes per global input update. PAPs account for 33,306
requests and 1,065,792 bytes. There are no requests for Later Wait, Later
Sync or signal objects in dense. The Delay and Later tags are classified by
the actual generated source site, since constructor tags overlap.

Sparse and switch allocate no signal objects either. Sparse has 280 Delay,
280 Later App, 280 Later Tail, 112 Later Sync and 56 Later Wait allocations.
Switch has 224 Delay, 224 Later App, 192 Later Tail, 96 Later Sync and 64
Later Wait allocations. The existing reset/reuse of sync results avoids extra
sync-result constructor requests. The full site list includes the temporary
partially applied diamond callback at `core.h:476`, absent in dense.

### Applications and RC

Dense: 49,946 saturated applications, zero partial applications, 49,946
captured argument copies, 33,306 pointer capture copies, 16,653 unique full
applications. 16,653 unique applications copy a pointer capture and release
it again as the PAP dies. The 16,640 dependent formula callbacks all miss
`rz_apply1_retained`'s zero-capture fast path. All 16,640 misses are saturated
one-capture PAPs. Sparse has 112 hits and zero misses; switch has 64 hits and
zero misses. `rz_apply2_retained` and HO forwarding are unused on all three
traces.

Dense performs 116,558 pointer increments and 199,810 pointer decrements.
Of those, 66,573 increments and 99,879 decrements mutate PAP refcounts.
The separate box-level diagnostics count 33,306 no-op increments and
66,612 no-op decrements. No-op box checks are not actual RC writes or
necessarily machine instructions in the optimized uninstrumented build.
For example, generated lines 127-128 release the two immediate Int arguments
16,640 times each, and line 168 releases the immediate Unit 16,640 times.
Those 49,920 wrapper checks do not mutate RC. Generated line 413
increments the immediate global head 16,640 times and also does not mutate RC.

## Recommendations, not implemented or timed

1. **Elide the temporary PAP for a compiler-certified pure Delay thunk that
   returns a saturated-on-next-argument PAP.** The exact example is
   generated lines 164-170 and 341-345. The all-owned thunk consumes its
   captured callback and ignores Unit. Its body only lifts `rizz_map` with
   that capture, and the return is immediately applied by
   `heap.h:568-578` after advancing the argument. The equivalent root HO
   branch is at lines 361-381. This represents 16,640 temporary allocations
   and 532,480 bytes in the dense replay, about 20.0% of requests and 21.0%
   of bytes. The 13 global input cases at lines 367 and 172-178 have a
   similar shape, but they are not required for the first optimization.

   A narrow implementation can use compiler metadata for an exact thunk
   entry with one capture, ignored Unit, pure closure construction, exact
   target and saturation arity. No representation change is needed.
   At the Later App advance site, extract an owned capture where the
   normal thunk would create the PAP, then release the owned delayed/thunk
   references according to the existing retirement order. Evaluate the
   argument at the same point as now, then call the all-owned target with
   the captured argument and new argument. Preserve the exact destination
   claim via `rz_call_destination`. The marked body may only construct
   that PAP; do not skip effects or generalize to arbitrary Delay force,
   OSTAR, unknown closures, partially applied or overapplied targets.
   Preserve existing shared Delay/thunk paths and retained captures.
   All 16,653 Later App objects are unique, but zero Delay objects are unique
   at the current force site. Do not assume that consuming a Later App
   makes its Delay or thunk unique early. Preserve the sequence: force or
   certified closure extraction, obtain the argument Later, release the old
   Later App, advance the argument, invoke the target. The allocation reduction above is the direct
   count of the targeted site, not an observed optimized result or a timing
   prediction.

2. **Extend the retained exact unary callback path to a saturated one-capture
   PAP.** Generated `rizz_map:415` passes the retained callback. It has
   arity two and one capture, formed once per row at line 628, with entry
   `rizz_sheet_dependent_value_ALL_OWNED216` at line 123. At
   `core.h:496-512` the current predicate requires zero captured fields;
   the fallback increments the callback, copies and retains the capture
   at line 464, and decrements the callback at line 467 before calling.
   This misses 16,640 times in dense, or 33,280 avoidable callback RC writes,
   10.5% of the actual dense RC count. The capture is immediate in this
   workload, but the general fast path must retain any pointer capture to
   transfer an owned reference. Keep the caller's ownership of the function,
   pass the argument owned, and use the existing all-owned entry without
   changing its signature. Validate the live PAP type, exact arity and
   one-capture shape. Keep the existing fallback for every other case.
   The saturated call happens at the same point and with the same
   effective function/capture ownership during callback execution.
   Sparse/switch already use the zero-capture hit and must remain unchanged.

These opportunities target different operations, and neither requires
changes to signal representation or the scheduler. The source-count
evidence does not establish a speedup. Any implementation needs tests of
shared captures, non-immediate values, dynamic source switches, effects,
destination-disabled paths and retirement before timing.

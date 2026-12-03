# Source-generated monomorphic continuation

The source clone passed the native and Node Wasm workbook oracles. It removed
66,560 actual RC mutations from the large dense event trace with Delay fusion
enabled. It did not remove any event allocations. Typed off and int gave
identical allocation and actual RC counts.

## Inputs

The original and clone use the exact `d6bd48a` workbook, host, runtime and
stdlib. Only the clone changes the line in [sheet.patch](sheet.patch).
The entry, host and frontend are unchanged. This tests one source-generated
monomorphic specialization. It does not implement or prove a general
compiler transform.

The compiler hash is
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`.
All eight builds use hybrid reuse, Perceus off, list both, ready4 with
destination, HO auto policy, deferred blocks, stable tail 2 and channel
heads off. Typed off/int and Delay fusion off/on are independent controls.
Both fusion modes use byte-identical generated C for a given source and
typed setting.

Scratch: `/tmp/rizzo-scalar-clone.xWs9Sc`. The `no-fusion` subdirectory
contains the four fusion-disabled controls. Neither directory is shared with
the typed worker.

## Generated code

Original off C lines 634-646 construct the retained callback PAP with one
row capture and call map. The map body at lines 418-435 calls
`rz_apply1_retained` and stores the managed callback PAP inside the Delay
thunk. The thunk at lines 353-357 constructs the temporary map PAP when
forced without fusion.

Clone off C lines 643-672 call `rizz_sheet_dependent_value` directly and
construct the same Tail, thunk PAP, Delay and LaterApp objects. The thunk
stores the immediate row, not a pointer to the callback. The final RC
at lines 327-343 confirms the direct call, the capture and the same fresh
signal shape. The clone still has a boxed signal head and a boxed direct
formula call, with the integer typed mode emitting a guarded raw integer
formula body.

The metadata at clone C lines 57-64 maps `rizz_thunk_4` and
`rizz_thunk_4_ALL_OWNED227` to `rizz_sheet_dependent` in both typed
settings. The actual fusion hook recognizes 16,640 dependent thunks
with immediate captures and 13 input thunks with pointer captures in
the large dense trace. The original has 16,640 map hits with pointer
captures and the same 13 input hits. The static certificate therefore
survives cloning.

## Event counts

These counts hold in native and Wasm and both typed modes. Requested bytes
exclude allocator overhead and host buffers.

| Rows | Fusion | Source | Requests | Requested bytes | PAPs | Actual RC writes |
|---:|---:|---|---:|---:|---:|---:|
| 128 | 0 | Original | 8,372 | 254,592 | 3,354 | 31,824 |
| 128 | 0 | Clone | 8,372 | 254,592 | 3,354 | 21,840 |
| 128 | 1 | Original | 6,695 | 200,928 | 1,677 | 26,793 |
| 128 | 1 | Clone | 6,695 | 200,928 | 1,677 | 20,137 |
| 1,280 | 0 | Original | 83,252 | 2,530,944 | 33,306 | 316,368 |
| 1,280 | 0 | Clone | 83,252 | 2,530,944 | 33,306 | 216,528 |
| 1,280 | 1 | Original | 66,599 | 1,998,048 | 16,653 | 266,409 |
| 1,280 | 1 | Clone | 66,599 | 1,998,048 | 16,653 | 199,849 |

With fusion, each dense dependent tick removes two pointer increments
and two pointer decrements. The retained application fallback no longer
increments the callback PAP and consumes that reference in saturated
application. The fused Delay capture increment and old thunk capture
release no longer mutate a managed callback. At 1,280 rows the removed
33,280 increments and 33,280 decrements are all PAP RC writes.
The 16,640 retained saturated callback fallbacks and their full
applications disappear. The probe still sees 16,653 capture stores and
16,653 releases, but the dependent capture is now immediate. No
constructor allocation site disappears from the event path.

Without fusion there is one more callback increment/decrement pair
per dependent tick because both thunk and temporary PAP carry the callback.
The clone then removes six RC mutations per dependent tick, 99,840
at 1,280 rows. The fusion benefit on the clone is one RC mutation per
dependent hit, still three per input hit, and still one 32-byte temporary
PAP allocation per hit. This explains the non-additive RC savings.

The sparse, switch, churn and diamond event traces never change the dense
global input. All their event allocation and actual RC counts are unchanged
by cloning. Formula counts, effective actions, publications, scheduler steps
and destination hits agree. The independent profile runner checks every
allocation-site total against the allocator total.

## Setup counts

The clone removes precisely one initial 32-byte callback PAP, one pointer
increment and one pointer decrement per row in every case and fusion mode.
The retained thunk itself is not removed.

| Rows | Requests saved | Requested bytes saved | PAPs saved | Actual RC writes saved |
|---:|---:|---:|---:|---:|
| 128 | 128 | 4,096 | 128 | 256 |
| 1,280 | 1,280 | 40,960 | 1,280 | 2,560 |

At the original setup allocation site, C line 640 allocates 1,280
`sheet_dependent_value_ALL_OWNED216` PAPs in the large workbook. That
allocation has no counterpart in the clone. All other setup allocations
have the same totals. Actual setup counts and per-site raw samples are
retained. Native starts a fresh process per fixture, whereas Wasm reuses
one module across lifetimes. The comparison is within each target and
lifetime order.

## Verification

All eight production and counted native builds passed all ten fixture
cases, 160 checks total. Node production and counted each passed 970
operations across 20 lifetimes in every build, including the five
scenarios and individual-input and batched replays. The full-workbook
digest is
`99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`
in every case. The per-batch initial and event counted formula records
are byte-equivalent as JSON values across all four modes for each fusion
state. All lifetimes retire live nodes, attachments and counted edges.

The global input is shared by all dependents in the unchanged host.
A separate ordinary global-input control repeats equal values and changes
to positive and negative values, then restores the initial workbook.
It checks every cell and publication, exact effective counts, one
formula evaluation per dependent per effective input, live-node and
edge plateaus, and disposal. It passed 32 native production/counted
cases and 96 Node production/counted repeated lifetimes across both
sizes and both fusion states. No malformed cases were run.

[Evidence archive](evidence.tar.gz) includes the exact generated C and final
RC, command lines, all raw profile reports, and verification records.
[evidence.sha256](evidence.sha256) verifies the extracted archive members.
[differential.json.gz](differential.json.gz) contains normalized event and
setup deltas for every target, mode and scenario, produced by
[summarize.py](summarize.py). The compiled modules, native binaries and
complete source trees remain in scratch.

## Timing

No timing samples were collected. Only the uninstrumented `production`
native binaries and `spreadsheet.{mjs,wasm}` modules are timing artifacts.
The parent can run the same independent native and Node measurement
scripts when the quiet window is confirmed. The two scratch roots each
have mode names `original-off original-int clone-off clone-int`,
verified native builds under `native/MODE`, a Node verification report,
and the anchor `lean-ready/web/bench/dense-baseline-replay.mjs`.
`timing.sh` runs these four modes in the selected scratch root after the
explicit quiet-window environment variable is set. No timing output
uses counted or profiling modules.

The experiment does not establish speedup or general source-equivalence
beyond the verified workbook behavior.

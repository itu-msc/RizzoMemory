# Dense spreadsheet scheduler counts

Research at `7df0527`, using the prepared `7f8980f` product archive and `966f97f` compiler output. No elapsed-time samples were taken. No product changes were made.

## Reproduction and limits

```sh
bash experiments/spreadsheet-dense-followup/scheduler/count.sh \
  /tmp/rizzo-sheet-web-research.h3f5rt > /tmp/sheet-scheduler-counts.json
```

`count.sh` compiles temporary native drivers with the original archive's `web/spreadsheet-host.c` and exact `web/.build/spreadsheet-counted.c`. It reads the existing heap counters, plus one observation of whether the global signal is the first node before each global event. It compares event effectiveness and the 32-bit FNV word digest of the whole workbook after every action with the independent JS oracle. The JS engine itself is compared word for word with the oracle. For each scenario, it also runs the existing three prepared counted Wasm modules with the same action and digest check. All modes dispose to zero live nodes and native modes dispose to zero edges. No timing APIs are called. This is a count comparison, not native timing or Wasm instruction profiling. Native index byte counts differ from Wasm due to pointer sizes. The existing full browser/Node word-for-word verification remains independent evidence.

Raw output is `counts.json.gz`. The native `lean-ready-front-order` variant changes only a condition in a disposable runtime copy. Its logical counts differ from lean ready only in `order_steps` on dense. The prototype has not run the general scheduler regression suite or a timing comparison.

## Exact work at 1,280 rows

The dense trace is 12 batches and 13 effective global writes. Batch index 7 writes then restores the global value. Each write visits the global signal and every D formula. It never touches the L/R/J/S/C formulas. There are 8,961 live Rizzo signals, 11,521 indexed edges and 374 ready blocks at initialization. The disconnected input is a host value, not a Rizzo signal. The JS implementation counts an extra logical disconnected node.

The sparse trace has 68 actions, 56 effective A edits, four effective disconnected writes and eight no-ops. Each A edit updates A, L, R, J, S. The diamond receives two notifications but executes once. The four disconnected events have no ready candidates. The JS diagnostics count one check for *every* action including no-ops; Rizzo does not count rejected identical writes as heap visits.

| Mode | Dense heap visits | Sparse heap visits | Dense order steps | Dense ready tree steps | Dense block moves | Dense clock collector nodes | Dense singleton nodes | Dense destination hits |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| published scan | 116493 | 537660 | 0 | 0 | 0 | 0 | n/a | n/a |
| published ready | 16653 | 280 | 242827 | 74672 | 382980 | 33306 | n/a | n/a |
| candidate scan, destination | 116493 | 537660 | 0 | 0 | 0 | 0 | 0 | 16653 |
| candidate delta 3, singleton 2, destination | 16653 | 280 | 0 | 0 | 0 | 0 | 33306 | 16653 |
| candidate ready 4, unoptimized runtime flags | 16653 | 280 | 242827 | 74672 | 382980 | 33306 | 0 | 0 |
| lean ready 4 | 16653 | 280 | 242827 | 74672 | 0 | 0 | 33306 | 16653 |
| lean ready 4, singleton off | 16653 | 280 | 242827 | 74672 | 0 | 33306 | 0 | 16653 |
| lean ready 4, first-node order shortcut | 16653 | 280 | 0 | 74672 | 0 | 0 | 33306 | 16653 |
| JS | 16653 | 292 | n/a | n/a | n/a | n/a | n/a | n/a |

All modes execute exactly 16,640 D formulas and 224 sparse formulas. Existing counted Wasm modules agree with the corresponding native visit and formula counts. The table's detailed scheduler counts are native. Delta mode 3 substitutes 296,517 priority-queue moves for ready 4's dense block tree/order work. No mode falls back. Lean ready does no edge links or unlinks during dense or sparse, and all 16,653 dense refreshes hit stable singleton descriptors. Disabling the singleton optimization moves the same 33,306 Later nodes into the clock collector, which then normalizes and patches the unchanged single descriptor. There is no dense edge churn to eliminate. Stable-tail checks hit 168 of 280 sparse advances. The remaining sparse tails include J and S's multiple triggers.

Per dense event, lean ready performs two wait-bucket visits, 1,280 dependent-edge visits, 1,281 enqueue attempts and successful enqueues, 1,281 candidate pops, 18,679 order steps, 5,744 ready tree steps and 375 block activations. It has 1,281 destination hits, 1,281 singleton matches and 2,562 singleton Later-node inspections. The 375 activations include reseeding the first block after the global node pops. There is no temporary block movement, reattachment, clock spill, trigger patch or fallback. The dense order steps count one entry in `rz_heap_block_before` plus one per parent visited by either rank computation. They do not count machine instructions.

## Source evidence

- `web/spreadsheet.rizz:10-17` defines each D as `map (sheet_dependent_value row) global`, with a pure integer add. `web/spreadsheet-host.c:185-205,242-252` creates the global root before all rows, retains each D and creates no optional children at startup. `web/.build/spreadsheet-counted.c` in the lean archive, lines 404-425 and 628-640, implements this with `rizz_map` and a row-capturing closure. Each new map tail is APP(TAIL(global)); the channel signal's tail is APP(WAIT(channel)).
- `web/spreadsheet-host.c:332-378,398-415` validates changed writes, calls `rz_step` for each effective write and preserves order inside a batch. `web/src/spreadsheet/workbook.js:85-106` generates the two traces. `web/src/spreadsheet/js-engine.js:35-74,77-108,110-140,168-172` builds preallocated typed-array fanout and rank queues; `propagate` enqueues D once and computes each integer value. Each D is terminal. JS has no general clock or heap-order work. It does not skip the D calculations outside the projection.
- `src/runtime/heap.h:467-503` seeds the channel and consumes candidates in heap order, or scans the remaining suffix if the index falls back. `heap_index.h:881-916` searches the wait bucket. `heap_index.h:918-942` walks dependent edges, tests source/owner order, evaluates watch eligibility and enqueues. `heap_blocks.h:379-403` computes ranks for non-adjacent blocks. `heap_blocks.h:405-443` deduplicates by ready bit, refreshes the tree on block activation/deactivation and pops the earliest bit from the earliest ready block.
- `src/runtime/heap.h:385-455` tests the tick, updates the head/tail, patches the index, notifies, then attaches survivors. `heap_index.h:755-849` decodes the new singleton clock and matches the existing edge, or falls back to collector/normalizer/patch. `heap.h:206-234` delays registration of transient insertions and `heap_index.h:863-877` attaches surviving insertions before the current cursor. `heap.h:169-204` removes a signal from the ready block and detaches subscriptions before unlinking the signal. `heap_index.h:498-509` handles a transitioning owner's old edge when the consumed Later releases the source.

## Recommendation

1. First-node notification order shortcut. At `heap_index.h:918-942`, for scheduler 4 only, compute `source_first = source->prev == &rz_heap_head` once before iterating the dependent list. If true, reject only `source == edge->owner`; otherwise preserve the existing `rz_heap_block_before` condition. The global source is first on all 13 dense events. In the disposable count build this eliminates all 242,827 dense order steps with all other counters unchanged. Sparse, switch, churn and diamond counters are identical. The actual edge traversal, watch mask, enqueue, ready ordering and callbacks are unchanged.

   The order proof follows from list membership. The first live node precedes every other linked node. The installed edge's owner is live and linked. The index is available while candidates are active; removed owners detach edges and clear their ready bit, and a transitioning source retirement unlinks its edge. Deferred survivors are inserted before current and are not attached until after notification. If surviving or transient linked nodes precede the source, the shortcut does not apply. The condition is evaluated after the tail update; enqueue in mode 4 only modifies ready bits/tree cache and cannot change heap membership or order. Self-dependencies remain rejected. Thus the shortcut is equivalent to `rz_heap_block_before` for every edge, not a change in evaluation or retirement semantics. It needs valid-program scheduler differential and effect tests, then actual Wasm/browser timing before adoption. A speedup is not established by counts.

2. Lower priority: eliminate the redundant root `rz_ticked` traversal for indexed ready4 candidates only, with a counted/debug assertion of `rz_ticked` at the call boundary, and leave the scan path and inner SYNC tests unchanged. There are 16,653 successful candidate validations, 33,306 Later-node tests for the dense APP(singleton) tails. Seeding proves a matching WAIT. Notification proves an updated TAIL or eligible WATCH before the owner. An installed Later owns its source; unique-object reset cannot mutate a still-owned source. A queued owner that is removed or reused loses its ready bit, and its replacement is inserted before the cursor. A surviving candidate's tail is unchanged until its advance. Source heads and updated epochs do not change again after their cursor passes. For valid programs, this makes a candidate's root tick true until pop. SYNC advancement must still check both branches to preserve `Left/Right/Both` and effect order. This alternative has not been implemented or checked against general scheduler traces; the recommended first-node shortcut has a much smaller proof scope.

Do not remove stable-tail refresh merely because dense descriptors match. Pointer identity is insufficient if allocations are recycled, and the old source can retire during advance. Do not introduce a scan fallback for this dense workbook without a measured benefit and sparse controls. It scans 99,840 extra nodes while doing the same formulas. The first-node optimization cannot remove the 16,640 eager formula evaluations or their compiled continuation costs and therefore cannot be assumed to close the JS gap.

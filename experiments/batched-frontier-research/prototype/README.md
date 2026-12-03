# C prototype

Base: `89195917385e35cfecf68fab9669f60cf3674eb8`. The experiment is a patch to two runtime headers in a scratch tree. The product headers, scheduler defaults, block layout and stats ABI are unchanged in the repository.

| Define | Default | Effect for scheduler 4 |
|---|---:|---|
| `RZ_HEAP_FRONT_ORDER` | 0 | A source whose `prev` is the actual heap head sentinel uses identity instead of block order to reject itself. |
| `RZ_HEAP_INTERVAL_ACTIVATION` | 0 | Seed and notification can defer ready-summary repair for contiguous newly activated blocks. |

The switches are independent. The front-order-only build corresponds to the model's `shortcut` mode. Both switches enabled correspond to `interval`. Interval activation without front order uses the same repair algorithm but retains the original order comparisons. Neither switch implements the model's pending-mask or drain modes.

## Implementation

The activation batch is a local variable in `rz_heap_seed` and `rz_heap_notify`. No state persists between calls. An empty notification or a notification with candidates disabled returns before initializing the batch or reading the first-live predicate. Seed returns before batch initialization if it has no wait bucket entries. Collisions in the old wait index still require the channel comparison.

At batch entry the counter is `max(4, root.height)`, with height zero if the root is null. Duplicate ready bits, owners without a block, and new bits in already ready blocks do not consume this counter. The first counter-sized set of real empty-to-nonempty transitions use the original eager refresh. Subsequent activations extend either end of the pending interval if adjacent. On a gap, the code flushes the old interval while the new block's mask is still zero. It then starts a new interval with the new block and publishes its bit. The batch flushes again at loop exit.

For one or two deferred blocks, the flush uses the original eager refresh for each block in increasing order. For more than two blocks it computes the exact absolute ranks of both endpoints with subtree counts and parent links. The recursive repair starts at the root. For a subtree with first absolute rank `start` and size `subtree_count`, its half-open rank range is `[start, start + subtree_count)`. It skips subtrees disjoint from the inclusive dirty rank interval. For an intersecting subtree, the left child's start is unchanged and the right child's start is one past the current block's rank. It repairs children first, then recomputes the node's cached first-ready block. It never stops a long repair because a summary did not change.

The patch retains the ordinary eager enqueue entry point and does not change pop, dequeue, clear, index release, block insertion, removal, split, merge or rotation. Each batch enqueue records the same attempt, successful new bit and activation statistics as the original enqueue. The notification's WATCH-only lazy tag read is in its original location after order qualification. Combined TAIL/WATCH does not force that read.

Batch storage is two block pointers, one `size_t` count and one unsigned counter. This is 32 bytes on LP64 and 16 on Wasm32 with ordinary ABI alignment, excluding stack temporaries and the AVL recursion. There are no per-block fields, allocation calls or persistent flags.

## Correctness

Seed and notify are enqueue-only operations for scheduler 4. Neither calls the continuation, changes subscriptions, allocates index state, moves slots, mutates tree topology or pops a candidate. Ranks and the linked block order remain exact. Notification can compare order while the ready summaries are stale, because the order predicate does not read those summaries.

The first-live predicate tests the actual heap list. A deferred live survivor before the source prevents the shortcut even if the survivor does not have a block. If the source's previous link is the head sentinel, every other live owner is strictly later. The identity test then gives the same answer as the ordinary block-order test. The original predicate and its WATCH ordering remain in effect otherwise.

Within an activation interval only zero-to-nonzero changes can invalidate a cached first-ready block. All changed blocks are contiguous and counted exactly once. Only their ancestors, including themselves, can have stale summaries. A subtree intersects the interval if and only if it contains at least one changed block. Its root is therefore in the ancestor closure. Disjoint subtrees retain exact caches. A postorder traversal of the intersecting subtrees recomputes each ancestor from exact children and current ready masks, as in the model's `interval_repair`.

For a short interval, running the original eager propagation on every changed block is sufficient even though the ready bits were set before the flush. Activation only moves an earliest-ready summary earlier, or sets a previously null summary. Each changed block begins a propagation. If a summary stays the same, that child cannot change its parent's minimum. Any other changed descendant is repaired by its own propagation. Once the paths are complete, every affected node has the exact summary. Before an unrelated new bit is published or a call returns, the prior interval has been repaired.

Both batch loops stop on candidate disablement and flush at their single exit. Scheduler 4 enqueue cannot itself initiate fallback or index release, because it performs no allocation. Empty and inactive paths own no deferred state. After the flush, fallback, clear, immediate enqueue, survivor registration and the next pop are all ordinary operations with exact caches.

A dirty interval of k blocks has O(k + H) intersecting nodes in an AVL tree of height H. Endpoint rank walks cost O(H), and disjoint recursive checks are bounded by the number of intersecting nodes. Short intervals retain ordinary eager propagation. These are operation bounds, not elapsed-time predictions.

## Operation counters

The patch contains an optional `RZ_HEAP_FRONTIER_COUNT(field)` hook. Without a definition it expands to a no-op. The separate `frontier-counts.h` provides one possible definition and counter storage. Compile with `-include /absolute/path/to/frontier-counts.h` to collect it in an experimental single translation unit.

- `shortcut_tests` counts identity comparisons when the source is first live.
- `activation_gate_tests` counts real zero-to-nonzero transitions examined by the gate.
- `activation_neighbor_tests` counts attempts to extend a nonempty dirty interval. One attempt can inspect both adjacency links.
- `activation_deferred_blocks` counts deferred transitions.
- `activation_interval_flushes`, `activation_interval_range_repairs` and `activation_interval_list_visits` count nonempty flushes, long flushes and blocks visited by short flushes.
- `activation_interval_rank_steps` counts endpoint parent hops, separately from product `order_steps`.
- `activation_interval_checks` counts non-null recursive subtree intersection tests. `activation_interval_visits` counts their intersecting nodes that receive cache repair.

The existing `tree_steps` counter includes eager propagation and one step per rank-pruned node actually repaired. The interval visits are a subset of that counter, not extra tree refreshes. Endpoint ranks are not included in `order_steps`. Counts for short eager repair remain in `tree_steps`; list visits do not count the parent steps. The separate counters illustrate model correspondence, rather than an instruction count. No product statistics structure was modified.

## Reproduce

From the repository root, with the base product files present:

```sh
bash experiments/batched-frontier-research/prototype/run-smoke.sh
```

The script exports the base runtime headers into a temporary directory, checks and applies `frontier.patch` there, generates the existing native scheduler model, and compiles each switch combination using both ordinary and channel-head wait indexes. All ready builds use scheduler 4 with deferred blocks and singleton tail refresh. It compares complete deterministic native traces with scheduler 0 and runs the directed C probe on each combination. The probe checks exact selected signal order and independently recomputes every cached minimum after notification, seed and each pop. It forces self and earlier-only WATCH edges with a non-Option head, both interval directions, duplicate bits, a three-block interval, a two-block interval, a singleton, empty and inactive notification, dense channel seed, and fallback after a batch with pending candidates. The counter-enabled probe asserts the gate and flush counts for the directed notification. The native scheduler tests use the patch without counter hooks.

To apply the patch to an existing scratch checkout of the base:

```sh
git apply --check /absolute/path/to/prototype/frontier.patch
git apply /absolute/path/to/prototype/frontier.patch
```

Add the two compile definitions independently to the desired ready scheduler profile. These checks do not establish Wasm behavior, sanitizer coverage, allocation-failure behavior during callbacks, or performance. No timing was taken.

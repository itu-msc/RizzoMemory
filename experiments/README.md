# Signal scheduler experiments

The C runtime normally visits every live signal for each input event. These experiments index immediate triggers to reduce that work when few signals tick. Ready blocks also remove the heap-wide order relabel that the earlier indexed modes can need when insertions repeatedly use the same gap.

| `RZ_HEAP_SCHEDULER` | Mode | Event processing |
| --- | --- | --- |
| 0 | Scan, the default | Walk the linked heap and test each signal's current tail. |
| 1 | Candidate | Index immediate triggers and pop candidates in heap order. Rebuild an owner's subscriptions after it advances. |
| 2 | Auto | Use candidate mode until another enqueue would exceed the pending limit. The limit is one eighth of the starting heap size, rounded down, with a minimum of 64. Then scan the rest of the event. |
| 3 | Delta | Patch only changed trigger roles after advancement. Use the same binary queue and order labels as candidate mode. |
| 4 | Ready blocks | Use the delta index with ready masks in blocks of up to 32 adjacent signals. An AVL tree tracks the first ready block in heap order. |

## Same-event order and fallback

The linked list defines the scan order and insertion cursor. An advancing closure can read another signal's `head` without a `Later` edge to it. When both can tick in the same event, their order determines which head the closure sees. Candidates therefore follow the linked-list order, which can differ from creation order. [Signal heap notes](../notes/docs/signal-heap-graph.md) · [Patrick Bahr's pinned Rizzo semantics](https://github.com/pa-ba/rizzo-metatheory/blob/fcc4ea1478bbe9bbc88324eba4bf6450721bfae4/Rizzo/Semantics.lean)

The index starts with waits for the input channel. Each completed advance can mark more owners in the remaining suffix. A tail tests the source's tick for this event, and a watch also requires a `Some` head. The wake predicate combines the branches of a select. Advancement still tests each branch separately to choose left, right, or both. The runtime advances the old tail, copies back the new head and tail, and publishes from that new state. Fresh allocations go before the cursor and start unticked. The replacement tail and surviving allocations become eligible on later events. A ready mark follows its owner through block changes and is cleared before a deleted signal's address can be reused. [Heap traversal](../src/runtime/heap.h) · [Trigger index](../src/runtime/heap_index.h) · [Ready blocks](../src/runtime/heap_blocks.h)

On adaptive fallback or queue growth failure, the runtime discards pending candidates and scans from the current cursor if seeding failed, or from the current owner's successor once its advance completes. If clock collection, index allocation, or ready-block allocation fails, the runtime also disables the index until heap initialization. A partial candidate set can omit an eligible owner. Restarting at the heap head could advance an owner twice.

Ready blocks bound slot movement by the block capacity and use logarithmic tree maintenance for splits, merges, and changes to the first ready block. Dense events still process every signal that advances. Wait-bucket collisions can force a walk over unrelated edges. Wait-table growth, epoch rollover, and index teardown can also touch state outside the ready set.

## Run the experiments

Run from the repository root with the compiler dependencies installed. Native benchmarks also require Python 3.10 or later and a C11 compiler. Set `CC` to choose the compiler for the native experiment drivers. [Compiler setup](../README.md#development)

```sh
opam exec -- dune runtest
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
bash experiments/ready-blocks/test-blocks.sh

results=$(mktemp -d)
python3 experiments/ready-blocks/bench.py --case fixed-100000 --case dense --case same-gap \
  --output "$results/native.json"
python3 experiments/ready-blocks/bench.py --quick --sanitize

"${CC:-cc}" -Isrc/runtime -DRZ_HEAP_SCHEDULER=3 \
  experiments/clock-delta/runtime-probe.c -o "$results/clock-probe" -lm
"$results/clock-probe"
```

The native benchmark compares modes 0, 3, and 4 by default. Repeat `--case NAME` to select workloads. Use `--quick` for fewer events or `--counted-only` to skip timing.

For a native program, set the mode at C compile time. For example, recompile the C emitted by `rizzoc` on Linux or macOS:

```sh
opam exec -- dune exec rizzoc -- -o output examples/quit.rizz
cc -Isrc/runtime -DRZ_HEAP_SCHEDULER=4 output.c -o output-ready -lm
```

For the Wasm comparison, use the browser toolchain. The launcher builds production and counted workbooks for all five modes from this checkout. It writes JSON to the given path, relative to the caller's directory or absolute. Pass `--verify-only` after the output path to run trace and counter checks without timing. [Browser toolchain](../web/README.md#run-locally)

```sh
results=$(mktemp -d)
bash experiments/ready-blocks/run-workbooks.sh "$results/workbooks.json"
```

## Representative measurements

These measurements used the first combined build, before the Wasm closure allocation cleanup. The commands above rerun the workloads on the current checkout. Native figures are median / nearest-rank p95 in microseconds per individual event, pooled across 24 serial rotations. Timing builds ran without counters. Separate counted builds checked callback order, values, update flags, and survivor counts. [Measured revision](https://github.com/itu-msc/RizzoMemory/commit/6210222e6ce6612d3fb1d52b80eb7f337886ae04)

| Native workload | Scan | Delta | Ready blocks |
| --- | ---: | ---: | ---: |
| Eight active, 100,000 dormant | 464.689 / 567.655 | 0.590 / 0.680 | 0.929 / 0.999 |
| Dense, 8,192 active | 465.699 / 501.913 | 929.723 / 1,012.150 | 784.517 / 857.127 |
| Same-gap insertion, removal, and probes | 502.365 / 595.575 | 8.880 / 278.583 | 3.175 / 13.670 |

In the fixed sparse case, scan made 25,602,048 signal visits and each indexed mode popped 2,048 candidates. In the same-gap replay, delta relabeled 52 times, for 5,242,120 signal visits during relabels. Ready blocks recorded zero relabel and scan visits. Dense fan-out favored scan.

The Wasm figures are median / nearest-rank p95 in milliseconds for the sum of core times in one prepared replay, across 21 warm samples per case. Core measures the Wasm host's ordered input processing in Node. The separately measured bridge, publication, and cold setup are outside these figures.

| Wasm workbook, 1,280 rows | Scan | Delta | Ready blocks |
| --- | ---: | ---: | ---: |
| Sparse | 3.747 / 3.849 | 0.077 / 0.084 | 0.094 / 0.102 |
| Dense | 3.298 / 3.324 | 3.318 / 3.343 | 3.781 / 3.857 |
| Switch | 5.771 / 5.959 | 0.064 / 0.078 | 0.080 / 0.108 |
| Mixed | 11.555 / 11.869 | 9.314 / 10.381 | 10.545 / 11.821 |

The workbook modes agreed on per-event digests. The counted run also checked updated-cell masks. For the sparse replay, scan visited 537,660 signals and each indexed mode in the table popped 280 candidates. Ready blocks used 95,600 reserved index bytes after a 1,280-row fan-out, compared with 40,960 for delta. Those counters cover runtime index allocations. Wasm linear memory capacity is a separate measurement. The sparse gains and same-gap results come with steady-workload costs. Scan remains the default.

## Verification scope

The native differential runs matched scan traces in modes 0 through 4 and checked nested-step rejection. ASan and UBSan covered three seeds of 20,000 events per mode. The ready-block probe covered same-event insertion of a ready owner between two pending owners, slot changes with pending marks, address reuse, and recovery after a failed split. Each of the five Wasm builds passed 1,804 checked batches across 36 workbook lifetimes in production and counted runs. The per-event digests matched across the five modes.

Lean 4.30.0 checked immediate trigger, edge replacement, and publication laws against the pinned semantics. In the abstract model, an exact candidate set in scan order preserves the scan's advance trace and final state, including fallback on the remaining suffix. Lean also checked that the recursive block minimum picks the first marked owner in flattened order and that moving block boundaries preserves this choice when marks follow their owners. These results assume correct descriptors, advancement, order, and mark membership. The C differential and sanitizer runs exercise the implementation. A refinement proof connecting C cursor movement, mask and tree updates, cached minima, reference lifetimes, and fallback to the abstraction remains open.

## Channel subscription heads

An independent compile-time option, `RZ_HEAP_CHANNEL_HEADS=1`, indexes distinct input channels instead of individual wait edges. It reduces memory for shared-channel waits and avoids traversing unrelated edges on a hash collision. It has no consistent advantage in ordinary event latency and costs more memory when waits use distinct channels. The option is off by default. See the [experiment and measurements](channel-heads/README.md).

## Stable-tail descriptor specialization

`RZ_HEAP_STABLE_TAIL=1` skips the full delta refresh when the new tail proves that its singleton trigger matches the installed subscription. Compiled `mk_sig` workloads and native mixed workloads showed about 4% lower median event time, with a repeatable sparse p95 regression. The option is off by default. See the [experiment and measurements](stable-tail/README.md).

## Stable-tail performance follow-up

Deferred ready-block registration removes block maintenance for temporary result signals. A separate singleton refresh decodes simple changed clocks once. The combined opt-in variant reduced compiled native median event times by about 20% versus plain ready blocks. Wasm gains were smaller, and repeated tail measurements show run-level variability. Scan remains the default. See the [performance follow-up, Council review and results](stable-tail-council/README.md).

## Destination passing

`RZ_HEAP_DESTINATION=1` lets compiler-marked terminal signal constructors stage their owned payload directly for the outer advance. The option is off by default. See the [baseline profile, implementation and measurements](destination-passing/README.md).

## Combined scheduler and destination passing

The [combined evaluation](combined/README.md) checks independent and combined opt-ins. Destination passing already removes the temporary block moves for eligible results; deferral still reduces moves for some residual boxed and nested results. Both remain opt-in.

## Combined frame-limited reuse

The [application evaluation](combined-frame/README.md) compares the three compiler policies and independent runtime options on compiled spreadsheet selectors, todo, counter/list FRP and a new dashboard with immutable histories. Guided reuse reduces RC traffic but does not uniformly lower allocations.

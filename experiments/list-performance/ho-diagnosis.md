# Higher-order list sparse scan diagnosis

The prior sparse scan regression has a concrete native code explanation worth testing. GCC changed the tick-check code for every visited root, including roots that never enter the higher-order destination path. Ready blocks avoid those dormant visits and also avoid temporary signal insertion and removal work when forwarding succeeds.

## Recorded timing and workload

The original [runner](../destination-higher-order/run.py) used GCC 14.2.0, O3, no stats, CPU 4, and 12 serial repetitions with rotated and reversed mode order. Its [host](../destination-higher-order/host.c) checks every root and updated flag after each event, outside the timed interval. It measures only `rz_step` (heap update, event value release, and registered outputs). The [model](../destination-higher-order/model.rizz) builds and maps four list elements, folds the result, creates the tuple and continuation, and waits on its channel. HO forwards the destination through `dh_apply`. Direct mode in this comparison means destination passing enabled without HO forwarding, not the separate `dh_direct` workload.

| List case | Direct median, ms | HO median, ms | Median paired HO/direct |
|---|---:|---:|---:|
| Scan sparse | 1.595 | 1.783 | 1.127 |
| Scan dense | 16.924 | 16.510 | 0.975 |
| Ready blocks sparse | 0.703 | 0.627 | 0.897 |
| Ready blocks dense | 20.819 | 18.823 | 0.894 |

All 12 scan sparse pairs were slower (1.028 to 1.312). All 12 scan dense pairs and ready-block sparse pairs were faster. These are existing samples from [timing.json](../destination-higher-order/timing.json), not new timing.

## Count decomposition

The [probe](ho-probe.py) extracts the exact generated C from the original timing archive and checks its SHA-256, the original host, and all runtime headers against the recorded hashes. The probe compiles separate O3 count binaries with the existing heap stats, allocation instrumentation, and public `RZ_HEAP_VISIT` hook. It checks the exact APP and WAIT shape and classifies each visit by the waiting channel. It permits zero active owners in a temporary host copy. The compiler, runtime, and original experiment are unchanged.

All 16 count runs passed. Each row aggregates 64 events, with identical semantic digests and all 64 per-event digests across modes and schedulers for each case. Sparse and dense digests and allocation deltas match the archived count results exactly. All teardowns have zero heap signals and live edges.

| Scheduler / case | Active visits | Dormant visits | Fresh signals direct / HO | Block moves direct / HO |
|---|---:|---:|---:|---:|
| Scan sparse | 2,048 | 260,096 | 2,048 / 0 | 0 / 0 |
| Scan dense | 65,536 | 0 | 65,536 / 0 | 0 / 0 |
| Scan active32 | 2,048 | 0 | 2,048 / 0 | 0 / 0 |
| Scan dormant4064 | 0 | 260,096 | 0 / 0 | 0 / 0 |
| Ready blocks sparse | 2,048 | 0 | 2,048 / 0 | 56,320 / 0 |
| Ready blocks dense | 65,536 | 0 | 65,536 / 0 | 1,502,208 / 0 |
| Ready blocks active32 | 2,048 | 0 | 2,048 / 0 | 39,960 / 0 |
| Ready blocks dormant4064 | 0 | 0 | 0 / 0 | 0 / 0 |

Scan sparse is exactly 127 dormant visits for each active advance. The transient direct result is inserted before the current cursor and removed before the loop advances, so it does not add a scan visit. See [heap.h](../../src/runtime/heap.h#L190), [fallback result handling](../../src/runtime/heap.h#L420), and [the scan loop](../../src/runtime/heap.h#L449). Scan active32 has the same event allocation requests and bytes as sparse: direct 36,864 / 1,409,024, HO 34,816 / 1,228,800. Scan dormant4064 has zero event allocations or destination attempts. Those two controls separate the operation counts, not the time contributions.

Ready blocks sparse has 2,048 candidate visits, wait-edge visits, enqueues, delta refreshes, and stable delta hits in both modes. Both visit 4,096 clock nodes, with no fallback or event edge links/unlinks. The dense case scales those counts by 32. There is a second real saving in HO: direct inserts a temporary signal into the ready-block order, then removes it; these operations move slots ([heap_blocks.h](../../src/runtime/heap_blocks.h#L230), [remove](../../src/runtime/heap_blocks.h#L325)). HO fills the original destination instead. Ready blocks active32 has a different block occupancy than sparse and direct splits one block, with one extra allocation of 328 bytes. Thus removing idle owners does not perfectly isolate the active indexed scheduler overhead.

The probe also records 4 KiB virtual-address-bin transitions as a locality proxy. Scan sparse shows 37,632 dormant signal-page changes, 257,024 signal/tail same-page visits and 258,048 tail/wait same-page visits in both modes. Active signal-page changes are 256 in both. The instrumented observations do not indicate a different dormant address pattern. They cannot measure cache misses, prefetch behavior, TLB misses, allocator reuse, or cache interference from active work in a native timed binary.

Full phase counters and digests: [ho-results.json.gz](ho-results.json.gz).

## Native code from the original timed binaries

Examined the four original O3 executables from the recorded timing directory without running them. See [ho-native.txt.gz](ho-native.txt.gz) for symbol sizes, SHA-256 values, disassembly and jump tables. The probe also produces fresh O3 disassemblies without stats or instrumentation. The relevant symbol sizes match the original binaries on this machine.

| Symbol | Scan direct size, bytes | Scan HO size, bytes | Ready direct size, bytes | Ready HO size, bytes |
|---|---:|---:|---:|---:|
| rz_heap_update.constprop.0 | 2,940 | 3,802 | 796 | 796 |
| rz_heap_advance_current | Inlined | Inlined | 921 | 1,903 |
| rz_ticked.isra.0 | 326 | 326 | 326 | 326 |
| rz_advance_destination | 1,628 | 1,169 | 1,698 | 1,698 |
| rz_apply1_destination | 2,256 | 1,582 | 478 | 478 |
| rizz_dh_list_maker | 1,325 | 1,325 | 1,466 | 1,466 |

The source tests the tick before doing destination work ([heap.h](../../src/runtime/heap.h#L377)). However, the scan direct binary inlines the tick switch into `rz_heap_update.constprop.0`. For this fixture's APP whose tag is 6, the jump table at 0xd878 maps to 0xa7f0, which loads the WAIT argument and redispatches. WAIT tag 1 maps to 0xa8a0, which compares the channel. On a dormant miss it jumps straight to 0xa7c2 and advances the cursor already in a register. There is no call to `rz_ticked` on this path.

Scan HO instead loads the later at 0xa471 and calls `rz_ticked.isra.0` at 0xa47b. The function saves three registers, dispatches APP to 0x3870, follows the WAIT, compares the channel at 0x3926, restores registers and returns. The miss at 0xa482 branches to 0xa456, which reloads the global cursor before advancing it. The scan HO update reserves 0x118 bytes of stack versus 0x98 for direct. The outer visit-loop change, not a new semantic tick operation or destination attempt, affects 260,096 dormant visits per sparse run.

Ready blocks keeps advance-current out of line in both binaries. Both call `rz_ticked.isra.0` (direct 0xc916 and HO 0xc31a). HO's root forwarding expands advance-current, but there is no corresponding switch in dormant traversal code and no dormant visits in this fixture.

The generated maker's list_map/list_fold functions have matching native symbol sizes across modes for each scheduler. Direct root advance uses `rz_advance_destination` and `rz_apply1_destination` to call the PAP for `dh_apply`. The adapter uses ordinary `rz_apply1` with a null destination. The inner list-maker wrapper claims no destination and the final constructor allocates a temporary signal. HO checks that the outer PAP has arity two and one captured argument, matches the compiler adapter predicate, transfers a reference to the captured PAP, and applies it with the destination. The list-maker all-owned wrapper then forwards that destination into the maker which fills it. See [root forwarding](../../src/runtime/heap.h#L347), [application](../../src/runtime/core.h#L450) and the extracted generated C at probe time. The HO active native call paths also change and cannot be assumed to cost the same apart from the saved allocation.

There is concrete evidence for loss of tick inlining and cursor-register retention in scan, and for elimination of block-slot moves in ready blocks. Neither static inspection nor counts establish cycle cost, the share of the historical 12.7% regression attributable to each mechanism, or whether the same result holds on another compiler or input. A native count run perturbs code generation and locality. The pure dormant and active32 controls can test the predicted direction without such instrumentation after coordination. They are separate heaps and are not an exact additive timing decomposition.

## Reproduce

Count only, from the repository root. The evidence directory must be new. This command compiles the O3 native binaries for disassembly but executes only the count binaries:

```sh
python3 experiments/list-performance/ho-probe.py \
  --evidence /tmp/rizzo-ho-list-counts
```

After an agreed quiet window, repeat direct and HO in alternating pairs on one allowed CPU. This checks the counted digest after every native run and records paired ratios for sparse, dense, active32 and dormant4064 across schedulers 0 and 4. It uses the original host with only the zero-active assertion relaxed. No stats or allocation interceptors are enabled, and the output contains the exact commands and disassembly.

```sh
python3 experiments/list-performance/ho-probe.py \
  --evidence /tmp/rizzo-ho-list-repeat \
  --timing --counts /tmp/rizzo-ho-list-counts/results.json \
  --cpu 4 --repetitions 12
```

No new timing was performed. The next question is whether a scan-only dormant run reproduces the direction of the regression while active32 improves or stays neutral. Ready-block dormant-only does almost no scheduler work, so absolute samples there are more informative than ratios alone.

## Repeated timing

The coordinated repeat uses 24 alternating pairs on CPU 4.
All native oracles match the counted reference. The original
sparse scan result of 1.127 is not reproduced.

| Case | Median HO/direct | Min | Max | Direct median ms | HO median ms |
|---|---:|---:|---:|---:|---:|
| s0-list-sparse | 0.988 | 0.848 | 1.090 | 1.588 | 1.573 |
| s0-list-dense | 0.918 | 0.845 | 1.054 | 18.033 | 16.630 |
| s0-list-active32 | 0.913 | 0.682 | 1.155 | 0.545 | 0.503 |
| s0-list-dormant4064 | 1.000 | 0.868 | 1.040 | 1.018 | 1.018 |
| s4-list-sparse | 0.906 | 0.751 | 0.985 | 0.687 | 0.621 |
| s4-list-dense | 0.899 | 0.850 | 1.083 | 20.809 | 18.643 |
| s4-list-active32 | 0.904 | 0.743 | 1.020 | 0.616 | 0.560 |
| s4-list-dormant4064 | 1.010 | 0.868 | 1.190 | 0.002 | 0.002 |

The scan dormant-only median is neutral, despite the original
binary's different tick code. The active-only median improves
8.7%. The sparse scan median is now 0.988. This supports the
conclusion that the original regression is sensitive to
native code generation, cache effects or run conditions, not
a demonstrated structural overhead of the forwarding operation.
The ready-block sparse and dense gains reproduce.

The actual eliminated signal allocations and block-slot moves
remain structural advantages of HO, independent of list RC.
An optimized boxed list path may reduce active work in both
modes, but it cannot remove the temporary result allocation
or its ready-order maintenance. These are separate mechanisms.

[Repeat samples](ho-repeat.json) and
[generated C, O3 assembly and commands](ho-repeat-evidence.tar.gz).

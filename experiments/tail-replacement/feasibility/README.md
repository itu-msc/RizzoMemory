# Exact scalar root tail replacement feasibility

Result: the allocation and reference-count predictions hold in native and Node Wasm for ready-blocks 4 and scan 0, with Delay fusion enabled. No compiler or product files changed. The source is the actual automatic-off generated C from the pinned compiler `1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb`, at repository HEAD `0bb98410bead0d1cee9c32349e287b16160a2654`.

Event-region results at 1,280 dense rows, 13 effective global input events:

| Variant | Allocations | RC writes |
| --- | ---: | ---: |
| Original off | 66,599 | 266,409 |
| Automatic off | 66,599 | 199,849 |
| Replacement off | 39 | 169 |

The removed sites are the four allocations in `rizz_map_SCALAR_CONTINUATION0`: Tail, thunk PAP, Delay and App. Each loses 16,640 allocations. The remaining three sites belong to `rizz_mk_sig` and each allocates 13 times. The allocation count falls by 66,560 and RC writes fall by 199,680. Setup allocation sites match automatic-off. No other event allocation site or count changes. All sparse, switch, churn and diamond event metrics match automatic-off exactly.

Native verification passes both production and counted builds across both sizes and all five scenarios. Node production and counted verification match the JS oracle in all six variants, with 970 events and 20 lifetimes per variant. The oracle hash is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Destination counters, scheduler counters and work counts match within each scheduler. Live allocation bytes and disposal state match automatic-off.

The graph audit runs three lifetimes per size and scheduler. Each dependent points at the same global signal, whose RC is rows + 1. All four continuation objects are RC1. Each replacement retains all four object identities across ordinary input updates; every effective global input recomputes each row's formula, and equal input does not step. Native and Node shared-global checks pass for both sizes and six variants.

## Guard and lifetime argument

The separate flag `RZ_HEAP_TAIL_REPLACEMENT=1` requires destination passing. An ordinary tick must succeed first. The guard runs after the ordinary scheduler transition/detach and old head release, and before Delay fusion. It inspects the current owner head's immediate kind only. It checks the exact App, Delay, one-capture arity-2 PAP and ordinary Tail, each with RC1, the exact generated thunk function pointer, immediate Int capture, valid live source signal with a current-epoch Int head, and source != owner. All guard failures leave the standard fallback unchanged apart from the ordinary work already performed. There is no write to the continuation or source.

The old Tail owns its source reference. Positive source RC and live list links establish its lifetime, and the four uniqueness checks exclude any external owner of a continuation object. The exact borrowed boxed-ABI formula `rizz_sheet_dependent_value` calls `rz_builtin_add` and returns an immediate Int without ownership transfer, allocation or effect. The retained capture is immediate. Direct evaluation reads the current source head each tick. The existing root ownership goes to the existing destination publication with the ordinary NULL result marker. The scheduler epilogue is unchanged. The global input continuation never matches the exact scalar thunk pointer.

This is disposable exact-workbook metadata. It is not a compiler certification or a general scalar optimization. No separate malformed-value probes, debug builds, no-fusion counts or timings were run.

## Evidence and timing

Scratch: `/tmp/rizzo-tail-replacement.hWGeMS`. Its `SHA256SUMS` records the patches, original/automatic/replacement generated code, instrumented profiles, native binaries, Wasm modules, fixture hashes, oracle and graph results. `check.json` records the 40 target/scheduler/scenario allocation comparisons. The uninstrumented native binaries and Node Wasm production modules are built and verified. Use `timing.sh` only in the parent's confirmed quiet window; it checks exact build hashes and verification evidence. No timing samples have been collected.

To reproduce, run `prepare.sh`, `run.sh`, `graph.sh`, and `check.py` in that order with a new scratch path.

## Completed feasibility timing

The parent ran forward and reverse native/Node comparisons after
the proof lane released its quiet window. All six modes use 21 warm
samples. The second reverses the base mode order. The raw timing
reports and timestamps are in the evidence archive.

| Large dense core, replacement/automatic | Forward | Reverse |
|---|---:|---:|
| Native ready4 | 0.496 | 0.551 |
| Node ready4 | 0.561 | 0.524 |
| Native scan | 0.563 | 0.563 |
| Node scan | 0.698 | 0.539 |

The dense gain warrants the compiler-certified prototype. The Node scan
forward control differs considerably from reverse, and unrelated sparse
ready4 Node ratios are 1.036 and 1.092. These are local ratios of medians,
not a universal speedup or non-regression bound.

The [evidence archive](evidence.tar.gz) retains the original scratch
manifest members and both raw timing reports. The [member hashes](evidence.sha256)
are independent of the scratch directory.

To reconstruct the two timing orders after a coordinated quiet window,
use the prepared scratch and a fresh output directory:

```sh
S=/tmp/rizzo-tail-replacement.hWGeMS
D=$(mktemp -d /tmp/rizzo-tail-feasibility-replay.XXXXXX)/timing
CONTINUATION_QUIET_WINDOW=confirmed experiments/tail-replacement/feasibility/timing-orders.sh "$S" "$D"
```

The wrapper reproduces the recorded commands. Its path guard was checked;
the revised wrapper was not used to collect new samples.

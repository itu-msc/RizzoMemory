# Compiler list mode count and timing matrix

`compiler-matrix.py` compiles the current Rizzo sources with the actual
`--list-performance off|transfer|callback|both` flag crossed with
`--perceus off|both-stores`. All runs use eager reuse. Neither the compiler
nor the runtime in `src` is modified by this runner.

## Count runs

```sh
python3 experiments/list-performance/compiler-matrix.py pure --output /tmp/list-pure-counts.json.gz
python3 experiments/list-performance/compiler-matrix.py reactive --output /tmp/list-reactive-counts.json.gz
python3 experiments/list-performance/compiler-matrix.py ho --output /tmp/list-ho-counts.json.gz
```

The pure group uses both complete linked Perceus fixture source compositions
from `baseline/linked-code.tar.gz` and their original independent count and
timing drivers. Each input has 64 nodes. The native oracle checks every
result and retained input before releasing them. The count region is only
the transformation; the separate setup and teardown snapshots verify
ordinary-object and PAP allocation/free balance across the entire run.

The reactive group uses the retained original combined-frame source and
drivers from `baseline/borrowed-feasibility.tar.gz` (the archived
`5c7d403` application, not the manually optimized variant). It validates
each list-heavy and sparse/dense dashboard digest and heap size against
the archived baseline. Counts cover setup, the event region, and teardown.

The HO group compiles the current
`experiments/destination-higher-order/model.rizz` and runs its host oracle,
with the active-only restriction relaxed to permit dormant-only controls.
Both list and ordinary map/scan workloads use 64 events and these root counts:

| Density | Active | Dormant |
|---|---:|---:|
| Sparse | 32 | 4,064 |
| Dense | 1,024 | 0 |
| Active-only | 32 | 0 |
| Dormant-only | 0 | 4,064 |

The HO group crosses scheduler 0 and 4 with the direct and higher-order
destination modes. It verifies the complete sequence of event digests and
the original forwarding and signal-allocation invariants, plus final
empty heap and zero live edges. The scheduler's live-edge count is allowed
to differ between scheduler 0 and 4 during setup and events.

All groups compare the compiler's omitted list flag with explicit off.
The pure group's off C is byte-identical to the archived output at the
same Perceus mode. For dashboard, off/off compares to the archived C hash;
both-stores/off matches the retained Perceus both C after normalization
of the store-preserving reuse calls. The HO off/off C matches the archived
C after normalization of the previously documented preprocessor guard.
There is no archived HO both-stores C to compare.

## Counter scope

The runner uses the Perceus/stores profiler on disposable copies of the
runtime and generated C. The existing counter fields still report actual
runtime and generated calls, ordinary constructor allocations, frees,
reuses and masked stores. PAP allocations include closures and partial
applications; the PAP bytes counter sums their requested allocation sizes.
PAP increments/decrements count calls to the raw runtime RC functions for
these objects.

A generated fused shared decrement skips the runtime box and raw decrement
functions. The runner counts it in `direct_shared_dec` and adds it to
`raw_dec_pointer`, but does not add a nonexistent box call. Fused shared
reset/drop counters remain separate from the old generic reset/drop
counters. Fused unique drops explicitly retire the ordinary allocation.
Their assignment of zero to the owner count is not counted as a raw
decrement. Thus the raw RC totals are comparable to the pinned baseline.
The callback counters distinguish actual direct calls and fallback paths
for retained arities 1 and 2. No estimate based on the number of sites
substitutes for executed calls.

The HO host uses its original allocation-request profiler (including raw
realloc requests and signal allocation requests). The stores allocation
wrapper preserves the original malloc call's file origin so the HO host
can identify the fresh signal allocation. The stores counters are
`rz_malloc` and nonnull `rz_free` calls, not a complete process heap or
hardware memory-access profile. Cleanup proves ordinary constructor and
PAP balance as well as the host's heap invariants, not a leak analysis of
all allocator types or a sanitizer run. Pure count snapshots use the
original count driver, while native timing uses the exact corresponding
linked timing driver. Instrumented counts are never used for timing.

## Native timing commands

Run only in a coordinated quiet window. The runner requires a matching
count artifact and checks compiler, runtime, source and generated C
hashes. The timed binaries use the original uninstrumented runtime and
GCC O3. Pure timings cover only the transformation with independent
construction, checks and destruction outside the interval. The other
groups time only `rz_step`. Measurements are serial on one allowed CPU.
Every comparison executes adjacent AB/BA pairs, with six pairs in each
order by default. All raw samples, execution orders and paired ratios
are retained.

```sh
for group in pure reactive ho; do
  python3 experiments/list-performance/compiler-matrix.py "$group" \
    --timing --counts "experiments/list-performance/compiler-${group}-counts.json.gz" \
    --cpu 4 --pairs 12 --output "/tmp/list-${group}-timing.json"
done
```

Use repeatable `--case` and `--pair` selectors to restrict the actual
timed pairs. Optional `--scheduler 0|4` restricts HO. The intra-config
pair syntax is `PERCEUS/LIST=PERCEUS/LIST`; it includes an independent
end-to-end comparison rather than a product of ratios.

```sh
python3 experiments/list-performance/compiler-matrix.py pure --timing \
  --counts experiments/list-performance/compiler-pure-counts.json.gz \
  --cpu 4 --pairs 12 --case map-int-unique --case map-int-shared \
  --pair 'both-stores/off=both-stores/transfer' \
  --pair 'both-stores/off=both-stores/both' \
  --pair 'off/off=both-stores/both' --output /tmp/list-map-timing.json
```

The HO group also executes independent adjacent direct-vs-HO pairs at
fixed compiler modes for off/off, both-stores/off and both-stores/both.
These are separate from the intra-config list-mode comparisons. The
following command measures the direct optimized baseline and the HO
optimized result against direct optimized without deriving either from
unpaired medians.

```sh
python3 experiments/list-performance/compiler-matrix.py ho --timing \
  --counts experiments/list-performance/compiler-ho-counts.json.gz \
  --cpu 4 --pairs 12 --case list-sparse --case list-dense \
  --pair 'off/off=both-stores/both' \
  --pair 'both-stores/off=both-stores/both' \
  --pair 'direct:off/off=ho:off/off' \
  --pair 'direct:both-stores/off=ho:both-stores/off' \
  --pair 'direct:both-stores/both=ho:both-stores/both' \
  --output /tmp/list-ho-timing.json
```

No new timings were collected in the count phase.

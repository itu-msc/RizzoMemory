# Stable-tail descriptor specialization

This experiment follows [thesis §6.2, Specialised implementations of combinators](../../pdf/sections/body/LimitationsAndFutureWork/limitations.tex). The thesis proposes avoiding the repeated LaterApp, Delay and closure allocations in `mk_sig`. Here the narrower question is whether the scheduler can keep an existing subscription without rebuilding its trigger descriptors. No compiler transformation or change to the Later representation is needed for this experiment.

## Correctness condition

The standard library defines `mk_sig d` as `(fun a -> a :: mk_sig d) |> d`. The continuation captures the same Later argument `d`, so recursive applications of this particular combinator have the same immediate trigger descriptors. The compiler lowers `|>`, `wait`, `tail`, `watch` and `sync` to tagged constructors in `src/lib/transforms/pure_to_rc.ml` and emits ordinary constructors and reference-count operations in `src/lib/backend_c.ml`. Other applications can return arbitrary signals. Equal Later tags or equal continuation functions alone do not prove invariant descriptors. Reuse of a freed allocation address is also not a proof.

The prototype uses `RZ_HEAP_STABLE_TAIL=1` with indexed modes 3 and 4. It checks the *new* owned tail after advancement and after releasing the result. It requires exactly one remaining subscription edge and follows zero or more LaterApp argument fields to a single wait, tail or watch. The key and role mask must match the installed edge exactly. Under these conditions the full collect, normalize and patch procedure would leave precisely this edge unchanged. The guard requires no scratch array, normalization or patch. It still inspects the new clock, so this is a guarded descriptor optimization, not a static proof of all future iterations.

The optimization does not bypass `rz_ticked` or `rz_advance`. For a watch, presence of `Some` must still be tested on each relevant event. Select and sync still evaluate their individual branches and choose left, right or both. For a switch, the new tail is tested against the currently installed edge, not against an assumption about the old clock. A different key, different role mask, sync, never, or a missing or multiple subscription causes the normal delta update. No old Later value is retained across advancement. The existing source retirement logic removes an edge if its source dies while that owner is advancing. A surviving source edge denotes a live source; matching its key with the new tail's owned reference preserves the edge. If the index has been disabled, neither the guard nor descriptor refresh runs. Survivor registration, ordering, scan fallback and publication remain unchanged.

This covers simple singleton tails only. A repeated `mk_sig` over a sync can have stable descriptors, but the prototype deliberately does not attempt to prove equality of that clock. It does not avoid the allocation work proposed in the thesis.

## Measurements and decision

Retain this optimization as an opt-in mode. It saves about 4% of event time in the compiled `mk_sig` and mixed workloads, without changing index memory or allocations. The sparse compiled workload also shows a repeatable p95 regression, so the evidence does not justify enabling it by default.

On December 2, 2026, the existing native benchmark ran 24 alternating serial rotations of mode 4 and `4-stable` on an AMD Ryzen 5 8600G using GCC 14.2.0, `-O3 -std=c11`, and logical CPU 4. Channel heads were disabled in both configurations. Timing builds omitted counters. All 14 counted cases agreed on their digests. The two added workloads compile [model.rizz](model.rizz) with the normal Rizzo compiler and call the generated `stable_model` function to build independent `mk_sig (wait channel)` signals. Seven of every eight events update the active channel; the eighth targets an absent channel without the deliberate bucket collision used in the channel-head experiment. The benchmark calls `rz_step` and checks head values, updated flags and survivor counts. Existing native cases retain their callback-order checks.

```sh
taskset -c 4 python3 experiments/ready-blocks/bench.py --modes 4 4-stable \
  --output /tmp/stable-tail.json
taskset -c 4 python3 experiments/ready-blocks/bench.py --modes 4 4-stable \
  --case stable-sparse --case stable-dense --case mixed --case rewire \
  --output /tmp/stable-tail-repeat.json
```

The [full results](native-results.json) and [focused repeat](repeat-results.json) retain the compiler configuration, baseline revision, runtime header hash, timing summaries, paired samples and counters. The revision is the starting commit `4d00635`; the channel-head evidence in that commit is unchanged.

Event times in microseconds, median / nearest-rank p95 across individual measured events. Speedup is the median ratio of baseline mean event time to variant mean event time for each paired run.

| Workload | Ready blocks | Stable tail | Paired speedup |
| --- | ---: | ---: | ---: |
| Compiled sparse, 128 active, 32,768 dormant | 12.251 / 12.650 | 11.710 / 15.781 | 1.040 |
| Compiled dense, 8,192 active | 838.316 / 881.037 | 804.526 / 836.125 | 1.041 |
| Fixed, 8 active, 100,000 dormant | 0.919 / 1.010 | 0.870 / 0.980 | 1.048 |
| Clustered, 128 active | 10.750 / 11.419 | 10.260 / 11.130 | 1.053 |
| Scattered, 128 active | 27.000 / 36.731 | 25.259 / 37.661 | 1.050 |
| Dense, 8,192 active | 753.931 / 804.556 | 717.626 / 751.555 | 1.051 |
| Mixed, 4,096 active | 501.159 / 533.575 | 479.344 / 510.883 | 1.043 |
| Rewire, 1,024 active | 99.615 / 110.821 | 99.746 / 115.650 | 0.993 |
| Same-gap insertion and removal | 3.129 / 10.190 | 3.110 / 10.782 | 1.024 |
| Grow and shrink | 1.859 / 21.540 | 1.860 / 20.381 | 1.027 |

The focused repeat measured speedups of 1.037 for compiled sparse, 1.037 for compiled dense, 1.037 for mixed and 0.998 for rewire. Compiled sparse hit p95 increased from 12.671 to 15.860 microseconds in the first run and from 12.871 to 16.050 in the repeat. The paired mean improved in both runs. The cause of the p95 regression is not established. These timings do not support a general latency improvement for all applications.

## Maintenance cost

| Measured workload | Refresh checks | Skips | Baseline clock nodes | Variant clock nodes | Guard nodes |
| --- | ---: | ---: | ---: | ---: | ---: |
| Compiled sparse | 28,672 | 28,672 | 57,344 | 0 | 57,344 |
| Compiled dense | 458,752 | 458,752 | 917,504 | 0 | 917,504 |
| Mixed | 393,216 | 393,216 | 786,432 | 0 | 786,432 |
| Rewire | 196,608 | 0 | 393,216 | 393,216 | 393,216 |
| Same-gap | 5,030 | 5,030 | 13,420 | 3,360 | 10,060 |

A successful guard still visits the new clock nodes. It avoids the scratch descriptor writes and patch loop, not the clock traversal itself. Rewire pays for a failed guard and then the existing collection. Unsuccessful checks on multi-edge owners return before walking a clock. The measured cases retain identical requested index bytes, edge links, unlinks and stable-hit counts across both modes. There is no new per-signal state or allocation. For compiled dense, both variants use 636,136 requested index bytes after setup.

## Verification

All 185 normal tests passed with `opam exec -- dune runtest --force`. The existing scheduler test script exercises the generated Rizzo model, including same-event select, watch, switch and state transitions. Deterministic traces and nested step rejection passed in modes 0 through 4, `4-heads` and `4-stable`. ASan and UBSan passed three seeds of 20,000 events per configuration. The [focused native probe](stable-tail-probe.c) checks both directions of watch/tail role changes, stable and changed wait keys, multi-edge sync, source retirement during advancement, allocation failure fallback and cleanup through `rz_step`. Separate sanitized benchmark runs of both compiled cases passed in modes 0, 3, 4 and `4-stable`.

```sh
opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/ready-blocks/bench.py --modes 0 3 4 4-stable \
  --case stable-sparse --case stable-dense --quick --sanitize
```

The experiments verify native behavior, not Wasm performance or a formal refinement proof of the C implementation. No scheduler default changed.

## Later memoization boundary

The thesis's next subsection describes caching Later applications per time step. That optimization would need different correctness conditions. A compiled counterexample uses one shared Later application for two owners:

```rizzo
fun memo_model c =
    let shared = (fun _ -> random_int 1000000 :: never) |> wait c in
    (0 :: shared, 0 :: shared)
```

In a native probe, both owners had the identical Later object before the event. With `rz_random_state = 1`, one `rz_step` on `c` produced heads 269761 and 853505 in both scan and ready-block modes. Memoizing the application result by object and epoch would instead give both owners the first head. The existing compiler effectful annotation tracking in `src/lib/effectful.ml` does not prove purity of arbitrary Later applications. Even without random values, signal allocation and same-event head observations need separate analysis. Unrestricted memoization is therefore not a semantics-preserving alternative. The stable-tail guard does not cache application results.

## Follow-up

The [performance follow-up](../stable-tail-council/README.md) measures deferred ready-block registration and one-pass singleton refresh independently and together. It retains raw event timings, repeats the sparse tail measurements, verifies the compiled effectful Later counterexample and equality, and compares native and Wasm/browser behavior.

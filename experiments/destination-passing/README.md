# Destination passing for intermediate signals

Thesis §6.4 proposes removing intermediate signals created by advancement. The relevant allocation is not necessarily the first or only signal constructed by a Later application. Its identity must be established by the return path, and the resulting head and tail must not be published before the existing advancement point.

The [Astra/Sol Council review](council-review.md) records the subsequent eligibility restriction, native and Wasm verification, and the [open refinement obligations](refinement-obligations.md). The original timing results below remain the measurements at `9ca71aa`. Their `git_head` identifies the starting revision before that commit; the generated C and runtime hashes identify the measured sources.

## Baseline observation

Before implementation, a single compiled `0 :: mk_sig (wait channel)` signal executed one input event in ready-block mode with `__RZ_DEBUG_MALLOC`. The runtime recorded five requests: two 32-byte partial applications, a 24-byte delay, a 40-byte LaterApp, and an 88-byte signal. The last allocation was freed before `rz_step` returned. The signal head was 17 and its updated flag was set. This identifies one 88-byte allocation/free pair and the copy of two owned fields as potential work to remove. It does not predict the fraction of allocations saved by other combinators.

The compiled `src/test/scheduler_model.rizz` mixed model's first X event requested 87 allocations and 3,688 bytes, including 13 signal allocations of 88 bytes. All 13 addresses were freed during the event. Allocation logs alone cannot distinguish which of these signals was the actual result of the outer advance; the return-site profile below makes that distinction.

Generated `mk_sig` continuations have a direct return of a signal constructor, reached through an all-owned wrapper that decrements the borrowed input after the call. `map` and `scan` can end in `rz_reuse_signal`; their reset paths often return null because the new tail still refers to the old source. `map2` and `merge_events` have direct signal constructors in their return paths. A switch can instead return an existing signal. Therefore a runtime guess based on allocation order, the result tag or uniqueness alone is insufficient.

The [baseline profile](baseline.json) was obtained before modifying the compiler or runtime, at `2d910dd`. It compiles six workloads through `rizzoc` and executes them through `rz_step`. The profiler instruments temporary copies of the runtime headers and the emitted C. It identifies the result allocation by an advance generation recorded in allocator metadata, which distinguishes fresh allocations and reused allocations even when an address is recycled. It records the immediate free at the allocator call. The uninstrumented binary agrees on per-event heads, updated flags and heap sizes. The baseline also passed [ASan and UBSan verification](sanitizer-verification.json).

Mode 4 event counts before the prototype:

| Workload | Allocation requests | Fresh returned signals freed immediately | Final constructor | Final reuse with null token |
| --- | ---: | ---: | ---: | ---: |
| Sparse `mk_sig` | 17,920 | 3,584 | 3,584 | 0 |
| Dense `mk_sig` | 573,440 | 114,688 | 114,688 | 0 |
| Sparse `map` | 39,424 | 7,168 | 3,584 | 3,584 |
| Dense `map` | 1,261,569 | 229,376 | 114,688 | 114,688 |
| Mixed | 233,728 | 35,072 | 22,272 | 12,800 |
| List-heavy | 1,404,928 | 114,688 | 28,672 | 86,016 |

The mixed workload creates another 256 fresh signals which are not immediate results of advancement. The list-heavy workload spends most allocation work on ordinary constructors, so destination passing can only remove a small portion of total requests. The profile established enough opportunities to justify an opt-in prototype without assuming all signal creation is redundant.

## Design and ownership

`RZ_HEAP_DESTINATION=1` enables the experiment. The C backend analyzes the final RC IR after automatic reference counting. A terminal `RCtor Signal` or `RReuse Signal` is eligible if its bound result is returned unchanged, possibly after decrements on other variables. A fixed-point analysis also identifies direct calls whose result is returned unchanged and whose callee has an eligible path. This includes the all-owned wrappers and `map2` branches. Following Council review, the compiler excludes cyclic components of the immediate direct-call graph to avoid recursive destination forwarding. It excludes variable applications, nested value calls, global initializer expressions, and returns of existing signals. The compiler emits the existing expressions in the disabled C preprocessor branch.

The runtime passes a private stack result slot only to the final, fully saturated application of the outer LaterApp during advancement. Delayed function evaluation, recursive advancement of its argument, partial application and sync operand evaluation use their original paths. A synchronous call can expose the slot to its exact function pointer once. The eligible generated function claims it at entry before executing any nested call; only marked terminal direct calls can forward it. The existing runtime is single-threaded and rejects nested heap updates.

An eligible final constructor with a slot takes ownership of its head and tail and produces a private null-pointer return marker. A final reuse does this only when the earlier reset returned null. The non-null token still follows the existing reuse path. The marker is not a language value; the only return paths that can carry it do not inspect or decrement the result. Wrapper decrements still run in the original order. The old signal is updated only after the final call and its cleanup finish, at the existing publication point. The staged values transfer ownership directly to its fields. The implementation skips the temporary signal allocation, insertion, removal and result decrement, plus the corresponding increment/decrement pairs for its pointer-valued head and tail.

A call that does not fill the slot returns an ordinary boxed signal and follows the original copy-and-release path. There is no change to signal or closure layout, structural equality, the order of persistent signals, or the clock and candidate logic. The usual source retirement, index refresh, notification, and deferred survivor registration still run. The explicit result provenance is essential: a nested call can allocate a persistent signal, and a switch can return a shared signal which must not be overwritten or merged. This experiment does not eliminate those allocations or change the meaning of shared results.

## Measured allocation and ownership changes

The same compiled models ran with scan (mode 0) and ready blocks (mode 4), with destination passing disabled and enabled separately. Channel heads and stable-tail specialization were disabled in both comparisons. The new disabled builds matched every measured event counter in the preserved baseline. All 24 workload/mode combinations agreed on output digests, updated flags and survivor counts. Teardown allocation balances were zero.

The rows below use mode 4. Pointer RC operations count actual non-null pointer increments and decrements, rather than calls on integer boxes. Bytes count cumulative requested allocation sizes during the event phase, not peak live memory or RSS.

| Workload | Signal allocations, baseline / destination | All allocation requests, baseline / destination | Pointer RC operations, baseline / destination |
| --- | ---: | ---: | ---: |
| Sparse `mk_sig` | 3,584 / 0 | 17,920 / 14,336 | 68,096 / 57,344 |
| Dense `mk_sig` | 114,688 / 0 | 573,440 / 458,752 | 2,179,072 / 1,835,008 |
| Sparse `map` | 7,168 / 0 | 39,424 / 32,256 | 154,112 / 132,608 |
| Dense `map` | 229,376 / 0 | 1,261,569 / 1,032,192 | 4,931,584 / 4,243,456 |
| Mixed | 35,328 / 512 | 233,728 / 198,912 | 1,052,160 / 941,056 |
| List-heavy | 114,688 / 0 | 1,404,928 / 1,290,240 | 5,533,696 / 5,074,944 |

For each staged result the runtime avoids one result pointer decrement and one increment/decrement pair per pointer-valued payload field. The dense `map` run saved 229,376 signal requests and 688,128 pointer RC operations. Its cumulative allocation requests fell from 52,298,056 to 32,112,640 bytes, including one avoided index allocation. In list-heavy, total requested bytes fell from 52,985,856 to 42,893,312 despite the remaining list allocations. Scan mode shows the same signal and RC reductions.

The mixed case stages 34,816 of its 35,072 advances. It leaves 256 fresh result signals boxed because the switch continuation returns a projection of a result already computed during recursive argument advancement. Another 256 allocations are not outer advance results. The compiler does not attempt to propagate a destination through these paths. This distinguishes measured opportunities from actual safe coverage.

## Timing and decision

Retain the implementation as an opt-in mode. In two independent 24-rotation runs it reduced ready-block mean event time by about 8% to 22% across six compiled workloads. Scan mode is nearly unchanged for sparse updates, where scanning dominates, and improves by about 5% to 8% in dense `mk_sig`, dense `map` and mixed updates in the repeat run. The optimization does not address the scan scheduler's work on dormant signals. The dense ready-block scheduler remains slower than scan in these workloads.

Measured December 2, 2026, on an AMD Ryzen 5 8600G, GCC 14.2.0, `-O3 -std=c11`. Each benchmark process used logical CPU 4. The timing binary uses no instrumentation. The benchmark measures `rz_step` only and computes the mean across each run's events. Values below are median / nearest-rank p95 of those 24 run means, in microseconds, not quantiles of individual event latency. Output checks run outside the timed region. All repetitions use the same workload and rotate mode order.

| Workload | Scan | Scan + destination | Ready blocks | Ready blocks + destination |
| --- | ---: | ---: | ---: | ---: |
| Sparse `mk_sig` | 19.027 / 21.017 | 19.163 / 19.675 | 3.101 / 3.405 | 2.446 / 2.718 |
| Dense `mk_sig` | 55.278 / 57.526 | 52.277 / 54.762 | 90.742 / 97.355 | 71.978 / 77.652 |
| Sparse `map` | 37.206 / 38.574 | 36.915 / 37.904 | 6.748 / 7.262 | 5.344 / 5.721 |
| Dense `map` | 118.426 / 124.710 | 109.806 / 114.246 | 196.056 / 204.942 | 158.753 / 180.982 |
| Mixed | 58.038 / 60.195 | 53.804 / 57.189 | 83.732 / 86.604 | 72.998 / 77.861 |
| List-heavy | 152.002 / 160.683 | 146.160 / 158.446 | 197.096 / 205.006 | 180.410 / 189.288 |

Median paired reduction in mean event time, first run / repeat:

| Workload | Scan | Ready blocks |
| --- | ---: | ---: |
| Sparse `mk_sig` | -0.63% / -0.44% | 22.00% / 20.91% |
| Dense `mk_sig` | 4.34% / 4.77% | 20.78% / 21.12% |
| Sparse `map` | 0.33% / 0.70% | 19.40% / 20.21% |
| Dense `map` | 7.45% / 7.58% | 18.84% / 18.85% |
| Mixed | 7.02% / 8.09% | 12.85% / 12.30% |
| List-heavy | 0.87% / 3.76% | 8.33% / 8.73% |

Sparse cases have 32 active and 4,064 dormant models. Dense `mk_sig` and `map` have 1,024 active models. `map` builds two signals per model. The mixed case uses 128 instances of the existing scheduler-model fixture and 68 inputs that exercise select, watch, switch and accumulation. The list-heavy case builds four signals in each of 256 models and maps and folds eight-element lists. Non-mixed cases replay 128 events, seven hits per absent-channel event.

The [initial timing samples](initial-timing.json) and [repeat results](native-results.json) retain the paired samples, baseline revision, compilation flags and runtime hashes. The repeat also records the profiler source hashes, actual allocation and RC counters, generated return sites and digests. It was generated with:

```sh
python3 experiments/destination-passing/profile.py --timing-repetitions 24 \
  --cpu 4 --output /tmp/destination-results.json
```

For an ordinary program compiled using `rizzoc`, recompile its generated C with `-DRZ_HEAP_DESTINATION=1`. The normal compiler/runtime behavior remains the default when the flag is absent. No other scheduler experiment is required.

## Verification and scope

All 185 normal tests passed after the compiler and runtime changes. A separate full run of the same suite passed with a temporary GCC wrapper that added `-DRZ_HEAP_DESTINATION=1` to native compilation. The scheduler differential suite passed deterministic inputs and nested-step rejection in nine configurations, including scan and ready blocks with destination passing. ASan and UBSan passed three seeds of 20,000 inputs per configuration. The [compiled regression model](destination-test.rizz) and its [native driver](destination-test.c) check nested signal allocations and nested LaterApp arguments, successful and failed reset-token paths, list and string ownership, structural signal equality, existing-signal returns, updated flags, and empty heaps. They verify positive destination hits and expected fallbacks in both optimized schedulers as well as baseline behavior. The runtime's signal and closure representations are unchanged. The [sanitized workload matrix](variant-sanitizer-verification.json) passed all 24 cases and modes with identical event counters and digests to the nonsanitized run.

```sh
opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/destination-passing/profile.py --sanitize --cpu 4 \
  --output /tmp/destination-sanitize.json
```

This experiment measures native compilation, not Wasm performance or a formal refinement proof. Removed temporary signal allocations can change diagnostic allocation counts and debug indices. It does not promise equivalence of out-of-memory behavior.

The evidence supports pursuing §6.4 without switching to §6.5. Unrestricted switch indirection would need a separate semantic justification: a compiled example with an effectful mapped signal and another signal switched to it executes the effect twice per subsequent event under the current copy semantics. Following an indirection instead would execute it once. The destination implementation preserves both owners and their independent continuations.

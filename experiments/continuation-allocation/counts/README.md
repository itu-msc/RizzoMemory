# Exact allocation and RC differential

The compiler and runtime built for this experiment emit two eligible one-capture PAP thunks in the workbook. The same emitted C was built with `RZ_HEAP_DELAY_FUSION=0` and `=1`, with scan, ready4, delta, and ready4 without destination passing. All 80 off/on native and Wasm case pairs at 128 and 1,280 rows passed independent full-workbook verification, reset, and retirement. The pinned compiler and runtime were also rebuilt and replayed in all three destination modes. Their event counters and allocation sites agree with current off in every case. The six historical dense, sparse and switch scan/ready4 measurements agree with the pinned replay, except for the cumulative peak requested memory counter, which depends on replay order and is not an event count.

The 1,280-row savings below hold in all four profiles and both targets. The two eliminated PAPs request 32 bytes each on both targets.

| Replay | Map hits | Input hits | Unfused root advances | Requests and PAPs saved | Requested bytes saved | RC mutations saved |
|---|---:|---:|---:|---:|---:|---:|
| Dense | 16,640 | 13 | 0 | 16,653 | 532,896 | 49,959 |
| Sparse | 112 | 56 | 112 | 168 | 5,376 | 504 |
| Switch | 64 | 64 | 96 | 128 | 4,096 | 384 |
| Churn | 84 | 32 | 64 | 116 | 3,712 | 348 |
| Diamond | 128 | 64 | 128 | 192 | 6,144 | 576 |

Ready4 with destination passing has 83,252 to 66,599 dense requests, 2,530,944 to 1,998,048 requested bytes, 33,306 to 16,653 PAPs, and 316,368 to 266,409 actual RC mutations. For every successful fusion, the probe observes a managed pointer capture, one fewer pointer increment and two fewer pointer decrements. The two allocation sites are generated C lines 356 and 379 (`rizz_thunk_69` and `rizz_thunk_71`). The runtime hook records the actual recognized target, `rizz_map` or `rizz_lifted_fun73_ALL_OWNED202`. No other allocation site changes. Destination hits, scheduler counters, formula calls, effective actions, output hashes, and retirement agree between off and on. Unfused advances remain on the original path, and the allocations at their sites are unchanged.

The native event totals may differ from Wasm because native uses fresh processes and target-specific scheduler allocation sizes. The savings and all per-target hit counts agree. No elapsed-time measurements were made.

## Reproduce

Use the exact compiler executable and Emscripten 4.0.10, not a shared Dune build. The script copies the pinned workbook/stdlib and current runtime to scratch, checks the workbook and stdlib against current sources, emits C once per compiler, then compiles each profiler mode separately. The profiler's capture checks read live objects at the successful hook, before ownership changes. Native fixtures come from the independent JS workbook oracle. The Wasm replay also verifies visible state and subscription notifications after each batch and reset. Setup, reset, and retirement are outside the counted event interval.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch="$(mktemp -d /tmp/rizzo-delay-fusion-counts.XXXXXX)/archive"
bash experiments/continuation-allocation/counts/run.sh "$scratch" \
  "$PWD/_build/default/src/bin/main.exe" \
  /tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe
```

Compiler SHA-256: `5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`.
Current generated C SHA-256: `3635b034f16d38f11e69a918c4d33e7715e48511e568aa0142de7645af0c25e9`.
Pinned generated C SHA-256: `3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8`.

[differential.json](differential.json) contains exact off/on counts, hit counts, allocation sites and bytes, verification results, input hashes, fixture hashes, built artifact hashes, and hashes of the raw records. The raw native and Wasm records and the compiled profiling artifacts are in `/tmp/rizzo-delay-fusion-counts.Hn1sPu/archive`. These artifacts contain instrumentation and are not timing binaries.

The [raw count archive](raw-counts.tar.gz) retains the exact native and
Wasm count JSON and profiler metadata for all eleven configurations.
The [member hashes](raw-counts.sha256) verify those records without
depending on the scratch directory. Compiled profiler binaries remain
in scratch and are described by the recorded build manifests.

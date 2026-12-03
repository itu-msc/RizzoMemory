# Independent compiled reactive controls

This experiment compares the four lean profiles on existing generated Rizzo workloads. It uses compiler `07cd28629c216d8244e5d52abdb98ba15a521766` from the publication archive, executable SHA-256 `2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`. The compiler and runtime sources are unchanged. Every profile uses hybrid reuse, Perceus off, list both, typed backend off, destination 1, deferral 1, stable tail 2 and channel heads 0. The dense profiles use scalar int, Delay fusion 1 and tail replacement 1. The base profiles use scalar off, fusion 0 and tail replacement 0.

The force-included existing `ho-auto.h` selects HO 0 for scan scheduler 0 and HO 1 for ready scheduler 4. These auto pairs measure the profile policy, not necessarily scheduler-only cost. The explicit `scan-base-ho1`, `scan-dense-ho1`, and `ready-base-ho0` controls isolate HO on the managed list and mixed cases. The manifest records the actual policy and flags. The consolidated application and scheduler models have no HO adapter metadata. The prepare phase checks that their preprocessed production C is identical with the opposite HO flag, after normalizing only the host configuration printout. The combined managed HO translation unit has adapter metadata even when running its stock map/scan workload. Its zero forwarding counts show the selected workload does not use this path, not that the preprocessed C is identical.

## Workloads

- List-heavy and web FRP use the exact historical consolidated source concatenation and its independent host oracles. The list-heavy case uses `heavy 256 0 128`; web FRP uses `web-frp 1 0 512`.
- Managed list and stock map/scan use `experiments/destination-higher-order/model.rizz` and its existing per-event host oracle. Eight active models and 512 events test small dense graphs. 256 active plus 768 idle models and 128 events test quarter density at larger scale. The mixed workload alternates exact and adjusting adapters across 128 active and 128 idle roots for 256 events.
- Churn uses the existing `src/test/scheduler_native.c` oracle and compiled scheduler model. Seed 17, 2,048 steps, 12 independent models. The run also includes the existing per-input, lifecycle, dense, reordered-wait, constructor reuse, shared effectful Later and equality checks. The complete trace includes values, updated flags and left/right PRNG effect order. The timing total covers only the host's calls to `rz_step`, including the short fixed controls; it excludes printing, oracle checks and model creation/disposal outside a reaction.

Production means GCC or Emscripten O3 without allocation or scheduler statistics. A separate counted build uses the existing candidate profiler and `RZ_HEAP_STATS` with one extra counter for a successful fill at the actual HO forwarding branch. The profiler counts runtime requested allocation bytes, peak live requested storage, allocation/reallocation calls, and live/reserved index bytes. It excludes host oracle allocation, C stack, allocator overhead, instrumentation metadata and unused Wasm pages. The native sanitizer uses unmodified runtime and generated source with ASan, UBSan, leak detection and scheduler statistics. The Wasm target runs under Node; it does not measure browser latency.

The verification phase disables the clock in every host, checks every independent oracle, requires exact cross-profile/target native and Node digests or trace hashes, and checks balanced requested allocations after teardown. Raw stdout is retained, with every event digest or full ordered scheduler trace where supplied by the existing host. The existing consolidated host retains its cumulative digest rather than per-event digests. The native sanitizer and counted builds check index edges before resetting the runtime. Generated code, counted runtime, diagnostic host copies, exact commands, source and tool hashes, production/count/sanitizer binary hashes and native/Wasm file sizes are retained in the manifest and source archive.

## Reproduction

Run from repository root. The existing pinned archive and Emscripten installation must be available.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
export EM_CACHE=/tmp/rizzo-publication-native.Nkqt9s/emscripten-cache
d=experiments/default-profile-research/reactive
work=$(mktemp -d /tmp/rizzo-reactive.XXXXXX)
rmdir "$work"
evidence=$(mktemp -d /tmp/rizzo-reactive-evidence.XXXXXX)
python3 "$d/run.py" prepare --work "$work" --evidence "$evidence"
python3 "$d/run.py" verify --work "$work" --evidence "$evidence"
```

The original scratch directory is recorded in `work-path.txt`. Only the parent should run the timing phase, after all heavy build and verification processes have stopped. The timing wrapper reuses the verified production binaries, verifies their bytes and oracle against the retained verification result, pins the native process or Node process to the specified CPU and runs adjacent forward/reverse pairs serially. It never compiles.

```sh
# Reuse the fresh work and evidence paths from the preceding block.
out=$(mktemp -d /tmp/rizzo-reactive-timing.XXXXXX)
python3 "$d/run.py" timing --work "$work" --evidence "$evidence" --cpu 4 --pairs 12 --output "$out/reactive.json"

# Or replay the retained original prepared scratch, with fresh output:
d=experiments/default-profile-research/reactive
work=$(cat "$d/work-path.txt")
out=$(mktemp -d /tmp/rizzo-reactive-timing.XXXXXX)
python3 "$d/run.py" timing --work "$work" --evidence "$d" --cpu 4 --pairs 12 --output "$out/reactive.json"
```

## Verification result

All 205 runs passed: 82 plain, 82 counted and 41 native sanitizer runs. The 82 counted rows have exact expected HO fills, zero live requested bytes at teardown, and balanced allocation counts. All eight preprocessor controls passed. No elapsed samples were collected in preparation or verification.

`summary.json` contains the event-region malloc/realloc counts, requested bytes, peak requested storage, index peaks, direct and HO destination hits and production file sizes. The churn counts cover its complete native-style oracle suite, including setup and all cleanup; the other counts subtract setup. Compiler-generated scalar int C differs from scalar off for the consolidated source, but the managed HO and scheduler generated sources are byte-identical across scalar settings. Their dense profiles can still activate runtime Delay fusion. Module sizes refer to the full compiled translation unit for each of the three source groups, not to a separately stripped workload.

For the native base profiles, auto removes 4,096, 32,768 and 16,384 allocations for the list-small, list-quarter and mixed-half cases respectively. The same reductions occur with scan forced HO 1, and disappear with ready forced HO 0. This identifies those allocations as HO policy effects rather than scheduler indexing effects. The native list-heavy event count is 1,060,864 malloc calls for either base scheduler and 946,176 for either dense scheduler. The native web FRP counts are 9,184 and 8,160 respectively. The ready index peak is 67,352 bytes for list-heavy and 840 bytes for web FRP.

The measured preparation and timing runner source snapshots remain in results/. The current replay entry point requires explicit evidence for prepare/verify, refuses existing result JSON and partial raw verification evidence, and writes the source tar through gzip. To retry an interrupted verification, copy its prepared manifest into a fresh evidence directory and keep the interrupted directory unchanged. The time command defaults to twelve pairs. The old prepared evidence and measured bytes are unchanged.

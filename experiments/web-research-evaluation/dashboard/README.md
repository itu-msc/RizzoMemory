# Dashboard engine comparison

This is the existing compiled dashboard engine workload, not a browser dashboard application. Both revisions execute the same Rizzo source and use the same independent C oracle.

## Workload and verification

- [Dashboard model](../../combined-frame/dashboard.rizz), lines 3 to 19: each panel has two input signals, a dynamic selector, an immutable history of at most eight selected values, a doubled history and a score equal to the history sum plus a shared global adjustment.
- [Spreadsheet source selector](../../../web/spreadsheet.rizz), lines 19 to 28: retains both roots but synchronizes only the selected input tail and switch channel. On switch, it subscribes to the new tail and uses its current value.
- [Dashboard host](../../combined-frame/app-driver.c), lines 53 to 132: maintains independent C integers, selector state and fixed-length arrays. After every event it checks all input, selected, history, scaled and score outputs, including update flags, list order and length. It checks the global signal and releases all roots after the replay. The common driver mixes the checked values and update flags into a digest.
- [Consolidated fixture](../../consolidated/bench.py), lines 25 to 30 and 47 to 66: compiles the same application source concatenation for every revision and selects the parameters below.

Both cases have 256 panels and 256 events. Sparse distributes panels across 32 groups of eight, while dense shares one group among all 256 panels. Each trace has 64 active-input updates, 64 inactive-input updates, 64 source switches, 32 global adjustments and 32 events on an unused channel. Every sparse panel finishes with five history entries. Every dense panel reaches the eight-entry cap, so dense also checks truncation.

Published scan uses compiler defaults at `c299016` and scheduler 0, the default in that revision. Published ready uses the same compiler with scheduler 4. Candidate lean-ready uses `966f97f`, equivalent to `7f8980f` for `src` and `web`, with hybrid reuse, Perceus off, list both and typed backend off. Its runtime has scheduler 4, destination passing 1, deferral 1, stable tail 2, channel heads 0 and conditional HO enabled. In the prior study this exact variant is named `candidate-off`; `candidate-ready` is a different configuration without deferral and singleton refresh.

Fresh counted and plain O3 replay passed for all 12 target, workload and configuration combinations. Every non-timing field matches the archived [research candidate results](../../research-candidate/results/) exactly. Both digests match across all variants and targets: sparse `988c17af138af005`, dense `16659bbf4ae12e79`. Each host has 1,537 live signals after setup and after the final event, then zero at teardown. All counted runs finish with zero live requested bytes, balanced allocation/free requests and balanced PAP allocations/frees.

## Resource results

Requested bytes are event-region malloc requests. Event-region reallocations are zero in all rows. Peak is live requested bytes across setup and events. The [profiler](../../research-candidate/metrics.h) excludes allocator overhead, instrumentation metadata, host oracle memory, stack and unused Wasm pages. RC mutations count actual pointer increments, decrements and transfer-drop parent zero writes, including directly generated fused operations.

| Target | Case | Variant | Allocation requests | Requested bytes | Peak bytes | RC mutations |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| Native | Sparse | Published scan | 158,240 | 5,868,288 | 571,960 | 739,296 |
| Native | Sparse | Published ready | 158,752 | 5,892,864 | 707,688 | 739,296 |
| Native | Sparse | Lean-ready | 114,304 | 3,723,264 | 707,600 | 576,256 |
| Native | Dense | Published scan | 2,192,800 | 76,585,728 | 633,400 | 10,688,096 |
| Native | Dense | Published ready | 2,209,184 | 77,372,160 | 769,128 | 10,688,096 |
| Native | Dense | Lean-ready | 1,683,584 | 50,917,376 | 769,088 | 7,308,544 |
| Node/Wasm | Sparse | Published scan | 158,240 | 5,868,288 | 571,824 | 739,296 |
| Node/Wasm | Sparse | Published ready | 158,752 | 5,884,672 | 656,336 | 739,296 |
| Node/Wasm | Sparse | Lean-ready | 114,304 | 3,715,072 | 656,248 | 576,256 |
| Node/Wasm | Dense | Published scan | 2,192,800 | 76,585,728 | 633,264 | 10,688,096 |
| Node/Wasm | Dense | Published ready | 2,209,184 | 77,110,016 | 717,776 | 10,688,096 |
| Node/Wasm | Dense | Lean-ready | 1,683,584 | 50,655,232 | 717,736 | 7,308,544 |

Against published scan, lean-ready reduces event requested bytes by about 37% sparse and 34% dense, and RC mutations by about 22% sparse and 32% dense. Peak requested memory increases by 24% sparse and 21% dense natively, or 15% sparse and 13% dense in Wasm. Published ready has almost the same peak as lean-ready on each target and case.

Raw count and teardown evidence: [native](native-counts.json) and [Node/Wasm](wasm-counts.json). The replay records each binary hash and links the full archived preparation manifest by hash. See [native manifest](../../research-candidate/results/native-manifest.json), [Wasm manifest](../../research-candidate/results/wasm-manifest.json) and [pinned archive build](../../research-candidate/build-reference.json).

## Browser boundary

The four Vite inputs in [web/vite.config.js](../../../web/vite.config.js) are counter/list, nested, todo and spreadsheet. There is no dashboard route or dashboard Wasm host among them. The spreadsheet shares the selector function but does not instantiate or check the dashboard's bounded history and scaled lists. The current combined dashboard host compiles with Emscripten's Node-only environment and has a C entry point, not a browser-facing ABI. Running its actual engine in a browser would require a new browser-compatible build and runner. Reusing the spreadsheet route would measure a different workload. No browser result or JavaScript/React dashboard comparison is claimed.

## Reproduction and timing

The isolated prior build is available at `/tmp/rizzo-candidate-app.QFofTK` with the pinned compilers at `/tmp/rizzo-research-candidate-build.RfXRJI`. It has counted and plain native and Wasm binaries for these exact configurations. The [reference runner](../../research-candidate/runner.py) records all source, runtime and generated code hashes and compiler flags. If the temporary binaries no longer exist, follow the [reference build procedure](../../research-candidate/applications.md#reproduction), then prepare only the relevant variants and cases:

```sh
r=experiments/research-candidate/runner.py
pins=/tmp/rizzo-research-candidate-build.RfXRJI
work=$(mktemp -d)
for target in native wasm; do
    args=()
    if [ "$target" = wasm ]; then args+=(--wasm); fi
    python3 "$r" prepare --archives "$pins" --work "$work/$target" \
        --output "$work/$target/manifest.json" "${args[@]}" \
        --variant published-scan --variant published-ready --variant candidate-off \
        --case dashboard-sparse --case dashboard-dense
done
```

For the original prepared binaries, set `work=/tmp/rizzo-candidate-app.QFofTK`. The replay script requires a fresh output file. Count mode strips the incidental plain host clock fields and compares all retained fields to the reference rows.

```sh
d=experiments/web-research-evaluation/dashboard
for target in native wasm; do
    python3 "$d/replay.py" count --work "$work/$target" --output "$work/$target-counts.json"
done
# Only during the coordinated quiet timing window, with no concurrent builds or tests.
for target in native wasm; do
    python3 "$d/replay.py" timing --work "$work/$target" \
        --counts "$work/$target-counts.json" --output "$work/$target-timing.json.gz" \
        --cpu 4 --pairs 12
done
```

Timing mode uses uninstrumented O3 binaries, fresh processes pinned to CPU 4, and 12 adjacent AB/BA pairs per comparison. It checks the complete non-timing oracle output and hashes on each trial. Engine time is the sum of 256 individual `rz_step` intervals and excludes initialization, oracle checks and teardown. The process-wall interval separately includes process launch, Wasm startup, model initialization, oracle checks, output serialization and teardown. It is not a measure of pure startup, nor browser latency. The existing host does not expose an independent setup/startup clock.

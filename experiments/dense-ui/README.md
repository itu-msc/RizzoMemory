# Dense UI updates in Rizzo

This experiment measures the native Rizzo update loop with two UI-shaped workloads. One input reaches many signal leaves in the fanout graph. In the churn graph, a command replaces every leaf's active subscription. The leaves expose integer state that a host could render.

## Run

Run from the repository root on Linux with the usual Rizzo compiler dependencies, Node.js and GCC.

```sh
node experiments/dense-ui/run.mjs
node experiments/dense-ui/run.mjs --widths 1,32 --iterations 20 --repeats 0
```

The runner uses `npm run exec` to compile the Rizzo source and smoke-runs the emitted executable. It then builds the C driver with that generated source and the repository runtime. The generated main initializes the runtime. The driver calls Rizzo functions to build each graph and dispatches boxed integer inputs through `rz_step`. Builds and graph setup occur outside the timed interval. The runner removes its temporary files on exit.

The defaults are widths 32, 256 and 1024, 2,000 iterations per sample, seven timing samples, and GCC `-O2`. Use `--c-opt 0` to measure without C optimization, as in the default `rizzoc` invocation. Use `--repeats 0` for correctness checks alone. The empty control uses at least 100,000 steps to accumulate enough time to measure. Redirect standard output to save the CSV. Standard error shows the timing median and range.

Use `--profile` to print allocation stacks from the checked steps to standard error. It defaults to widths 1 and 32 and 20 iterations. This uses glibc's `backtrace` and GNU `addr2line` in a separate build with inlining, sibling call optimization, and code merging disabled. The runner checks that the stack counts sum to the allocation column and skips timing. The CSV format is the same in both runs.

Use `--fixed-fanout` to keep one synchronizer per leaf across steps in the dense and idle graphs. The default still uses `merge_events`. Both versions construct the two shared sources before the leaves and use the same event callback and checks. Empty and churn use the same workload with either flag.

## Workloads

| Scenario | Inputs per iteration | Expected observations |
| --- | --- | --- |
| Empty | One event on an unobserved channel | Zero live signals and zero leaf updates. |
| Idle | One event on an unobserved channel, with the dense graph alive | All leaf values stay at their initial indices. No leaf updates. |
| Dense | One event with payload `p` on a channel shared by two sources | Both sources tick. Each leaf checks the `Both` case of `merge_events` and produces `index + 2*p`. |
| Churn | Swap to the other channel, send `p` to the old channel, then send `p` to the new channel | Each leaf produces `index - 1` on the swap, stays unchanged for the old channel, then produces `index + p` on the new channel. |

Width is the number of observable leaves. The payload `p` starts at 1 and increases by one each iteration. A step is one input event. Dense updates two dependencies and all their leaves within one step. Churn takes three steps per iteration. Each churn leaf keeps the same synchronizer until its subscription changes on a swap. [Rizzo source](workloads.rizz), [C driver](driver.c).

## Read the measurements

- Check rows verify every leaf's head and update flag after every step. They report the initial and maximum boundary signal counts, the count after releasing the roots, and the number of runtime allocator calls and frees during the steps. Boundary counts sample the heap between inputs. They exclude transient signals constructed and freed within a step. Allocator counts include runtime object types beyond signals and count calls, independent of allocator caching.
- Timing rows come from fresh processes without the counters or the per-step checks. Each row is wall time for a batch of steps. Divide `elapsed_ns` by `steps` for the mean per step in that batch. The runner interleaves workloads and reports the median and range of those means. Repeat 0 identifies a check row.
- The empty control measures the loop and the empty runtime dispatch. The idle control measures dispatch against the same graph as dense and shows how much the live-heap scan costs when nothing ticks. The difference between idle and dense includes continuation execution, allocation, reference counting, and signal updates.
- The driver registers no outputs. Runtime output dispatch sees empty registries. The experiment excludes event-loop polling, host-side rendering, output serialization and presentation. Batch averages also leave individual step latency unmeasured.

The thesis claims that reference counting removes short-lived replacement signals before they accumulate in future heap scans. The runtime keeps the original signal node, copies in the replacement's head and tail, and decrements the replacement's reference count. Dropping the last reference to a signal unlinks it. The churn workload tests that lifetime behavior alongside useful output. [Thesis signal heap](../../pdf/sections/body/RizzoLang/rizzoheap.tex), [Runtime heap](../../src/runtime/heap.h).

## Results

The base was `6ef1314906757868574343d7e2cc7ac5dce6a007`. Measurements ran on one logical CPU in a Linux x86-64 KVM guest on an AMD Ryzen 5 8600G. The toolchain was OCaml 5.3.0, Dune 3.20.2, Menhir 20250912, GCC 14.2.0 and Node.js 24.21.0.

```sh
npm run build -- -j 2
npm test -- -j 2
taskset -c 3 node experiments/dense-ui/run.mjs > o2.csv
taskset -c 3 node experiments/dense-ui/run.mjs --c-opt 0 > o0.csv
node experiments/dense-ui/run.mjs --widths 1,32,4096 --iterations 20 --repeats 0
```

The build and all 173 tests passed. The table shows median [min, max] in microseconds per step across seven batches.

| GCC | Leaves | Idle | Dense | Churn |
| --- | ---: | ---: | ---: | ---: |
| `-O2` | 32 | 0.174 [0.170, 0.202] | 4.36 [4.33, 4.54] | 3.99 [3.84, 4.82] |
| `-O2` | 256 | 1.62 [1.61, 1.71] | 34.47 [34.18, 40.50] | 31.57 [31.22, 32.81] |
| `-O2` | 1024 | 6.54 [6.44, 6.87] | 137.38 [133.96, 144.10] | 127.33 [126.55, 130.54] |
| `-O0` | 32 | 0.938 [0.920, 0.979] | 16.22 [16.20, 16.90] | 14.57 [14.49, 15.13] |
| `-O0` | 256 | 7.56 [7.31, 7.60] | 129.17 [125.99, 130.13] | 117.41 [114.23, 123.11] |
| `-O0` | 1024 | 30.43 [29.52, 32.28] | 522.79 [518.11, 565.39] | 472.18 [466.13, 488.66] |

Empty dispatch was 2.1 ns/step at `-O2` with a 2.1 to 2.2 ns range, and 6.6 ns/step at `-O0` with a 6.5 to 6.7 ns range. At 1,024 leaves the optimized churn cycle took 382 µs at the median across batches. Each cycle includes the swap, the old input and the active input.

Both optimization levels produced identical counters. These rows cover all 2,000 iterations at width 1,024.

| Scenario | Steps | Leaf updates | Live signals at each boundary | Live signals after teardown | Allocation calls | Free calls |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Idle | 2,000 | 0 | 1,026 | 0 | 0 | 0 |
| Dense | 2,000 | 2,048,000 | 1,026 | 0 | 16,404,000 | 16,404,000 |
| Churn | 6,000 | 4,096,000 | 2,048 | 0 | 53,248,000 | 53,248,000 |

The 4,096-leaf checks also returned to zero live signals. AddressSanitizer, LeakSanitizer and UndefinedBehaviorSanitizer passed for both graphs at 32 leaves over 200 iterations. The commands below reproduce the sanitizer run.

```sh
bench_dir=$(mktemp -d)
npm run exec -- -o "$bench_dir/workloads.bin" experiments/dense-ui/workloads.rizz
gcc -std=gnu11 -O1 -g -DBENCH_COUNTS -fsanitize=address,undefined \
  -fno-omit-frame-pointer -fno-pie -no-pie -I src/runtime -I "$bench_dir" \
  experiments/dense-ui/driver.c -lm -o "$bench_dir/check"
ASAN_OPTIONS=detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1 "$bench_dir/check" check dense 32 200
ASAN_OPTIONS=detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1 "$bench_dir/check" check churn 32 200
```

## Interpretation

Reference counting kept the live signal heap fixed across two million subscription replacements at width 1,024. The old channel stopped affecting the leaves immediately, and the next active input reached all of them. The dense graph propagated a common input through both sources in the same step.

The optimized idle scan took about 5% of the dense median at width 1,024. The dense graph made eight additional allocator calls per step for every added leaf across the measured widths.

These are synthetic graphs with one native input at a time. The timings leave host rendering, realistic payloads, and individual slow steps unmeasured. Equal allocation and free counts cover the measured interval and sanitizer runs cover the workloads and sizes above.

## Allocation sites and fixed fanout

The allocation experiment starts at `56902134a077eea85a6ec314e7d0106ee85d405e`. The table gives measured calls per leaf per dense step. At width 32 over 20 steps, each call per leaf in the table corresponds to 640 allocations.

| Allocation site | `merge_events` | Fixed fanout |
| --- | ---: | ---: |
| Two tail subscriptions and their synchronizer | 3 | 0 |
| Continuation and delayed thunk closures | 2 | 2 |
| Delay and later application objects | 2 | 2 |
| Temporary signal from the continuation | 1 | 1 |
| `Both` result from advancing the synchronizer | 0 | 1 |
| Total per leaf | 8 | 6 |

Both shared sources together allocate another ten objects per dense step. Each source allocates two closures, a delay, a later application, and a temporary signal in `mk_sig`. The initial leaf thunk and the recurring leaf thunk occupy separate allocation sites in the baseline profile.

The default `merge_events` path reuses its uniquely owned synchronizer as the `Both` result. In fixed fanout, the continuation retains a reference to its synchronizer, so the runtime allocates a fresh `Both` result. The compiler reuses the result's storage when it converts the source signals to their integer heads in either case. The net reduction is two calls per leaf per step. At 32 leaves and 20 steps, the profiler recorded 5,320 and 4,040 calls respectively. [Merge implementation](../../src/stdlib/signal.rizz), [fixed fanout](workloads.rizz), [runtime advance](../../src/runtime/heap.h).

Each retained tail owns a reference to a source that the runtime updates in place. Both sources enter the heap before the leaves, and the driver checks that every dense leaf sees both updates in the same step. A leaf with changing sources would need to rebuild its subscription on replacement, as the churn workload does. The allocation counts cover calls during `rz_step` and exclude graph setup, teardown, and allocator internals.

### Matched runs

The table gives dense timing in microseconds per step as median [min, max] across 14 samples per configuration. Each sample ran 2,000 steps under GCC `-O2`.

| Leaves | `merge_events` | Fixed fanout | Median reduction |
| ---: | ---: | ---: | ---: |
| 32 | 4.31 [4.22, 4.93] | 3.35 [3.32, 3.74] | 22.3% |
| 256 | 33.93 [33.53, 35.00] | 26.24 [25.89, 26.47] | 22.7% |
| 1,024 | 135.31 [133.15, 143.45] | 103.92 [103.55, 104.39] | 23.2% |

At 1,024 leaves, idle medians were 6.61 and 6.29 µs per step. Churn medians were 125.56 and 124.90 µs per step. Both controls had overlapping sample ranges. The dense timing difference includes changes in object layout and reference counting as well as allocator traffic.

The default correctness CSV matched the starting commit byte for byte at widths 1, 32, and 4,096. Fixed fanout passed the same per-step checks at those widths. At width 1,024 over 2,000 dense steps, both versions reported 2,048,000 leaf updates, 1,026 live signals at each boundary, and zero after teardown. Calls and frees each totaled 16,404,000 for the baseline and 12,308,000 for fixed fanout.

All 173 native Dune tests passed on the starting commit and on the experiment. AddressSanitizer, LeakSanitizer, and UndefinedBehaviorSanitizer passed for dense and churn at width 32 over 200 iterations in both configurations. Fanout exercises simultaneous source updates, and churn advances a shared synchronizer. The experiment leaves one-sided updates on unique synchronizers, setup time, and individual step latency unmeasured.

### Commands

Run from the repository root. The timing runs used the same Linux x86-64 KVM guest and toolchain described above. Each run was pinned to CPU 3. The four invocations ran serially in baseline, fixed, fixed, baseline order. Each invocation ran seven timing samples per workload.

```bash
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
alloc_experiment=$(mktemp -d /tmp/rizzo-dense-alloc.XXXXXXXX)
export TMPDIR="$alloc_experiment/tmp"
export XDG_CACHE_HOME="$alloc_experiment/cache"
export npm_config_cache="$alloc_experiment/npm-cache"
export DUNE_CACHE_ROOT="$alloc_experiment/dune-cache"
export DUNE_BUILD_DIR=_build_dense_alloc
mkdir -p "$TMPDIR"

npm test -- -j 2
for mode in baseline fixed; do
  flags=()
  if [[ $mode == fixed ]]; then flags+=(--fixed-fanout); fi
  node experiments/dense-ui/run.mjs "${flags[@]}" --widths 1,32,4096 --iterations 20 --repeats 0 \
    > "$alloc_experiment/check-$mode.csv"
  node experiments/dense-ui/run.mjs "${flags[@]}" --profile --widths 1,32 --iterations 20 \
    > "$alloc_experiment/profile-$mode.csv" 2> "$alloc_experiment/profile-$mode.log"
done

for sample in baseline-1 fixed-1 fixed-2 baseline-2; do
  flags=()
  if [[ $sample == fixed-* ]]; then flags+=(--fixed-fanout); fi
  taskset -c 3 node experiments/dense-ui/run.mjs "${flags[@]}" \
    --widths 32,256,1024 --iterations 2000 --repeats 7 --c-opt 2 \
    > "$alloc_experiment/$sample.csv" 2> "$alloc_experiment/$sample.log"
done

bench_dir=$(mktemp -d)
npm run exec -- -o "$bench_dir/workloads.bin" experiments/dense-ui/workloads.rizz
"$bench_dir/workloads.bin"
for mode in baseline fixed; do
  flags=()
  if [[ $mode == fixed ]]; then flags+=(-DBENCH_FIXED_FANOUT); fi
  gcc -std=gnu11 -O1 -g -DBENCH_COUNTS "${flags[@]}" -fsanitize=address,undefined \
    -fno-omit-frame-pointer -fno-pie -no-pie -I src/runtime -I "$bench_dir" \
    experiments/dense-ui/driver.c -lm -o "$bench_dir/check-$mode"
  for scenario in dense churn; do
    ASAN_OPTIONS=detect_leaks=1 UBSAN_OPTIONS=halt_on_error=1 \
      "$bench_dir/check-$mode" check "$scenario" 32 200
  done
done
```

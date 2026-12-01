# Immediate clock delta experiment

The experiment starts at `37440a9738a6e74018bdb52b28418c2faf2806cc`. Scan remains the default. The spreadsheet Wasm build accepts `RIZZO_SCHEDULER=delta`. C hosts can select mode 3 with `-DRZ_HEAP_SCHEDULER=3`. Modes 0, 1, and 2 still select scan, ordered candidates, and adaptive.

## Runtime

The descriptor contains a wait key for a channel, a tail key for a source tick, or a watch key for a source tick with a fresh `Some` head. The collector walks both select branches and only the argument of a Later application. That projection answers the wakeup question. The runtime keeps the ordered Later expression and evaluates left, right, and both using the original advancement. A continuation can read heads through sampling. Those reads require the original heap order and add no trigger keys.

The owner list doubles as the installed descriptor. A sorted merge leaves matching keys linked. A source edge carries two role bits when the owner both tails and watches that source. An in-place mask change adds or removes only the changed roles. Edge allocation and free occur when a physical key enters or leaves the descriptor. Bucket growth can move existing edges to new hash slots without changing their membership.

The old Later remains the input to the consuming advancement. Its references keep sources live until the runtime releases them. If consumption retires a source, the runtime removes the transitioning owner's old edge before that address can be reused. Other incoming edges on retirement invalidate the index. The index borrows pointers and holds no references.

The deferred version indexes only surviving signals created while advancing the current owner. Insertion puts those signals immediately before the cursor, outside the pending suffix for this event. After releasing the result and publishing the current tick, the runtime attaches the contiguous range of survivors. The next event sees their subscriptions. The temporary result can disappear before its descriptor is extracted. The change leaves signal allocation size, heap insertion, order labels, freshness stamps, and release timing intact.

A queue allocation failure clears the pending queue and switches to scan at the remaining suffix for the event. A descriptor extraction or edge allocation failure clears the index and selects scan until heap initialization. Either path continues with the already updated prefix.

## Measurement method

The AMD Ryzen 5 8600G ran Node 24.21.0 with Emscripten 4.0.10. A single benchmark process rotated the first build across cases and samples. Each warm sample sums the transaction time of one replay. Three untimed warmup replays precede 21 measured replays. Seven cold samples use fresh Node processes. Timing covers the spreadsheet store, Wasm call, and 96-cell projection publication. The runtime counters and memory snapshots come from a separate counted pass after timing. The dense CPU profiles run separately from the benchmark.

The common host and workload ran against these runtime sources:

| Report key | Runtime |
| --- | --- |
| `base` | Original scan from `06928db6f27c8e00bdf95d7b70fa00f65bca869c` |
| `baseline` | Ordered candidates from exact `37440a9` |
| `auto` | Adaptive from exact `37440a9` |
| `scan` | Current scan |
| `delta-eager` | Normalized edge merge with eager insertion from `42096994cb8c24ccc48b4202ac1b2bc4668dca31` |
| `delta` | Normalized edge merge with deferred insertion |

The prior five workloads still use the same seeded replays. Stable dense exercises one global input through 12 effective fanout events. High rewiring alternates one shared selector, so every row changes the source role on each of 12 events. Mixed combines those operations with sparse edits, attachment churn, diamond updates, and disconnected input. The original measurements remain in the prior report. [Prior experiment](../../web/bench/spreadsheet-scheduler.md) · [Prior raw samples](../../web/bench/results/spreadsheet-schedulers.json)

## Results

The table shows warm transaction totals at 1,280 rows in milliseconds, with median and nearest-rank p95. The raw report includes the 128-row cases, cold samples, separate core and bridge times, artifact hashes, counters, and lifecycle snapshots. [Raw measurements](results/timings.json)

| Replay | Original scan | Ordered candidates | Adaptive | Current scan | Eager delta | Deferred delta |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse | 3.799 / 3.900 | 0.107 / 0.131 | 0.113 / 0.141 | 3.770 / 3.855 | 0.107 / 0.127 | 0.097 / 0.108 |
| Dense | 3.504 / 3.538 | 3.547 / 3.702 | 4.096 / 4.172 | 3.338 / 3.379 | 3.697 / 3.827 | 3.460 / 3.587 |
| Switch | 5.891 / 5.935 | 0.084 / 0.118 | 0.094 / 0.111 | 5.857 / 5.902 | 0.089 / 0.114 | 0.080 / 0.093 |
| Churn | 2.032 / 2.112 | 0.070 / 0.080 | 0.070 / 0.081 | 1.999 / 2.088 | 0.072 / 0.076 | 0.064 / 0.073 |
| Diamond | 4.212 / 4.366 | 0.108 / 0.123 | 0.112 / 0.133 | 4.147 / 4.397 | 0.114 / 0.137 | 0.105 / 0.128 |
| Stable dense | 3.230 / 3.317 | 3.317 / 3.460 | 3.835 / 3.886 | 3.099 / 3.141 | 3.426 / 3.510 | 3.215 / 3.277 |
| High rewiring | 4.684 / 4.854 | 5.868 / 6.158 | 5.874 / 6.157 | 4.669 / 4.793 | 6.196 / 6.353 | 5.830 / 6.078 |
| Mixed | 11.930 / 12.152 | 10.361 / 10.508 | 10.591 / 10.811 | 11.608 / 11.768 | 10.575 / 10.817 | 9.726 / 9.893 |

Eager delta eliminated refresh mutations for stable clocks and made both dense replays slower than ordered candidates. Deferring indexing cut descriptor extraction roughly in half and made both dense replays faster than ordered candidates. Scan still led by 0.116 ms on stable dense and by 1.161 ms on high rewiring. The deferred result led scan by 1.882 ms on mixed and 3.673 ms on sparse.

Keep scan as the default. Deferred delta is an opt-in for sparse and mixed workloads like these. Stable workloads still pay for extraction and queue placement. Rewiring still pays for real edge changes. Native and Chromium timing, large-clock performance, and results on other machines remain unmeasured.

## Cost and memory

Scan tests each linked signal. The candidate modes look at a wait bucket and the dependents of each completed tick. They deduplicate enqueues by queue position and order candidates by the linked heap labels. Queue placement costs logarithmic time per insertion or removal. Labels can require a linear relabel when insertions exhaust the gap.

The normalized collector visits the Later nodes in the immediate expression and appends one entry per trigger leaf. The first eight entries fit in the local array. The runtime sorts short arrays in place, sorts spilled arrays with `qsort`, coalesces duplicates, and merges the resulting keys against the old owner list in linear time. Spilled arrays grow by doubling and are freed after the patch. Scratch counters include those explicit heap allocations and old and new buffers while growing. They exclude the fixed local array, the recursion stack, and any allocations internal to the platform's sort implementation. There is no interning or retained descriptor cache.

| Replay at 1,280 rows | Scan visits | Delta candidate visits | Delta Later nodes | Stable / total refreshes | Ordered links / unlinks | Deferred links / unlinks |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Sparse | 537,660 | 280 | 784 | 280 / 280 | 784 / 784 | 0 / 0 |
| Dense | 116,493 | 16,653 | 33,306 | 16,653 / 16,653 | 33,306 / 33,306 | 0 / 0 |
| Switch | 860,256 | 224 | 640 | 192 / 224 | 640 / 640 | 32 / 32 |
| Churn | 286,982 | 180 | 536 | 180 / 180 | 512 / 504 | 24 / 16 |
| Diamond | 573,504 | 320 | 896 | 320 / 320 | 896 / 896 | 0 / 0 |
| Stable dense | 107,532 | 15,372 | 30,744 | 15,372 / 15,372 | 30,744 / 30,744 | 0 / 0 |
| High rewiring | 107,532 | 15,360 | 61,440 | 0 / 15,360 | 61,440 / 61,440 | 15,360 / 15,360 |
| Mixed | 716,948 | 30,924 | 102,936 | 10,444 / 30,924 | 102,928 / 102,926 | 20,488 / 20,486 |

The counted builds agreed on formula calls. Eager delta extracted 30,744 descriptors on stable dense. Deferred delta extracted 15,372. High rewiring kept the shared wait and replaced one source edge per refresh. Mixed recorded 20,480 refresh additions and removals each. Its remaining mutations came from attachment lifetimes. No workbook descriptor spilled on either size. The native spill probe used 17 distinct leaves and measured 768 peak scratch bytes on x86-64, with zero retained.

The separate Node CPU profiles repeated the 1,280-row dense trace and its reset for 1.8 seconds per build. Eager delta recorded 968 leaf samples in descriptor collection and patch entry. Deferred delta recorded 568. Queue placement stayed at about 14% of all leaf samples in each indexed build. Scan spent about 20% in `rz_ticked`. Reference counting and allocation also ranked among the largest frames. These are sampled leaf counts. They include the reset and may attribute inlined work to its caller. [Ordered profile](results/baseline.json) · [Scan profile](results/scan.json) · [Eager profile](results/delta-eager.json) · [Deferred profile](results/delta.json)

Index bytes are allocation payload sizes reported by the runtime. They exclude allocator metadata and memory that the allocator may keep after free. The same Wasm module ran all four lifecycle sizes below, with disposal after each fanout. Every disposal removed all edge allocations. Array capacities stayed at their largest size after the first large workbook. Scan recorded zero index allocations. Wasm linear capacity was 16,908,288 bytes throughout all six builds.

| Delta workbook rows | Live edge bytes after fanout | Reserved bytes after fanout | Reserved bytes after disposal |
| ---: | ---: | ---: | ---: |
| 128 | 36,896 | 4,608 | 4,608 |
| 1,280 | 368,672 | 40,960 | 40,960 |
| 128 | 36,896 | 40,960 | 40,960 |
| 1,280 | 368,672 | 40,960 | 40,960 |

The large workbook had 11,521 live edges. Total current index payload was 409,632 bytes after fanout and peaked at 413,728 bytes during queue growth. Eager delta and ordered candidates retained the same 40,960 bytes after disposal. The experiment changes index mutation traffic and keeps the same steady-state edge count.

## Verification

- The full native suite passed 173 tests per mode. The full Chromium suite passed 35 tests per mode through the production preview, in addition to the ABI smoke test and spreadsheet oracle. Every Wasm host used the selected mode in those runs.
- The native differential runner compared deterministic per-event outputs and freshness in all four modes. It also checked nested update rejection and compared three seeded 20,000-event replays under AddressSanitizer, UndefinedBehaviorSanitizer, and leak detection.
- The standalone native probe forced queue growth failure at epoch rollover, descriptor spill failure, and failure after partial edge replacement. It also checked source retirement and same-address reuse during advancement, plus successful spill and cleanup. [Probe source](runtime-probe.c)
- Each of the six benchmark builds passed 1,804 checked batches across 36 workbook lifetimes in both production and counted Wasm. The per-event digest covers the input, whether it took effect, and all cell values. In counted builds it also covers each row's updated-cell mask. The oracle checks snapshots and publication after each original batch and each individually replayed input.
- Lean 4.30.0 checked immediate descriptor equivalence, the exact edge law, publication at each semantic update, and ordered queue refinement of abstract scan against Patrick Bahr's pinned metatheory. The abstract model assumes the pending order, wake predicates, and advancement relation supplied by the implementation. A refinement proof for the C implementation remains open. [Formal evidence and reproduction](formal/README.md)

## Reproduce

Set up the opam, Node, Emscripten, and Chromium toolchain. The build helper extracts temporary archives and overlays only the common spreadsheet host and build script. [Toolchain setup](../../web/README.md#browser-lane-commands)

```bash
artifacts=$(mktemp -d)
bash experiments/clock-delta/build-workloads.sh "$artifacts" \
  base baseline auto scan delta-eager delta
node web/bench/spreadsheet-node.mjs \
  --base-dir "$artifacts/base" --baseline-dir "$artifacts/baseline" \
  --auto-dir "$artifacts/auto" --scan-dir "$artifacts/scan" \
  --delta-eager-dir "$artifacts/delta-eager" --delta-dir "$artifacts/delta" \
  --output "$artifacts/timings.json"
```

Use `--verify-only` for the event trace, counts, and lifecycle checks without timing. For a profile, build the selected variants again with `EMCC_CFLAGS=--profiling-funcs`. The profile script checks that the named and production Wasm modules match in every non-custom section after normalizing the temporary directory suffix in a generated C diagnostic.

```bash
named=$(mktemp -d)
EMCC_CFLAGS=--profiling-funcs bash experiments/clock-delta/build-workloads.sh \
  "$named" baseline scan delta-eager delta
node experiments/clock-delta/profile-dense.mjs \
  "$named/delta" "$artifacts/delta" "$artifacts/delta.cpuprofile.json"
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
```

The standalone mode 3 probe also runs with `-D__RZ_DEBUG_INFO` to cover the debug signal layout.

```bash
probe=$(mktemp -d)
gcc -g -O1 -fno-omit-frame-pointer -fno-pie -no-pie \
  -fsanitize=address,undefined -fno-sanitize-recover=all \
  -DRZ_HEAP_SCHEDULER=3 -Isrc/runtime experiments/clock-delta/runtime-probe.c \
  -lm -o "$probe/runtime-probe"
ASAN_OPTIONS=halt_on_error=1:detect_leaks=1 "$probe/runtime-probe"
```

For the full native suite, prepend a temporary `gcc` wrapper that passes `-DRZ_HEAP_SCHEDULER=$RZ_HEAP_SCHEDULER` and run `opam exec -- dune runtest --force --disable-promotion` for each mode from 0 to 3. For the full browser suite, run `RZ_HEAP_SCHEDULER=3 EMCC_CFLAGS=-DRZ_HEAP_SCHEDULER=3 PLAYWRIGHT_PORT=4196 npm --prefix web test` and repeat with the other mode numbers.

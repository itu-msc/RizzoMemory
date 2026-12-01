# Ordered spreadsheet scheduler experiment

The experiment starts at `06928db`. It changes how the C runtime finds signals to visit for one input. The Rizzo program, formula evaluation, input order, and spreadsheet transaction store are shared across builds.

## Scheduling invariant

The linked heap defines the order of the current event. The cursor divides processed signals and allocations for this event from the suffix still eligible to update. The index follows each installed tail through the argument of a Later application and both branches of a select. A wait subscribes to its channel. A tail subscribes to its source's tick. A watch subscribes to its source's fresh Some. A union can schedule its owner at most once.

At the start of the event, matching waits enter a queue ordered by the linked heap. When a signal ticks, its subscriptions are replaced and it makes pending dependents eligible according to its completed tick and head. A queue entry must be in the suffix after the current cursor. New signals enter before the cursor, so they and the replacement clocks of processed signals are eligible starting with the next event. The final tick check and the consuming advance are shared with scan.

For the first signal the scan would advance in any remaining suffix, a matching wait was seeded or a source in the processed prefix supplied a fresh tick. Therefore that signal is queued. Earlier queued signals can be checked and skipped if their final clock is false. Processing by linked heap order gives each continuation the same prefix of updated heads as scan. In particular, sampling wakes when its first source ticks, and can read the fresh second source when both clocks tick. Select still checks both old clocks at advance time. [Bahr, §§2.2 and 4.2–4.6](https://bahr.io/pubs/files/rizzo-paper.pdf), [Rizzo implementation thesis, semantics](../../pdf/sections/body/RizzoLang/semantics.tex), [Rizzo implementation thesis, heap behavior](../../pdf/sections/body/Evaluation/heap_behaviour.tex)

The installed Later owns its source references. Index entries and queued pointers carry no reference counts. Removing an owner unlinks its subscriptions and removes its queue entry before reset or release can reuse its address. Event stamps distinguish equal-valued fresh ticks from stale heads without clearing every signal. Registered console and port outputs, deferred output registration, runtime printing, and the spreadsheet trace use the same freshness predicate.

The heap update is synchronous. The runtime rejects a nested heap update while a continuation is running because both invocations would otherwise mutate the same cursor. The spreadsheet publishes after its Wasm call returns, so a subscriber can issue a later input through the existing transaction store.

## Modes

The C compiler definition `RZ_HEAP_SCHEDULER` selects scan (0), candidate (1), or adaptive (2). Scan is the default. Adaptive mode begins with the index and can switch to scan for the suffix if pending candidates exceed the larger of 64 signals and one eighth of the linked heap. Candidates already handled keep their event stamps. Discarding the rest of the queue allows scan to visit each remaining linked signal once.

A queue allocation failure also selects scan for that event. A subscription allocation failure discards the incomplete index and selects scan until heap initialization. Both cases retain the same advance and output rules.

## Cost

Scan checks every linked signal. Candidate mode checks the input's wait bucket and the reverse lists of signals that tick. Each queue insertion or removal costs logarithmic time in the number of pending signals. Signal insertion assigns an order label between its neighbors. Exhausting the gap triggers a linear relabel of the linked heap without changing queue order.

Each active clock has one edge per distinct channel or source. Tail and watch for the same source share an edge. Clocks are traversed on installation and the owner list is searched for duplicates. A clock with `L` nodes in its expanded Later tree and `E` distinct subscriptions can take `O(L × E)` to install. Each edge unlinks in constant time. The channel bucket table grows geometrically and rehashes its wait edges. The wait lookup cost depends on the number of subscriptions in the bucket, including hash collisions.

The scheduler uses the existing signal allocation size. It uses extra storage for the edges, the channel bucket array, and the candidate queue. The arrays retain their maximum capacities across workbook disposal and release at runtime heap initialization. Dense events can check a large part of the heap, perform many queue operations, and replace many subscriptions. Adaptive mode caps pending queue growth and still maintains the index for the next event.

## Node Wasm results

The AMD Ryzen 5 8600G ran the original `06928db` build and all three experiment modes in Node 24.21.0 with Emscripten 4.0.10. The table shows warm transaction totals for 1,280 rows in milliseconds, with 21 samples per trace. The raw report includes core and bridge times, seven cold samples per trace, both workbook sizes, artifact hashes, and the separate counted runs. [Raw samples](results/spreadsheet-schedulers.json)

| Trace | Original median / p95 | Scan median / p95 | Candidate median / p95 | Adaptive median / p95 |
| --- | ---: | ---: | ---: | ---: |
| Sparse | 3.814 / 3.929 | 3.780 / 3.900 | 0.151 / 0.160 | 0.143 / 0.174 |
| Dense | 3.354 / 3.416 | 3.464 / 3.485 | 3.569 / 3.849 | 4.101 / 4.208 |
| Switch | 5.992 / 6.352 | 5.971 / 6.223 | 0.088 / 0.118 | 0.094 / 0.125 |
| Churn | 2.081 / 2.166 | 2.045 / 2.144 | 0.069 / 0.082 | 0.071 / 0.078 |
| Diamond | 4.055 / 4.216 | 4.031 / 4.190 | 0.107 / 0.121 | 0.107 / 0.124 |

| Trace | Scan visits | Candidate visits | Adaptive visits | Formula calls in each build | Candidate edge links / unlinks |
| --- | ---: | ---: | ---: | ---: | ---: |
| Sparse | 537,660 | 280 | 280 | 224 | 784 / 784 |
| Dense | 116,493 | 16,653 | 116,493 | 16,640 | 33,306 / 33,306 |
| Switch | 860,256 | 224 | 224 | 160 | 640 / 640 |
| Churn | 286,982 | 180 | 180 | 172 | 512 / 504 |
| Diamond | 573,504 | 320 | 320 | 256 | 896 / 896 |

Candidate mode enqueued one signal per visit on these traces. Adaptive mode recorded 14,573 enqueues and 13 scan fallbacks on the dense replay. It performed the same edge rewiring as candidate mode. Across the 1,280-row replays, the counted indexed builds reported 401,952 to 409,888 bytes of scheduler allocations, including 11,521 live edges for the base graph and 11,529 after churn. Disposal removed every edge and retained 33,280 to 40,960 bytes of array capacity. All counted modules had 16,908,288 bytes of Wasm linear memory capacity, which includes unused pages.

Scan remains the default. Candidate mode was about 25 times faster in median sparse transaction time on this workbook. Dense candidate and adaptive runs both cost more than scan, and the index adds about 400 KB at this graph size.

## Verification

The original build and all three experiment modes passed the full 173-test Linux native suite and the 35-test Chromium suite. Each web suite also ran the Wasm ABI smoke test and the spreadsheet oracle. The benchmark checked 1,388 batches across 24 workbook lifetimes in each production and counted build. It checked the full workbook and projection publications after each batch and when replaying each input individually. Input and formula counts matched.

The native differential runner compares scan, candidate, and adaptive traces on 29 deterministic inputs. It checks same-event sampling across different wakeup paths, second-source-only events, diamonds, select, watch, switching, state, disjoint channels, pending candidate deletion and reuse, relabeling, and both adaptive fallback points. It checks nested update rejection. AddressSanitizer and UndefinedBehaviorSanitizer passed 20,000 churn inputs for each of three seeds in every mode. A separate local sanitizer probe forced epoch rollover and scheduler allocation failures and checked full-width channel keys and both directions of signal and constructor reuse in release and debug builds.

Timing scope is Node Wasm on one machine. Native execution and Chromium were checked for correctness. Windows execution and performance across other machines and graph shapes remain unverified.

## Reproduce

Use the cached lane and the benchmark commands. To include the original baseline, extract `git archive 06928db` into a temporary directory, run `bash web/build-spreadsheet.sh` there, and pass its `web/src/generated` path to the benchmark's `--base-dir`. [Cached browser lane](../README.md#browser-lane-commands), [Scheduler benchmark commands](spreadsheet.md#wasm-scheduler-comparison)

To run the browser suite in each mode, pass the definition to Emscripten for all hosts.

```sh
for mode in 0 1 2; do
  RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="-DRZ_HEAP_SCHEDULER=$mode" \
    PLAYWRIGHT_PORT=4187 npm --prefix web test || break
done
```

The native suite finds `gcc` on `PATH`. Use a temporary wrapper to select the same definition for the C programs compiled by the suite.

```sh
cc_dir=$(mktemp -d)
cat > "$cc_dir/gcc" <<'EOF'
#!/bin/sh
exec /usr/bin/gcc "-DRZ_HEAP_SCHEDULER=${RZ_HEAP_SCHEDULER:?}" "$@"
EOF
chmod +x "$cc_dir/gcc"
for mode in 0 1 2; do
  PATH="$cc_dir:$PATH" RZ_HEAP_SCHEDULER="$mode" \
    opam exec -- dune runtest --force --disable-promotion || break
done
```

Run the deterministic and seeded native comparisons on the same opam switch.

```sh
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
```

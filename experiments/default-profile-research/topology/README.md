# Matched scheduler topology experiment

Prepared on revision `89195917385e35cfecf68fab9669f60cf3674eb8`. All ten workloads passed fresh native and Node Wasm counted checks. Native ASan and UBSan passed on both schedulers. No elapsed timing was executed during preparation.

## Comparison

Both schedulers compile the unchanged [C driver](../../ready-blocks/bench.c) from the approved runtime headers. The wrapper imports the workloads, serial rotations and quantile functions from the existing [suite](../../ready-blocks/bench.py). It does not invoke the Rizzo compiler.

| Runtime flag | Scan | Ready |
| --- | ---: | ---: |
| Scheduler | 0 | 4 |
| Destination | 1 | 1 |
| HO (auto header) | 0 | 1 |
| Deferred blocks | 1 | 1 |
| Stable tail | 2 | 2 |
| Channel heads | 0 | 0 |
| Delay fusion | 0 | 0 |
| Tail replacement | 0 | 0 |

The auto header enables HO only for scheduler 4. The C driver does not contain generated destination adapters or Delay fusion or scalar tail-replacement certificates. Enabling the dense flags on this driver would not measure the corresponding generated continuations, so that comparison is omitted. Destination hits in this driver are zero. The experiment isolates the scheduler rather than measuring a compiled Rizzo application.

The ten original workload definitions are retained:

- Fixed chain of 8 active owners with 0, 100, 1,000 and 100,000 dormant signals. The first three measure a potential small-heap crossover; the fourth represents a large sparse heap.
- Clustered and scattered, each with 128 active independent waits and 32,768 dormant signals. The placement differs, not the callback count.
- Dense fan-out, 8,192 active independent waits, and mixed independent waits and followers, 4,096 active and 12,288 dormant signals.
- Rewire, 1,024 active waits and 8,192 dormant signals. The active waits switch channels each event.
- Grow-shrink, 2 active owners and 1,024 dormant signals initially, 140 events with inserts, removals and survivor probes. These callbacks allocate and retire actual signals during events.

The suite already has additional stable compiled, channel-collision and same-gap controls. Those are not repeated here. The selected fixed cases cover dormancy, dense covers fan-out and grow-shrink covers live heap churn.

## Verification and storage

The [manifest](manifest.json) records source and runtime hashes, exact compiler commands, actual preprocessor definitions, Node binary hash, artifact hashes and lengths, and layout probe output. GCC 14.2.0 and Emscripten 4.0.10 use `-O3 -std=c11`. Node is v24.21.0. The Emscripten build targets Node, exits the runtime and allows memory growth. Production timing builds disable all heap stats. Counted builds have the full available diagnostics. The separate native sanitizer build uses ASan/UBSan with leak detection, fatal checks, no PIE and `-O1`.

[Raw counts](counts.json) preserve all four phase snapshots, including warm-up and teardown. Forty nonsanitized counted runs and twenty native sanitized counted runs passed. The driver checks the precise callback sequence, head values, updated flags, survivor counts and heap size, not just the digest. All six builds per case agree on digest, output count and peak signals after an event. The sanitized native snapshots match their nonsanitized native counterparts exactly. The two additionally compiled native block probes, with the matched flags and ASan/UBSan, both produce digest `f94ffa36cb7b40c2` over 4,511 events. The probes cover ready-bit order, mutation of pending signals, address reuse, failed and late failed splits, and independently predicted order during grow/shrink. See [verification](verification.json).

Every counted teardown has zero remaining signals, index live edges, wait heads and blocks. The driver checks both heap sentinel links, then resets the retained index capacity after its teardown snapshot. A nonzero reserved bucket table at that snapshot does not mean leaked live edges.

| Case | Digest | Output count | Scan visits | Ready candidates |
| --- | --- | ---: | ---: | ---: |
| fixed-0 | 80c9bbef0841018a | 2,112 | 2,048 | 2,048 |
| fixed-100 | 80c9bbef0841018a | 2,112 | 27,648 | 2,048 |
| fixed-1000 | 80c9bbef0841018a | 2,112 | 258,048 | 2,048 |
| fixed-100000 | 80c9bbef0841018a | 2,112 | 25,602,048 | 2,048 |
| clustered | 5e656c32797de832 | 33,792 | 8,421,376 | 32,768 |
| scattered | 5e656c32797de832 | 33,792 | 8,421,376 | 32,768 |
| dense | 07941f72f529526d | 589,824 | 524,288 | 524,288 |
| mixed | d0b3db925368690d | 425,984 | 1,572,864 | 393,216 |
| rewire | 3a7147f444f736dd | 204,800 | 1,769,472 | 196,608 |
| grow-shrink | 07418b2152eb60c9 | 2,800 | 161,560 | 2,800 |

Output count and digest include warm-up. Visits and candidates exclude warm-up. Counted scan paths have no explicit scheduler index bytes. Ready paths account for requested index bytes as follows. Live denotes the edges; reserved denotes buckets and blocks. Peak includes transient overlap of a buffer and its replacement during growth, not simply the sum of the two independent category peaks. These are runtime-requested bytes, **not** RSS, allocator overhead, total signal/continuation memory or Wasm linear-memory capacity.

| Case | Native setup | Native after events live / reserved | Native peak | Wasm setup | Wasm after events live / reserved | Wasm peak |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| fixed-0 | 840 | 384 / 456 | 840 | 488 | 256 / 232 | 488 |
| fixed-100 | 8,872 | 5,184 / 3,688 | 9,328 | 5,320 | 3,456 / 1,864 | 5,504 |
| fixed-1000 | 78,544 | 48,384 / 30,160 | 78,544 | 47,504 | 32,256 / 15,248 | 47,504 |
| fixed-100000 | 8,264,312 | 4,800,384 / 3,463,928 | 9,208,144 | 4,948,888 | 3,200,256 / 1,748,632 | 5,406,944 |
| clustered | 2,552,984 | 1,579,008 / 973,976 | 2,552,984 | 1,545,144 | 1,052,672 / 492,472 | 1,545,144 |
| scattered | 2,552,984 | 1,579,008 / 973,976 | 2,552,984 | 1,545,144 | 1,052,672 / 492,472 | 1,545,144 |
| dense | 636,136 | 393,216 / 242,920 | 636,136 | 384,968 | 262,144 / 122,824 | 384,968 |
| mixed | 1,272,600 | 786,432 / 486,168 | 1,272,600 | 770,104 | 524,288 / 245,816 | 770,104 |
| rewire | 699,392 | 442,368 / 257,024 | 699,440 | 424,960 | 294,912 / 130,048 | 424,992 |
| grow-shrink | 79,736 | 49,248 / 30,816 | 96,288 | 48,248 | 32,832 / 15,584 | 58,624 |

The separate `sizeof` probe confirms that both scheduler modes retain 88-byte signal objects on both targets. A ready-block edge/block is 48/328 bytes native and 32/168 bytes Wasm32.

| Production artifact, on-disk bytes | Scan | Ready |
| --- | ---: | ---: |
| Native ELF | 84,696 | 61,016 |
| Wasm binary | 30,378 | 43,006 |
| Node JS launcher | 69,916 | 69,917 |

The ELF sizes include the complete linked executable, not just its scheduler code or text section. The Wasm size excludes the launcher. No general application binary-size claim follows from these driver-specific sizes.

## Historical evidence

The [previous full native repeat](../../stable-tail-council/results/native-full-repeat.json.gz) ran revision `48682725c7e9ebb719c99b01679817b179e91b29` with a different runtime and benchmark hash. All ten selected workloads returned the same digests and output counts as the current run. The historical scan and deferred singleton comparison had destination disabled and predates the current runtime. The historical 12-rotation individual-event times below are evidence of the topology-dependent direction, not fresh matched timings or current estimates.

| Case | Scan median / p95 (µs) | Ready defer-single median / p95 (µs) |
| --- | ---: | ---: |
| fixed-0 | 0.450 / 0.470 | 0.580 / 0.880 |
| fixed-100 | 0.700 / 0.931 | 0.630 / 0.710 |
| fixed-1000 | 4.040 / 4.120 | 0.680 / 0.720 |
| fixed-100000 | 460.963 / 566.414 | 0.790 / 0.859 |
| clustered | 133.251 / 148.642 | 8.750 / 9.130 |
| scattered | 136.000 / 148.201 | 13.270 / 13.760 |
| dense | 466.543 / 480.583 | 608.115 / 1,012.696 |
| mixed | 290.257 / 308.292 | 442.199 / 472.903 |
| rewire | 88.650 / 96.660 | 81.516 / 87.111 |
| grow-shrink | 5.301 / 17.830 | 1.850 / 17.969 |

The [combined compiled evaluation](../../combined/README.md) reported a similar sparse advantage and a dense/mixed scan advantage on native. Its Wasm measurements were summed workbook replay core times in Node, not these C workloads. It also documented concentration of pooled p95 outliers in individual processes. Do not compare the absolute magnitudes across those studies or infer a universal scheduler choice. A fresh matched topology timing is needed to locate the crossover under the approved runtime.

The [integrated publication verification](../../research-publication/native-verification/README.md) ran 27 scheduler configurations with production and sanitized deterministic/effect traces and three 20,000-event seeds. It includes scan with destination and ready with destination, deferral and singleton refresh. Its approved runtime revision `07cd286` has the same runtime Git tree object `b3fd5405b68f4d294c90fe93f34fb344320ce457` as `8919591`. This is reused evidence, not a new run of the compiled scheduler suite. The current topology's counted traces and block probes are fresh. The fresh production timing executables have not run yet; the existing C driver checks peak live signals and teardown in production runs, but full digest/order checks are only present in counted builds.

## Run in a confirmed serial quiet window

Prepare into a new scratch directory. This command compiles and verifies but does not execute the timing binaries.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
here=experiments/default-profile-research/topology
scratch=$(mktemp -d /tmp/rizzo-topology-replay.XXXXXX)
rmdir "$scratch"
python3 "$here/topology.py" prepare "$scratch"
```

The completed preparation is retained in the scratch directory in [scratch-path.txt](scratch-path.txt) and in [prepared.tar](prepared.tar), with the archive checksum in [prepared.tar.sha256](prepared.tar.sha256). The initial layout probe setup failure was a missing C11 POSIX feature macro, corrected in the common build flags; the fresh preparation completed successfully.

The timing wrapper verifies the hashes before and after the serial run. It uses 21 samples per direction by default, matching the publication suite's sampling. Each sample is a fresh native or Node process with the existing workload warm-up count. Forward and reverse runs invert the target order, case order and initial scheduler pair order, with the original suite's serial alternating rotations within each case. It retains raw event durations and event classes, setup and teardown durations, pooled event medians/p95, run-mean distributions and paired scan/ready mean ratios. Setup and teardown are measured separately from the events; process startup is outside the clock. Node does not promise a fully warmed JIT after the eight workload warm-up events. The monotonic clock in Wasm may have different resolution. The wrapper omits pairs with a zero ready mean and records their number.

```sh
here=experiments/default-profile-research/topology
scratch=$(cat "$here/scratch-path.txt")
python3 "$here/topology.py" preflight "$scratch"
out=$(mktemp -d /tmp/rizzo-topology-timing.XXXXXX)
PUBLICATION_QUIET_WINDOW=confirmed taskset -c 4 "$here/time.sh" "$scratch" "$out/forward.json" forward
PUBLICATION_QUIET_WINDOW=confirmed taskset -c 4 "$here/time.sh" "$scratch" "$out/reverse.json" reverse
```

Use the same CPU affinity as the coordinated suite. Do not run the two commands concurrently or while compiling other experiments. Set `SHEET_SAMPLES` only if the main suite uses a different sample count. No fresh elapsed results existed when this preparation was recorded.

The replay entry point accepts descendants of the immutable publication pin only when actual runtime and historical suite inputs match. The original archived preparation manifest pins results/original-topology.py, the exact original runner. A fresh preparation pins the current runner instead. The timing report records the executing runner hash on future runs. No original manifest or measurement changed.

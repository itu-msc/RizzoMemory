# Channel subscription heads experiment

Keep the existing wait index as the default. Channel heads reduce the index footprint by up to 25% in these shared-channel workloads and remove a collision cost that scales with the number of unrelated subscribers. They do not consistently speed up ordinary events, and the many-channel case increases memory and maintenance time. Retain the alternative as an opt-in experiment.

## Design

`RZ_HEAP_CHANNEL_HEADS=1` changes only the input-channel index in indexed schedulers 1 through 4. The hash table contains separately allocated channel heads, each with an intrusive list of wait edges. On insertion, the table grows at a 75% load factor based on distinct live channels rather than edge count. Rehashing moves heads between buckets without changing their addresses or touching their edges. A head is freed when its last edge is removed. Bucket capacity is retained until index reset or disable, as in the baseline.

The edge layout and source-dependent index are unchanged. Removing a wait edge at the end of its channel list requires a head lookup to determine whether the head is empty. Otherwise the existing intrusive unlink is sufficient. Seeding looks up a channel once and visits only its matching edges. The ready queue and advancement order remain unchanged. An allocation failure disables the index and uses the existing scan fallback on the remaining event suffix.

## Measurements

Measured on December 2, 2026, with an AMD Ryzen 5 8600G, GCC 14.2.0, `-O3 -std=c11`, and CPU affinity restricted to logical CPU 4. The existing native driver ran 24 serial, alternating rotations of ready blocks (mode 4) and the same scheduler with channel heads (4-heads). Timing builds had counters disabled. Separate counted runs verified callback order, values, updated flags and survivor counts; all 14 workloads agreed across the two variants. The driver calls `rz_step` for each event.

```sh
taskset -c 4 python3 experiments/ready-blocks/bench.py --modes 4 4-heads \
  --output /tmp/channel-heads.json
```

The [full results](native-results.json) include the baseline revision, modified runtime header hash, paired run means, individual event quantiles, and per-phase counters. The revision identifies the starting commit because measurements preceded the experiment commit.

Event latency in microseconds, median / nearest-rank p95 across individual timed events:

| Workload | Ready blocks | Channel heads |
| --- | ---: | ---: |
| Fixed, 8 active, 100,000 dormant | 0.929 / 0.981 | 0.929 / 0.969 |
| Clustered, 128 active | 11.040 / 12.210 | 11.221 / 11.600 |
| Scattered, 128 active | 16.141 / 16.740 | 16.910 / 19.370 |
| Dense, 8,192 active | 756.313 / 824.943 | 766.158 / 815.982 |
| Mixed, 4,096 active | 500.182 / 528.322 | 510.112 / 628.662 |
| Rewire, 1,024 active | 98.901 / 118.330 | 102.580 / 140.740 |
| Same-gap insertion and removal | 3.190 / 10.810 | 3.110 / 7.649 |
| Grow and shrink | 1.890 / 21.710 | 1.870 / 21.840 |

The matched channel workloads have exactly 32,768 wait edges. Eight active callbacks share one channel while the 32,760 dormant waits use either one channel or 32,760 different channels. Events alternate between the active channel and an absent key deliberately chosen to collide with the dormant channel in the baseline's 65,536-slot wait table. The collision is a stress test, not an estimate of typical sparse event distributions. Median / p95 latency in microseconds:

| Case | Event | Ready blocks | Channel heads |
| --- | --- | ---: | ---: |
| Few channels | Hit | 0.950 / 1.141 | 0.700 / 0.930 |
| Few channels | Colliding miss | 92.430 / 121.090 | 0.020 / 0.030 |
| Many channels | Hit | 0.680 / 0.759 | 0.690 / 0.749 |
| Many channels | Colliding miss | 0.020 / 0.030 | 0.020 / 0.030 |

Over 256 measured events in the few-channel case, the baseline visited 4,194,304 wait edges. Channel heads visited 1,024 edges and compared 256 heads. In the many-channel case those counts were 1,408 baseline edge visits versus 1,024 edge visits and 512 head comparisons. Neither variant changes the number of real callbacks.

## Memory and maintenance

Requested index allocation bytes after setup, including edges, heads, buckets and ready blocks. Allocator metadata and the signal objects themselves are excluded. Each channel head requests 24 bytes on this 64-bit build.

| Workload | Ready blocks | Channel heads | Change |
| --- | ---: | ---: | ---: |
| Few channels, 32,768 edges | 2,544,872 | 2,020,760 | -20.6% |
| Many channels, 32,768 edges | 2,544,872 | 3,331,136 | +30.9% |
| Fixed, 100,000 dormant | 8,264,312 | 6,167,336 | -25.4% |
| Dense, 8,192 active | 636,136 | 505,216 | -20.6% |

Both matched cases allocate a 524,288-byte bucket array in the baseline. With channel heads, the few-channel case needs 128 bytes of buckets and 48 bytes of heads. The many-channel case retains the 524,288-byte array and adds 786,264 bytes of heads. Actual allocator overhead can increase the latter cost. Capacity in the fixed 100,000-dormant case fell from 2,097,152 bucket bytes to 128. Its peak index allocation during setup fell from 9,208,144 bytes to 6,167,336 bytes.

Median setup / teardown time in milliseconds. Teardown times include removing signals and freeing their subscriptions, but exclude the final reset of retained index capacity.

| Workload | Ready blocks | Channel heads |
| --- | ---: | ---: |
| Few channels | 7.073 / 1.685 | 6.452 / 1.601 |
| Many channels | 7.973 / 1.743 | 8.740 / 2.159 |
| Fixed, 100,000 dormant | 23.339 / 5.788 | 20.213 / 5.495 |
| Dense | 1.607 / 0.656 | 1.548 / 0.654 |
| Rewire | 1.773 / 0.736 | 1.721 / 0.739 |

During matched-case setup the baseline rehashed 49,140 edges in both cases. Channel heads rehashed zero edges, and zero heads in the few-channel case or 49,140 heads in the many-channel case. The fixed case avoided 196,596 edge rehashes. The many-channel case has an extra allocation and free for each head. During 192 measured rewire events, channel heads performed 393,216 head comparisons for seeding and maintenance and allocated and freed 192 heads. It did not improve rewire latency. The grow-shrink case allocated and freed ten heads each and had virtually no latency change.

## Correctness

The normal `opam exec -- dune runtest` suite passed all 185 tests. Its TCP loopback test required execution outside the sandbox. The scheduler differential script compiles the Rizzo model with the compiler and compares traces to scan mode. It passed in modes 0 through 4 and 4-heads, including nested-step rejection. ASan, UBSan and leak detection passed for three seeds of 20,000 events per configuration. The script also runs the focused probe, which checks colliding channels, growth, removal and recreation of a head, allocation failure during initial registration and in-event refresh, scan fallback, memory accounting, and cleanup.

```sh
opam exec -- dune runtest
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
```

The benchmark measures the native runtime. It does not establish equivalent Wasm memory or timing improvements. No scheduler default changed.

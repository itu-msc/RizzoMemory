# Counted workload comparison at 0d2d170

The count matrix uses compiler output at 0d2d170a7d1bf37f39336b3bb08c7f6af88fd0d0. The compiler executable was built by the verification worker. Its build copies of src/lib/*.ml, src/lib/*.mli and src/bin/main.ml match the current source byte for byte. The runtime headers are the current repository headers. GCC uses -O2 with RZ_HEAP_STATS and host-local allocation counters.

The unchanged terminal-call-opportunity host reproduces the previous 1024-owner, 64-event allocation counts for schedulers 0 and 4. The new model's exact adapter independently reproduces the same counts. Its direct-call wrapper, which calls the exact adapter with both arguments unchanged, has the same counts.

## Dense results

Each cell lists event allocation requests / requested bytes / fresh signal allocations. The three modes are destination off, destination on with higher-order forwarding off, and destination on with higher-order forwarding on. Both schedulers have identical event allocation counts.

| Workload | Off | Destination only | Higher-order |
| --- | ---: | ---: | ---: |
| Original terminal / exact adapter / direct-call wrapper | 458752 / 17825792 / 65536 | 458752 / 17825792 / 65536 | 393216 / 12058624 / 0 |
| Direct terminal | 393216 / 15728640 / 65536 | 327680 / 9961472 / 0 | 327680 / 9961472 / 0 |
| Managed list callbacks and accumulator | 1179648 / 45088768 / 65536 | 1179648 / 45088768 / 65536 | 1114112 / 39321600 / 0 |
| Stock map and scan | 1245184 / 51380224 / 196608 | 1048576 / 34078720 / 0 | 1048576 / 34078720 / 0 |
| Non-exact adapter | 458752 / 17825792 / 65536 | 458752 / 17825792 / 65536 | 458752 / 17825792 / 65536 |
| Mixed exact and non-exact adapters | 458752 / 17825792 / 65536 | 458752 / 17825792 / 65536 | 425984 / 14942208 / 32768 |

The sparse workloads use 32 active roots and 4064 idle roots over 64 events. The sparse counts are 1/32 of the dense event counts. The exact and wrapped cases hit 65536/65536 dense or 2048/2048 sparse higher-order destination attempts. The managed list callback case hits every attempt too. The direct-only and stock map/scan cases already hit every destination attempt without higher-order forwarding. The non-exact adapter transforms its argument before application and has zero hits. In the mixed case half the attempts hit.

The shared control forwards the head of an existing distinct signal and reports zero hits and zero fresh signal allocations in its event. The partial control evaluates ordinary compiled Rizzo code, checks the returned PAP has arity two and one captured argument, then completes it and checks its signal head is 42. No malformed signal values are supplied. The host checks all active and dormant heads and update flags after every event. It checks each list element and the accumulator too. Every event digest matches across modes and schedulers. All 96 native count runs pass, with empty heaps and zero live edges in teardown.

The experiment adds no forwarding opportunity to stock map/scan in this fixture. The managed list case tests a recurring real callback workload whose terminal continuation passes through the exact adapter: it builds four list elements, maps a captured callback, folds the managed result, and accumulates the sum. The generated C retains the list callback calls; the result head contains the list and accumulator. It is a deliberately constructed higher-order opportunity, not a claim about its prevalence in arbitrary programs.

## Reproduction

From the repository root, after building the current compiler:

```sh
python3 experiments/destination-higher-order/run.py \
  --compiler _build/default/src/bin/main.exe \
  --output experiments/destination-higher-order/counts.json \
  --evidence /tmp/rizzo-ho-count-reproduction
```

The evidence directory must not exist. Use a current compiler, not the older on-disk executable from the original experiment. The runner rejects generated C without the higher-order adapter marker. It retains actual generated C and reference-counted IR, all build and run commands, and binaries in the evidence directory. [counts.json](counts.json) includes source and compiler hashes, all phase counts and per-event digests. [count-generated-evidence.tar.gz](count-generated-evidence.tar.gz) contains the generated C, RC and commands from the recorded run.

Allocation instrumentation intercepts all runtime malloc and realloc requests after loading allocation.h, including the ordinary output-list requests. It counts a fresh signal only at the single heap.h malloc site. The event counts subtract the setup snapshot. They exclude host allocation and do not measure allocator internals or peak live bytes.

The timing path uses separate -O3 binaries without RZ_HEAP_STATS or allocation interception. The runner checks their semantic digests against counts and times only rz_step. Each repetition runs all three modes serially on the supplied CPU, rotates the starting variant across pairs, and reverses the order in the second repetition of each pair. All six timing binaries compiled; no timing run was performed for this count verification. After coordination, run:

```sh
python3 experiments/destination-higher-order/run.py \
  --compiler _build/default/src/bin/main.exe \
  --output experiments/destination-higher-order/timing.json \
  --evidence /tmp/rizzo-ho-timing-reproduction \
  --timing --counts experiments/destination-higher-order/counts.json \
  --cpu CPU_NUMBER --repetitions 8
```

Use the exact compiler binary recorded in counts.json, or regenerate counts first. The timing runner checks the compiler hash, source hashes and generated C hashes.

## Serial paired timing results

The actual timed run uses 12 repetitions on CPU 4 in the coordinated
quiet window. Each of the three modes runs once per repetition in
rotated and reversed order. Timed binaries use O3 without stats or
allocation instrumentation and measure the `rz_step` interval.
All timing output digests match the counted reference. The runner
requires matching compiler, source and generated C hashes.

Ratios compare higher-order forwarding against existing direct
destination passing, with the same scheduler. Less than 1 is
faster. The table reports the paired median and the maximum observed
ratio, which is nearest-rank p95 for 12 samples.

| Workload | Scan median (max) | Ready blocks median (max) |
|---|---:|---:|
| exact-sparse | 0.993 (1.033) | 0.733 (0.890) |
| exact-dense | 0.824 (0.858) | 0.732 (0.812) |
| wrapper-sparse | 0.984 (1.015) | 0.687 (1.019) |
| wrapper-dense | 0.825 (1.045) | 0.711 (0.789) |
| list-sparse | 1.127 (1.312) | 0.897 (0.963) |
| list-dense | 0.975 (0.986) | 0.894 (1.033) |
| mixed-sparse | 0.979 (1.052) | 0.856 (0.923) |
| mixed-dense | 0.865 (1.194) | 0.863 (0.909) |
| direct-sparse | 1.006 (1.119) | 0.981 (1.259) |
| direct-dense | 0.991 (1.204) | 0.982 (1.047) |
| map-scan-sparse | 1.033 (1.145) | 0.989 (1.053) |
| map-scan-dense | 1.006 (1.036) | 0.987 (1.021) |
| adjust-sparse | 1.005 (1.040) | 1.008 (1.192) |
| adjust-dense | 1.000 (1.025) | 0.998 (1.079) |

Ready blocks improves the exact dense adapter by 26.8% and its
sparse counterpart by 26.7% at the paired median. The dense
managed-list callback takes 10.6% less time, despite spending
substantial work on other allocation. The mixed ready-block
case improves 13.7% dense and 14.4% sparse.

The scan scheduler does not show the same sparse benefit. The
sparse managed-list case is 12.7% slower at the median; the
scan-based sparse control includes the large dormant heap.
These are local samples, not a universal resource or timing bound.
Ordinary direct and stock map/scan controls show no consistent
material timing change. They share the same translation unit
and exercise the new root predicate on nonmatching functions.
The non-exact adapter likewise has no allocation benefit.

The data justify retaining the narrow opt-in as an additional
destination experiment. They do not justify broader variable
application forwarding or a default change. The earlier direct
destination stack caveat still applies.

Raw samples: [timing.json](timing.json). Exact generated inputs
and commands: [timing-generated-evidence.tar.gz](timing-generated-evidence.tar.gz).

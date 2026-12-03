# Native merge verification

Candidate: `966f97f9eb490d6582877c2b299e084f88e9c874`. Compiler parent: `5f34c8e`. Scheduler parent: `9faacb6`. The compiler and test runner were built in the candidate archive, using GCC 14.2.0 and OCaml 5.3.0. The native checks did not change `src`, use the main build directory, or run a timing experiment.

## Compiler suites

All five invocations passed the 187-test native suite:

| Compiler mode | Runtime mode | Result |
|---|---|---:|
| Actual defaults | Actual defaults | 187/187 |
| Hybrid, Perceus off, list both | Actual defaults | 187/187 |
| Hybrid, Perceus both-stores, list both, typed int | Actual defaults | 187/187 |
| Hybrid, Perceus off, list both | Ready4, heads, defer, singleton, destination, HO auto header | 187/187 |
| Hybrid, Perceus both-stores, list both, typed int | Ready4, heads, defer, singleton, destination, HO auto header | 187/187 |

The all-on compiler runs used a temporary GCC wrapper and recorded 60 invocations. The actual-default runs used no wrapper. Logs and the wrapper are in the evidence archive.

## Scheduler differential

All 27 named runtime configurations passed normal native differential checks in each of the three actual compiler settings. All 27 also passed ASan/UBSan in the hybrid/both-stores/list both/typed int setting, including three independent 20,000-input churn seeds. There are 108 logical rows. With the separate auto and stock executions in the seven ready4 destination modes, there are 136 deterministic and effect checks, 136 nested-update rejection checks and 102 sanitized churn checks. Every run independently checks the five runtime configuration values and compares the complete trace or effect output. The new deterministic SHA-256 is `86abd05f073685b15cade59ad21373ea66b5587e95629b6cf5856ed905d6bd6b`. It matches the independently compiled scheduler parent.

For every named mode and compiler setting, auto and explicit equivalent preprocessing matched exactly. Stock and explicit optout preprocessing matched exactly. The scheduler and effect fixtures do not emit any HO adapter metadata, and their auto and stock translation units match for every mode. The separate HO regression does emit adapter metadata. Across all 27 modes its preprocessed translation units also match the corresponding explicit policy. The root-forwarding function is present only for ready4 with destination enabled under auto or its explicit equivalent. In all other modes, including scan, auto and stock C translation units are byte-identical. The scan count comparison also checks actual allocation and scheduler counters.

The scheduler evidence is in `native-merged-scheduler.json.gz`. The source and deterministic trace archive is `native-merged-generated.tar.gz`. The suite, scheduler, probe, regression and count logs are in `native-merged-logs.tar.gz`.

## Regression and counts

- The list regression generated and verified all 16 compiler combinations. All generated C hashes match the first parent and the archived regression evidence. All 64 ASan/UBSan rows passed with ready4, channel heads, deferral and singleton, with and without destination and with HO auto and optout.
- The HO regression passed 24 rows across ready4 defer/singleton with and without heads and destination. The normal rows check ordinary recursion at depth 4096. Normal and ASan/UBSan rows match the archived fallback/ownership/effect output byte for byte. Debug layout rows also passed their own semantic, heap and pending-destination assertions.
- The actual hybrid compiler endpoints produced identical C to the first parent and passed eight further debug-layout ASan/UBSan list rows.
- The count-only HO matrix ran 192 cases across four compiler settings, scan and both combined ready4 configurations, and auto and explicit optout. The additional 20 forced-HO scan cases match the old counts including all phase counters. All runs match independent semantic digests and check allocation/free balance and empty heaps. Scan auto and optout have identical count results.
- For both-stores/list both, ready4 defer/singleton with or without heads yields 2,048 sparse and 65,536 dense managed-list destination hits under auto, compared with zero under optout. Auto eliminates the corresponding 2,048 and 65,536 signal allocations. Stock map/scan sparse has 6,144 hits and zero signal allocations in both; all scan auto and optout results match.
- Eighteen separate native and sanitized channel-head, stable/singleton and ready-block probes passed.

## Provenance

| Artifact | SHA-256 |
|---|---|
| Candidate compiler | `b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798` |
| Candidate test runner | `ff11df9f77da62f7adc585837a0f6f9293be0ed47a884e590d1278b5ec63b4b9` |
| Compiler parent compiler | `b8b6876391ce557c72ae6e78136c7ee01501adfbc313427efdbf5c3d55927918` |
| Scheduler parent compiler | `e20ea8720c76973ccd4ccf98ef8b03313c60c6e647f681bc9f490215dd8bde3f` |

All files under `src` match the candidate archive. Compiler and stdlib source files match the first parent. Scheduler sources and `heap_index.h` match the second parent. The default generated scheduler and destination fixture C match both parents, using the merged fixture inputs. The HO regression, all list regression and count model variants match the first-parent generated C hashes. `native-merged-extra.json.gz` has the per-file source checks, real HO model preprocessing hashes, forced scan counts and debug outputs. `native-merged-regression.json.gz` and `native-merged-counts.json.gz` hold the full regression and count evidence.

The first suite invocation stopped before running tests because its temporary Alcotest output directory did not exist. Creating the directories fixed the setup failure. The scheduler parent added the effectful shared-Later and equality controls after the compiler parent's recorded traces, so the expanded deterministic trace requires the scheduler-parent reference instead of the old checksum.

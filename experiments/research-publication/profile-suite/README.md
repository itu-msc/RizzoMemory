# Complete ready and dense profile suites

Both actual local profiles passed the complete integrated Dune/Alcotest suite on Linux x86-64.

| Profile | Build exit | Preflight exit | Test exit | Tests reported OK | GCC test compilations |
| --- | ---: | ---: | ---: | ---: | ---: |
| ready | 0 | 0 | 0 | 194/194 | 30 |
| dense | 0 | 0 | 0 | 194/194 | 30 |

The Windows runtime test reports OK because its implementation returns immediately when `Sys.win32` is false. Each run therefore has 193 other reported OK cases and one Windows-only no-op. This is not Windows execution evidence.

## Source and configuration

The test suites ran in separate fresh archives of integrated commit `f4dd6fb8c27714581bba07d07ad4a4d392cace8b`, tree `ce90a8c9ca7467a846617f5b8e74c2d1ba83dfbc`. This is the same tree as `07cd286`. The only overlay was the exact current `profile-run.sh` and `profile-cc.sh`, saved in this directory. The source hashes in both archives match the earlier integrated verification. Dune built the compiler and test runner independently in each archive with the Dune cache disabled. The test command was:

```sh
opam exec -- experiments/research-candidate/profile-run.sh PROFILE bash -c 'exec dune runtest -j 2 --force'
```

The replay script also records the environment and a GCC macro preflight inside the profile. It places a transparent logging GCC shim immediately behind the profile wrapper. The shim records the exact real GCC argument list and forwards it unchanged to `/usr/bin/gcc`. Each log contains one macro probe followed by all 30 GCC test compilations. There are no additional profile definitions or overrides in these commands.

| Setting | ready | dense |
| --- | --- | --- |
| RIZZO_REUSE_MODE | hybrid | hybrid |
| RIZZO_PERCEUS | off | off |
| RIZZO_LIST_PERFORMANCE | both | both |
| RIZZO_TYPED_BACKEND | off | off |
| RIZZO_SCALAR_CONTINUATIONS | off | int |
| RZ_HEAP_SCHEDULER | 4 | 4 |
| RZ_HEAP_DESTINATION | 1 | 1 |
| RZ_HEAP_DEFER_BLOCKS | 1 | 1 |
| RZ_HEAP_STABLE_TAIL | 2 | 2 |
| RZ_HEAP_CHANNEL_HEADS | 0 | 0 |
| RZ_HEAP_DESTINATION_HO | 1 (header) | 1 (header) |
| RZ_HEAP_DELAY_FUSION | 0 | 1 |
| RZ_HEAP_TAIL_REPLACEMENT | 0 | 1 |

The wrapper does not set `RZ_HEAP_DESTINATION_HO` in the environment. The force-included `ho-auto.h` resolves it to 1 in both profiles, as the recorded macro preflight confirms.

## Evidence and replay

- `run/ready.tests.log` and `run/dense.tests.log`: complete Alcotest summaries. The per-case outputs are preserved in the corresponding tar archives.
- `run/*.env`, `run/*.gcc.log`, `run/*.gcc.macros`: actual profile environment, GCC arguments and resolved macros.
- `run/*.exit`, `run/*.build.log`, `run/*.sha256`, `run/toolchain-and-source.txt`: build and test statuses, input and executable pins, and toolchain details.
- `suite-ids.txt`: the 194 cases from the earlier integrated default run. Both new runs match exactly.
- `run/verify.log`: checks of the preserved results.

Run from the repository with an unused output directory, using the existing OCaml toolchain environment or an equivalent environment script:

```sh
experiments/research-publication/profile-suite/replay.sh /tmp/rizzo-profile-replay
python3 experiments/research-publication/profile-suite/verify.py /tmp/rizzo-profile-replay
```

The replay uses disposable archives and leaves previous evidence untouched. No benchmarks were run. The duration in each Alcotest summary is ordinary runner output, not a performance measurement. There were no setup failures, test failures, product source edits, commits or remote operations.

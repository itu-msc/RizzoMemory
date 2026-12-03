# Native entrypoint comparison

This separate fixture extends the source patterns in `src/test/test_callable_regressions.ml` and `src/test/test_ownership_regressions.ml`. It uses initialized global strings and lists, captured and partially applied polymorphic and monomorphic callable aliases, a global initialized by a callable, and a locally captured callable passed to `list_map`. The polymorphic aliases are called at both integer and string types. The real `entry` registers console output and calls `start_event_loop ()`. The input contains four ordinary console events, including a repeated label, followed by EOF.

The independent Python oracle in `run.py` calculates the five expected lines from `stdin.txt`. The runner checks the saved oracle output, verifies the pinned commit, compiler executable hash, and complete compiler, runtime and stdlib source hashes using the [shared archive validator](../reference.py), and invokes each pinned compiler's native executable build. It runs the resulting executable with the finite input, compares stdout byte for byte, checks the exit status and requires empty stderr. It stops at the first unsuccessful comparison. No custom C driver, resource instrumentation, timing measurements or process-global teardown assertions are used.

## Reproduce

Run at the repository root with the pinned archives available. The archive root must contain its original manifest or the new manifest produced by the [reference rebuild recipe](../../research-candidate/applications.md). The same source validation applies to both formats; rebuilt compiler executable hashes need not equal those of the original binaries.

```sh
tmp=$(mktemp -d /tmp/rizzo-entrypoint.XXXXXX)
python3 experiments/profile-correctness/entrypoint/run.py \
  --archives /tmp/rizzo-research-candidate-build.RfXRJI \
  --work "$tmp/build" \
  --output "$tmp/results.json"
```

The runner uses the unmodified compiler defaults for published and candidate-default. For the other candidate profiles it uses `experiments/research-candidate/profile-run.sh` and explicit compiler policy flags. The HO0 row overrides the automatic HO selection with zero. The scan and delta rows use the corresponding scheduler settings from the wrapper. The all-on row enables both-stores Perceus, both list optimizations and the integer typed backend.

## Result

All nine native comparisons passed on published `c299016` and candidate `966f97f`. Each executable exited at EOF with code zero, empty stderr and the exact expected five lines. See `results.json` for the commands, compiler and runtime identities, exit codes, captured stdout and stderr, and generated C and binary hashes. The build directory recorded there retains the generated C files and executables.

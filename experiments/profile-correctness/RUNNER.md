# Profile correctness runner

This experiment compares the published compiler/runtime at `c299016` with the candidate at `966f97f`. The product source at `7f8980f` matches the candidate. The runner changes no compiler or runtime source in the archive or working tree. It copies the runtime and fixture inputs into a new work directory and applies the existing research-candidate instrumentation to a separate copy.

## Run

Build the pinned archives first. Each archive must contain its own `src/runtime`, `src/stdlib`, compiler source and `_build/default/src/bin/main.exe`. The archive root must contain `build-reference.json`, either the original digest-record format or the fresh `sources` map from the [reference rebuild recipe](../research-candidate/applications.md). Both runners use [reference.py](reference.py) to verify the exact pinned commit, the current compiler executable hash against that manifest, and the complete source file sets and hashes for `src/bin`, `src/lib`, `src/runtime` and `src/stdlib` against the [original reference manifest](../research-candidate/build-reference.json). Rebuilt compiler executable hashes need not match the historical binaries. The runner does not fetch archives or build compilers.

Activate the Emscripten environment so `emcc` and Node are on PATH, and use the following command with the existing pinned archives:

```sh
d=$(mktemp -d /tmp/rizzo-profile-correctness.XXXXXX)
set -o pipefail
python3 experiments/profile-correctness/run.py \
    --archives /tmp/rizzo-research-candidate-build.RfXRJI \
    --work "$d/work" --output "$d/result.json" --all-on \
    2>&1 | tee "$d/run.log"
rc=${PIPESTATUS[0]}
gzip -n -c "$d/result.json" > "$d/result.json.gz"
gzip -n -c "$d/run.log" > "$d/run.log.gz"
test "$rc" -eq 0
```

The work directory and output file must not exist. For fresh archives, replace the path passed to `--archives`. Native and sanitizer builds use `CC` or `cc`; Wasm builds use `EMCC` or `emcc` and execute through Node. Use repeated `--case`, `--variant` and `--target` options to select a subset. For example, `--case pure-int --variant lean-ready --target native` runs one fixture in plain and counted native builds.

## Fixture contract

Each fixture has three files in `fixtures/` with a common stem:

- `.rizz`: valid Rizzo source. Its entry point retains the generated function(s) the host calls. The host does not call generated `main`.
- `.c`: a host that includes `corpus.h` before any generated code. The header includes the actual generated `model.c` and renames its main to `corpus_generated_main`.
- `.expected`: complete semantic stdout, including final newlines. The oracle compares bytes without whitespace normalization.

Call `corpus_begin()` once to initialize the runtime. The fixture cannot rely on initialized user globals. It must construct well-typed values and inputs, and must release its own references before calling `corpus_end()` once. The header releases the references owned by registered console outputs. Port registrations are not supported.

Call `corpus_snapshot("name")` at optional checkpoints. Names must contain only ASCII letters, digits, underscores and hyphens. The header prints a JSON record on a separate line with the reserved prefix `@resource ` only in the profiled builds. The semantic output must not contain that prefix. The runner removes only these records before comparing stdout.

The header checks that all signals have retired before resetting the heap and freeing the registered output arrays. The profiled build checks live edges and edge balance before the reset. It checks requested allocation bytes, allocation/free counts and partial application allocation/free counts after the reset. The `released` and `teardown` resource records are mandatory. Each build runs with assertions enabled.

## Matrix

Both native and Node Wasm run each selected variant twice, plain and instrumented. All variants must match the same expected stdout. The candidate instrumentation records requested bytes and reference counts, not allocator overhead.

| Variant | Compiler reuse / Perceus / list / typed | Scheduler / destination / defer / stable / heads / HO |
|---|---|---|
| published-scan | Published defaults | 0 |
| published-ready | Published defaults | 4 |
| candidate-default | Candidate defaults | 0 / 0 / 0 / 0 / 0 / 0 |
| lean-ready | hybrid / off / both / off | 4 / 1 / 1 / 2 / 0 / auto |
| ho0 | hybrid / off / both / off | 4 / 1 / 1 / 2 / 0 / 0 |
| destination0 | hybrid / off / both / off | 4 / 0 / 1 / 2 / 0 / auto |
| list-off | hybrid / off / off / off | 4 / 1 / 1 / 2 / 0 / auto |
| transfer-only | hybrid / off / transfer / off | 4 / 1 / 1 / 2 / 0 / auto |
| callback-only | hybrid / off / callback / off | 4 / 1 / 1 / 2 / 0 / auto |
| eager | eager / off / both / off | 4 / 1 / 1 / 2 / 0 / auto |
| deferral-off | hybrid / off / both / off | 4 / 1 / 0 / 2 / 0 / auto |
| singleton-off | hybrid / off / both / off | 4 / 1 / 1 / 0 / 0 / auto |
| scan | hybrid / off / both / off | 0 / 1 / 0 / 0 / 0 / auto |
| delta | hybrid / off / both / off | 3 / 1 / 0 / 2 / 0 / auto |
| all-on | hybrid / both-stores / both / int | 4 / 1 / 1 / 2 / 0 / auto |

Auto HO uses the existing experiment policy header. It enables HO only for scheduler 4 with destination enabled. The runner checks the resolved runtime configuration in the resource records. It skips published-ready only if the archive has no scheduler 4 implementation.

The default matrix excludes all-on unless `--all-on` is passed. The default sanitizer subset includes published-scan, candidate-default, lean-ready and all-on if selected. Explicit `--variant` selections also run all selected variants under sanitizers, unless the target selection excludes sanitizers. Sanitizer builds run ASan and UBSan with leak detection, fatal diagnostics and no recovery.

The JSON records input, runtime, compiler source, generated C and executable SHA-256 hashes, command arguments, working directories, exit codes, stdout, stderr, resolved configurations and resource snapshots. Wasm executables include both the JS launcher and Wasm module hashes. The runner stops on the first failure. It writes the partial JSON even if compilation or execution fails. A missing tool or compilation failure is distinct from a semantic mismatch. The runner takes no timing measurements.

## Full matrix evidence

The pinned archive run with `--all-on` passed all eight fixtures. Native and Node Wasm each passed 120 fixture/variant pairs. ASan and UBSan passed 32 pairs. All 544 executions across the 272 pairs matched the expected stdout, and none wrote to stderr. Every profiled teardown passed the resource checks.

Run `python3 experiments/profile-correctness/summarize.py` to check the retained evidence. The verifier requires the exact eight-fixture by 15-variant matrix for native and Wasm plus the 32 sanitizer rows. To check a new full replay, pass the path to its compressed JSON result. Subset replays do not satisfy this full-matrix verifier.

The [compressed results](results/full-results.json.gz) contain 1,155 successful command records and 1,088 resource snapshots. The [compressed run log](results/full-run.log.gz) records each passing pair. Both gzip integrity checks passed. The disposable work directory is `/tmp/rizzo-profile-correctness-full.p6M3hv/work`.

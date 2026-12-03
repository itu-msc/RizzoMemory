# Candidate integration verification

The native valid-case suite and both lean-ready web profiles passed using the pinned compiler and runtime header. No product files or shared web build artifacts were modified.

## Inputs and commands

The source base, working source diff, compiler/test runner hashes and runtime header hashes are in `git-head.txt`, `inputs.patch` and `inputs.sha256`. The compiler and heap header matched the requested SHA-256 values before and after testing.

The archive recipe is `prepare.sh`. The scratch path is in `scratch-path.txt`. The archive contains copies of the working compiler, test runner, changed source files and web dependencies. It uses the existing dependencies, the supplied toolchain environment and Emscripten SDK. It does not build the shared Dune tree.

To replay from the repository root, use a fresh evidence directory:

```bash
M=experiments/continuation-allocation/integration
out="$(mktemp -d /tmp/rizzo-integration-replay.XXXXXX)/evidence"
bash "$M/prepare.sh" "$out"
( set -o noclobber; bash "$M/native.sh" "$out" > "$out/native.log" 2>&1 )
( set -o noclobber; bash "$M/scheduler.sh" "$out" > "$out/scheduler.log" 2>&1 )
( set -o noclobber; bash "$M/web.sh" "$out" > "$out/web.log" 2>&1 )
```

The three verification commands ran concurrently within the scratch archive. Web build arguments, generated-file hashes, preprocessor definitions and complete npm logs are preserved per flag value. The native scheduler logs contain shell traces of the standard runner, and the scripts preserve the exact compiler wrappers.

## Native suite

The existing Alcotest runner passed all 171 selected cases out of 188 listed cases. The selection excluded malformed input and error-diagnostic cases, the invalid random bound test and the division-by-zero folding test. It included the exact Delay fusion metadata backend test and the valid end-to-end, callable and ownership regressions. The Windows case is a no-op on Linux. The ordinary native suite used the default compiler and runtime options, with fusion off.

## Web lean-ready

Both runs used the actual `npm test` script, which builds all application WebAssembly files, builds Vite, runs the Wasm and spreadsheet core tests, and runs Playwright with Chromium. The compiler profile was hybrid reuse, Perceus off, both list optimizations, typed backend off. Runtime flags were scheduler 4, destination 1, higher-order destination 1 via the existing automatic policy header, defer blocks 1, stable tail 2 and channel heads 0.

| Check | Fusion 1 | Fusion 0 |
| --- | --- | --- |
| Wasm smoke | Pass | Pass |
| Spreadsheet core: JS and Wasm, production and counted, 898 batches each across 14 lifetimes | Pass | Pass |
| Playwright browser tests | 35/35 | 35/35 |
| Spreadsheet scheduler export 4 and experiment flags 11: production and counted, 1,798 batches each across 24 lifetimes | Pass | Pass |

The Wasm smoke test passed 20,480 signed updates and 190 list steps across 10 model lifetimes, plus snapshot growth to 1,027 keys, for both builds. The spreadsheet scheduler verification JSONs are byte-identical.

The generated spreadsheet C has four metadata entries, two leaf thunks and their all-owned wrappers. Both builds generated identical C files. The compiler wrapper logged the same pinned executable for all four programs, and the C compiler wrapper passed the selected fusion flag to all Wasm modules. Preprocessor dumps of the spreadsheet host show `RZ_HEAP_DELAY_FUSION=1` and `RZ_DELAY_FUSION_METADATA=1` in the active build; the off build has `RZ_HEAP_DELAY_FUSION=0` and no active metadata definition. Both builds generated distinct Wasm binaries.

The shared web artifact hashes before and after the builds are identical.

## Native scheduler differential

Both flag values passed the standard deterministic scheduler differential in all 27 configurations. Each configuration validated its runtime configuration and matched scan-mode output for its flag value. The destination passing and effect output checks passed in all 27 configurations. The standard channel-head and four stable-tail probes also passed.

The run used the pinned compiler through a scratch Dune-command shim, and the C compiler wrapper supplied `RZ_HEAP_DELAY_FUSION=1` or `0`. The scratch copy of the standard runner omitted only its nested-step rejection section. No seeded sanitizer churn, malformed runtime tests, security reproduction, timing samples, Windows execution or exhaustive path coverage were attempted. The scheduler differential compares each flag value against its own scan baseline; it is not a cross-flag trace equivalence proof.

The replay scripts now require a separate output directory. The documented original results are preserved. The revised path checks were tested without rerunning the compiled suites.

All three verification commands exited with status 0. No verification jobs remain running.

# Root Delay PAP fusion regression

The pinned compiler passed all 16 finite native configurations under ASan,
UBSan and leak detection, and all 16 Node Wasm configurations with Emscripten
assertions. Each matrix covers scheduler 0/4, destination off/on, HO off/on
and fusion off/on. The host checks compiled Rizzo results and ownership. It
does not construct malformed Later, Delay or PAP objects.

The checks include:

- Exact fresh binary PAP thunks and their all-owned wrappers. The runner
  matches the actual thunk entry in each generated root to its certified
  target and requires the wrapper and body to map to the same function.
- Shared Later, Delay and thunk objects retained across a root advance.
  The host reuses the old Later or Delay in another compiled root.
- Managed string captures and argument aliases, repeated list elements
  and three aliased list fields in the result. The host checks pointer
  identity, contents and live reference counts before and after release.
- A returned shared signal. The fusion hits once, but destination
  construction does not hit. Both signal identities survive.
- A seeded effectful argument that draws before the target, and an
  uncertified effectful thunk that draws before both. The host checks
  exact results and the final RNG state.
- OSTAR, an existing callable, an undersaturated PAP and a nested Later
  App. The nested exact thunk is certified but does not fuse.
- The root HO adapter. When destination and HO are enabled, its original
  destination path hits and Delay fusion does not.

The host checks each root result, epoch, inert tick, list integrity and
heap/edge retirement. No sanitizer diagnostics occurred. Across all 32
runs the checked values match. Across each of 16 fusion pairs, signal and
PAP layout sizes and destination counters match. The malloc hook counts
actual malloc requests within each event. Each fusion hit eliminates
exactly one request, and every fallback has identical request counts.
There are 11 hits and 11 eliminated requests per fusion-enabled run,
except with destination and HO both enabled, where there are 10 due to
the excluded adapter.

## Reproduction

Use the pinned compiler executable and the Emscripten 4.0.10 environment.
The runner does not rebuild Dune or time any operation.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 experiments/continuation-allocation/regression/run.py \
  --compiler _build/default/src/bin/main.exe \
  --evidence /tmp/rizzo-delay-regression-reproduction
```

The [report](evidence/report.json) holds source and executable hashes,
compiler metadata, exact command arguments and stdout/stderr for every
build and test, executable hashes, and all per-event comparisons.
[Generated C](evidence/generated.c.gz) is retained verbatim in gzip form.

Compiler SHA-256:
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`.

Uncompressed generated C SHA-256:
`9ade5cfbdbf127101d028bb901adc3f837d281551e95f60cb47b724f5aa7689d`.

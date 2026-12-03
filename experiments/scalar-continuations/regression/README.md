# Source-generated scalar continuation regression

The control uses three pure binary `Int` formulas: addition, subtraction
and multiplication. The original uses `map (formula cap) s`. The runner
generates the clone by replacing those three wrappers with the recursive
signal match. No other Rizzo function changes. Both programs compile
with the pinned compiler at `d6bd48a`. The runner reads the runtime, stdlib
and HO policy header from that local revision, without modifying or
building the product.

## Checks

- Six scenarios supply host `int64_t` values and captures, including
  `INT64_MIN`, `INT64_MAX`, adjacent values, zero, negatives, repeated
  equal values and values outside the signed 32-bit range. Every
  arithmetic operation falls within the signed 64-bit range.
- Eight roots share one channel-backed source. The three candidate
  maps, two generic maps with a shared callback PAP, a managed string
  capture and an effectful map all remain live. A separately retained
  generated callback passes through generic application before and
  after the signal roots retire.
- Each scenario checks its initial heads, seven input events and seven
  unrelated-channel events. The driver checks all eight update flags,
  distinct signal identities and heap-list integrity. It reports exact
  head values, the result of generic callback application, and four
  Rizzo integer equality results per observation.
- Python computes expected values with exact integers, verifies the
  defined signed range and compares every observation byte for byte.
  The effectful control emits two ordered cursor movements at
  initialization and on every source event, but never on an unrelated
  tick. The oracle requires that exact output order and count.
- The driver checks that the heap and scheduler edges retire and the
  managed string and escaped callback each have one independent
  reference after root release. It frees the remaining runtime
  registrations and resets the heap index.
- The runner inspects the actual generated C. Original wrappers
  allocate an all-owned formula PAP and call generic map. Clone
  wrappers directly call the boxed formula and lift a thunk capturing
  the immediate integer. Each clone thunk and its all-owned entry
  target the clone in the certified fusion table. Typed-int builds
  emit raw helpers for exactly the three formula bodies. The retained
  generic, managed and effectful paths remain present in both versions.

## Reproduction

Use the exact pinned executable and Emscripten 4.0.10. The runner
rejects a compiler whose hash differs. It uses disposable scratch
directories for all compilation. It runs no timing.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 experiments/scalar-continuations/regression/run.py \
  --compiler /tmp/rizzo-continuation-fusion-input.0q8iC6/_build/default/src/bin/main.exe \
  --evidence /tmp/rizzo-scalar-regression-reproduction
```

Compiler SHA-256:
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`.

The matrix is 2 source versions × 2 typed modes × 2 platforms ×
2 schedulers × 2 fusion modes. The compiler uses hybrid reuse,
Perceus off, list-performance both. Both schedulers enable destination
construction; scheduler 4 enables deferred blocks, stable tail 2 and
the existing automatic HO policy. Native uses ASan, UBSan and leak
detection. Node Wasm uses Emscripten assertions. All builds use the
existing boxed entry points and generated Rizzo programs.

The evidence directory contains the generated clone, exact oracle,
four gzip-compressed generated C files and a gzip-compressed JSON
report. The report contains the revision and hashes of inputs,
generated code, binaries and outputs, toolchain versions, generated
shape checks, command arguments, exit codes, stdout and stderr.

## Limits

The experiment is a bounded source feasibility check, not a proof of
a general transformation. It does not specialize escaped callbacks,
managed captures, polymorphic formulas or effects. It does not
introduce wrapping signed arithmetic or exercise overflow. Signed
addition, subtraction or multiplication that overflows in C remains
outside the defined domain. Node Wasm does not run ASan or leak
detection here; native runs do. The tests check integer equality and
observable effect order, not callback identity equivalence.

## Result

All 32 rows passed. Every row matched the independent mathematical
oracle, including 90 head observations, 42 source events, 42 idle
events and six post-retirement callback applications. The 16
native rows completed without sanitizer or leak diagnostics.
All 16 Node Wasm rows completed with assertions enabled.
Each fusion-on row recorded 336 hits and each fusion-off row
recorded zero. All rows retired the heap and scheduler edges.

The source clone changed none of the valid behavior observed by
this test. It did change the generated continuation and callback
allocation shape, as intended. This result does not establish
general specialization correctness.

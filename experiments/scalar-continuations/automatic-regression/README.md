# Automatic scalar continuation regression

This test uses the original, unchanged Rizzo source, C host driver and
independent Python integer oracle from the sibling `regression/`
directory. No source clone is generated. The compiler selects the three
map and thunk pairs with `--scalar-continuations int`.

The compiler is pinned by SHA-256:
`1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb`.
The runtime, stdlib and HO policy header come from local revision
`d6bd48ac531411d758e69d03b24de9c312fb5461`. The original regression
manifest still verifies.

## Results

All 32 execution rows passed. The matrix combines scalar continuations
off/int, typed backend off/int, scheduler 0/4, fusion 0/1 and native/Wasm.
Native used GCC 14.2.0 with ASan, UBSan and leak detection. Wasm used
Emscripten 4.0.10 with assertions and Node v24.21.0.

Every row matched the original oracle byte for byte. The six scenarios
check 90 head observations, 42 source events, 42 unrelated events and
six post-retirement applications of the escaped callback. They cover
defined signed 64-bit boundary arithmetic, shared callback ownership,
signal identity, integer equality, managed captures, ordered effects
and heap/edge retirement. Fusion-on rows recorded 336 hits; fusion-off
rows recorded zero. All native rows had empty sanitizer stderr.

The four generated C files show:
- Scalar off retains the three formula PAPs and calls generic map.
- Scalar int emits exactly three continuation maps and three thunks.
  Each wrapper directly calls its clone. Each clone directly calls
  its own boxed formula, and captures the immediate integer instead
  of a formula PAP. Each thunk produces a continuation PAP targeting
  its own clone. The fusion metadata maps each thunk to that clone.
- Typed-int emits the three raw Int helpers. Typed-off emits none,
  even when scalar continuations specialize.
- The setup still calls generic map four times. The shared escaping
  callback, managed label callback and effectful callback remain present.

The compatibility checks passed 56 byte-identical C comparisons
between the old compiler and the new compiler with scalar off.
The original regression fixture covers all four reuse modes, six
Perceus modes and both typed modes. The workbook, simple example,
reuse example and Perceus regression also match in both typed modes
with hybrid reuse and Perceus off. All 18 valid scalar environment
and CLI combinations match their expected explicit mode, including
the default off and both conflicting environment/CLI cases.
The five generic function bodies agree in both typed modes after
resolving renumbered string literals to their actual values.
The typed and final RC dumps are retained in the evidence directory.

## Reproduction

Run with the two pinned compilers and a new evidence directory.
The scripts use temporary build directories and do not build Dune.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 experiments/scalar-continuations/automatic-regression/run.py \
  --compiler _build/default/src/bin/main.exe \
  --evidence /tmp/automatic-regression-evidence
PYTHONDONTWRITEBYTECODE=1 python3 experiments/scalar-continuations/automatic-regression/compat.py \
  --compiler _build/default/src/bin/main.exe \
  --old-compiler /tmp/rizzo-continuation-fusion-input.0q8iC6/_build/default/src/bin/main.exe \
  --evidence /tmp/automatic-regression-evidence
```

The old compiler hash is
`5d7a55fe2a80b4ce675d6b54cb596e7cef0c5def48c15a329997cab21b65b61b`.
Both scripts clear inherited `RIZZO_*` variables, except when explicitly
testing precedence. The execution matrix uses hybrid reuse, Perceus off
and list-performance both. The reported commands contain compiler and
runtime arguments, exit codes, stdout and stderr. The reports include
hashes of the input files, generated code, oracle and execution artifacts.

The test covers only the valid signed arithmetic and ownership cases
in the fixture. It does not establish correctness for arbitrary
programs or undefined arithmetic. No benchmark or timing was run.

# Tail replacement regression

The fixture compiles unchanged Rizzo source twice. Scalar Int emits one
ordinary map clone and its certified thunk, mapped to the borrowed
`rizz_tr_add` formula. Scalar off emits neither the clone nor tail
replacement metadata. The C host uses both compiled programs through
their generated functions.

The matrix combines scalar off/Int, scheduler 0/4, destination disabled/enabled,
Delay fusion disabled/enabled, and tail replacement disabled/enabled, on
native and Node Wasm. Native uses ASan, UBSan and leak detection. Wasm
uses assertions. The oracle compares exact stdout, including normal
release-format `rz_print_box` values, equality results, signed integer
heads, ordered effects and retirement. The replacement hit hook must
record 38 hits per enabled scalar Int row and zero otherwise.

The graph test tracks App, Delay, thunk PAP and Tail lifetimes without
holding extra references during eligible events. A free hook clears its
observation pointers before the underlying storage is freed. A recycled
allocator address therefore cannot pass the identity check. Four
independent trials retain exactly one of the live shells, verify that the
next advance uses a different live shell, and check the retained shell's
refcount and printed graph. After releasing that external reference, the
next eligible advance must retain the entire new graph when enabled.
Idle and equal-value events distinguish notification from value equality.

Five signed boundary cases use two independent scalar dependents of one
source. Both heads are checked against mathematical integer addition;
all arithmetic is defined. A second scenario changes the active upstream
source of a real compiled selected signal, with a scalar dependent and a
further scalar downstream. It checks the live cell identities, head
values, update flags, exact reference counts, subscription keys and masks,
reverse links, heap size, edge counts and final retirement. The selected
cell changes its subscription when it switches, without replacing the
source cell held by its scalar dependent.

The fallback scenarios cover a shared escaped callback, nested Later
applications, an ordinary higher-order adapter returning a signal, an
effectful map and the historical two owners of an identical effectful
Later. The last case requires the separate ordered random draws 269761
and 853505 from seed 1. No malformed runtime values or performance
measurements are involved.

## Results

All 64 execution rows passed. Each of the eight enabled scalar Int rows
recorded 38 replacement hits: eight after the four sharing trials, 20
across the shared-source signed boundary events, and ten in the switch
scenario, including the downstream dependent. The other 56 rows
recorded zero hits. All 133 recorded commands exited successfully with
empty stderr, including 32 native sanitizer runs and 32 Node Wasm runs.

The common stdout oracle SHA-256 is
`20d40c8296230f846f4ed364b9e90b2687e5696d46d5d3783aa290f595ebb5bb`.
The evidence includes the generated scalar-off C and scalar-Int C, the
oracle, and the compressed command and execution report. The manifest
`SHA256SUMS` verifies all seven inputs and evidence files. GCC 14.2.0,
Emscripten 4.0.10 and Node 24.21.0 were used.

## Reproduction

Use the pinned compiler and runtime from the working tree at the time of
the experiment. The runner snapshots the runtime and stdlib, records
their hashes and preserves the actual generated code, all commands,
compiler and execution outputs, and binary hashes in the evidence
directory. It does not rebuild Dune or change product sources.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
python3 experiments/tail-replacement/regression/run.py \
  --compiler _build/default/src/bin/main.exe \
  --evidence /tmp/tail-replacement-regression-evidence
```

Compiler SHA-256:
`26b0f2f71a130812ef7d3ee688b0b32c7e66725bc48378aeba8f52fd5bc94769`.

Runtime heap.h SHA-256:
`5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc`.

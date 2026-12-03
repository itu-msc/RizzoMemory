# Interval activation regression

Base runtime: `89195917385e35cfecf68fab9669f60cf3674eb8`.

Prototype patch: `../prototype/frontier.patch`, SHA-256
`2b49e5b6cb77d1eac8a2135002abc23bae24e843cf3a1575dd89f4354ae2ab0e`.

## Reproduction

Run from repository root:

```sh
experiments/batched-frontier-research/regression/run.sh
experiments/batched-frontier-research/regression/layout.sh > experiments/batched-frontier-research/regression/layout.log 2>&1
```

The driver extracts the approved runtime with `git archive`, applies the prototype patch to a second copy, and leaves product sources unchanged. The generated C, binaries and full traces remain in the directory named in `scratch-path.txt`. `run.log` records commands and compiler hashes. `traces.sha256` records the hashes of all compared traces. The C compiler defaults to `cc`; `RIZZO_COMPILER`, `EMCC`, and `CHURN_STEPS` can override the defaults. The Node Wasm build uses Emscripten's `NODERAWFS` to compare the exact effect bytes: the default Emscripten console buffers the cursor escape sequences until a newline.

## Coverage

- `interval-probe.c` checks 40 configurations of 1,200 live owners over four events each. It derives expected effects, candidate visits, epoch flags and heads independently of the ready index. Both fanout insertion orders are verified against the actual dependency chain. The direct wait cases exercise seed activation. The TAIL, WATCH and wait-plus-TAIL cases exercise notify activation and duplicate marks. The first and later source cases include self-WATCH and an earlier WATCH on an integer source head, which must fail the order predicate before any WATCH head access.
- The directed probe distinguishes a long contiguous interval, a small active set below the gate, multiple active intervals separated by dormant gaps, and scattered isolated blocks. Prototype counters must show actual range repairs, no flush below the gate, gap flushes and short list repairs. It checks that each cache equals its computed subtree minimum at event completion and that deferred-block mode incurs no moves, splits, merges or redistributions.
- Existing `experiments/ready-blocks/block-probe.c` checks 4,511 events, with a separate ordered-list model, actual graph mutation, pending signal retirement and reuse, split, merge and redistribution counts, early and late injected block allocation failures, fallback progress, survivor attachment, and disposal.
- Existing `src/test/scheduler_native.c` checks diamonds, WATCH, switching, reordering, retirement, dense fanout, survivor insertion, and deterministic plus three seeded 20,000-input churn runs. Nested update rejection is tested in native builds.
- Existing `experiments/destination-passing/destination-test.c` checks the generated code's exact ordered effect bytes, heads, destination counters, and staged graph rewire allocation failure.
- `layout-probe.c` compares ready4, first-order shortcut and shortcut-plus-interval structure sizes and offsets in native and Wasm builds. No result depends on timing measurements.

Native uses ASan, UBSan and leak checks. Node Wasm runs the same four core modes and three lean modes. The native-only channel-head configurations check the alternate seed representation. The lean configurations enable deferred blocks, stable tail mode 2 and destination passing with the existing higher-order adapter policy. The ordinary ready4 control disables those options.

## Result

All 40 native probe and mode combinations passed under ASan, UBSan and leak checks. All 28 Node Wasm probe and mode combinations passed. Every comparison to the scan reference was byte-for-byte equal. The ready4 configurations also passed the probe's independent candidate order assertions, including first-source shortcut and interval mode.

The native structure sizes were identical across all three ready4 layouts: 328 bytes per block, 88 bytes per signal, 48 bytes per edge. Wasm reported 168, 88 and 32 bytes respectively. The tested member offsets were identical within each architecture. The ready-block probe reported the same digest `f94ffa36cb7b40c2` for 4,511 events in every build.

No elapsed-time data was collected. No product edits or commits were made.

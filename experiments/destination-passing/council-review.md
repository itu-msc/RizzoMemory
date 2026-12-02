# Destination passing Council review

Scope: the opt-in destination passing experiment at `9ca71aa`, reviewed against `2d910dd`. Astra and Sol reviewed independently. The rubric covers terminal compiler eligibility and ownership, the private slot and reentrancy, evaluation and effect order, shared results and fallback, structural equality, generated C, evidence quality, and formal refinement obligations. No Neon review was requested.

## First review and fixes

Astra scored 8.0/10 and requested changes. Sol scored 8.8/10 with approval and requested stronger regression coverage.

| Finding | Resolution |
| --- | --- |
| A1, recursive forwarding stack growth | Exclude every strongly connected component of the immediate direct-call graph that contains a cycle. This includes self-calls, mutual calls, and nonterminal direct calls. Partial application does not execute a call. The eligibility fixed point cannot include a cyclic function, so the compiler emits its ordinary boxed result path. |
| A2, effect order on switch | Test ordered cursor-output bytes and seeded random values for two controllers after a switch to a shared signal. Both owners still run their continuations independently. |
| A3, formal boundary | State [explicit Lean and C refinement obligations](refinement-obligations.md). No formal verification claim. |
| S1, recursive result handling | Test direct terminal and nonterminal recursion with zero destination hits. Test a higher-order nested re-entry into an eligible function, where exactly the outer call fills the slot. |
| S2, retirement before publication | Test an owned wrapper whose source is released after destination fill. Check the index remains available, the retired source disappears, and no stale edge survives. |
| S3, private slot invariants | Assert a single fill, agreement of the filled flag and private null result, and restored pending context in stats/debug builds. Production timing builds compile these assertions out. |
| S4, revision metadata | Clarify that historical `git_head` in the profile records the starting revision before the experiment commit. Generated C and runtime header hashes identify the code actually measured. Preserve the original evidence. |

### Recursion and stack-use limit

The initial reviewer compiled a direct recursive countdown continuation with GCC 14.2, `-O3`, and an 8 MiB stack. At depth 70,000 the baseline produced `42`, but the destination variant segfaulted. Before the fix the recursive frames were 112 and 128 bytes respectively. After exclusion of direct cycles both flags produce `42` at that depth and GCC reports 112 bytes in both frames. Generated cyclic function bodies no longer contain destination claims or forwarding. A synthetic RC IR test covers mutual and nonterminal call cycles and verifies that creating a partial application does not create an immediate call edge. The frontend rejects the mutual-recursion source fixture used for that check.

There is a remaining resource limitation. In a larger generated regression translation unit, GCC selects different inlining decisions even for a cyclic function whose generated body is now identical with the flag on or off. In an `-O3` ready-block production build the ordinary countdown frame was 80 bytes without destination passing and 112 bytes with it. With an 8 MiB stack, both completed 70,000 calls, but only the baseline completed 80,000 and 100,000 calls. The stats-enabled regression build completed 80,000 with both flags and failed at 100,000 with the destination flag. A separate indirect-call fixture had equal frame sizes with both flags. Direct SCC exclusion removes the extra recursive destination-forwarding work, not the C compiler's whole-translation-unit inlining effects. The experiment remains opt-in; it does not promise equal recursion resource limits or stack safety. A general remedy would require separate work on recursion lowering or C stack/resource bounds rather than tuning a single GCC inlining choice.

## Native verification

The normal suite passed all 185 tests with destination passing off and again with a temporary GCC wrapper enabling it. The scheduler script now exercises all five destination-enabled scheduler modes as well as the seven existing configurations. Its compiled native probes and deterministic traces and nested-update rejection passed. ASan/UBSan and leak detection passed three seeds of 20,000 inputs per configuration. The actual generated return-slot tests exercise pointer-valued heads, successful and failed reset tokens, structural equality, nested allocations and Later arguments, shared returns, direct and higher-order recursion, source retirement, and ordered effects.

```sh
opam exec -- dune runtest --force
opam exec -- bash src/test/run_scheduler_tests.sh
opam exec -- bash src/test/run_scheduler_tests.sh --sanitize
python3 experiments/destination-passing/profile.py --timing-repetitions 0 \
  --cpu 4 --output /tmp/destination-council-counted.json
```

All 24 counted workload/mode comparisons passed after the fixes, with the event counters and digests identical to the recorded timing revision. The generated benchmark C SHA-256 is unchanged (`d4618b020f0dce30723fe2495fda20db1d991ce6c93f71aae48474c21821f4ec`). The preprocessed production C compared byte-identical in the four benchmark configurations after normalizing temporary include paths. The original two timing runs are still the measured evidence, not new timing results. No timed rerun was started while the separate stable-tail lane could be timing. The [verification record](council-verification.json) retains the reviewed source hashes, native digests, browser checks and Wasm artifact hashes.

## Wasm and browser verification

The normal web build and test pipeline ran before and after the fixes with Emscripten 4.0.10 and the existing Playwright Chromium. The destination builds passed the flag to every Emscripten invocation, including all demo hosts and both spreadsheet engines. There were no deployment actions.

| Build | Wasm ABI | Spreadsheet core | Chromium tests | Counted destination hits / attempts |
| --- | --- | --- | ---: | ---: |
| Default | Pass | Pass | 35/35 | 0/0 |
| Scan with destination | Pass | Pass | 35/35 | 400/400 |
| Ready blocks with destination | Pass | Pass | 35/35 | 400/400 |

Each normal run verified 20,480 signed updates, 190 list transitions, and 898 spreadsheet batches per engine. The counted host includes the actual generated counter model and calls the existing `web_start`, `web_step`, and `web_dispose` entry points. It checks every total/doubled value for 100 signed events and zero live signals on disposal. The extended workbook trace ran 2,214 batches across 36 lifetimes per production/counted variant, with identical digest before and after the fixes, and across all three modes:

- Production: `588aec1053381ec83d605ad13e3d966e754ed9ac57842c42d2dd89c24bb5049f`
- Counted: `b4b104877b3e285f737051c9eb1221ca35bd421795f43107fea55fd709977725`

The standard production Wasm and JS artifacts were byte-identical to their pre-Council counterparts. Destination-enabled instrumented spreadsheet artifacts changed because the assertions are active there. No Wasm performance timings were taken.

Reproduce the production test matrix using the existing compiler and web dependencies. `EMCC_CFLAGS` is appended to the Emscripten commands. The recorded runs used a temporary `EMCC` wrapper instead to record every invocation.

```sh
npm --prefix web test
for mode in 0 4; do
  RZ_HEAP_SCHEDULER="$mode" \
    EMCC_CFLAGS="-DRZ_HEAP_SCHEDULER=$mode -DRZ_HEAP_DESTINATION=1" \
    npm --prefix web test
done
```

After generating `web/.build/model.c` with the ordinary web build, the permanent [counted host](wasm-counted-host.c) and [Node checks](wasm-counts.mjs) can be run with:

```sh
results=$(mktemp -d)
for pair in 0-0 0-1 4-1; do
  mode=${pair%-*}; dest=${pair#*-}
  emcc -O2 --no-entry -DRZ_HEAP_STATS -DRZ_HEAP_DESTINATION="$dest" \
    -DRZ_HEAP_SCHEDULER="$mode" -I src/runtime -I web/.build -I web \
    experiments/destination-passing/wasm-counted-host.c \
    -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
    -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
    -sEXPORTED_FUNCTIONS=_web_start,_web_step,_web_total,_web_doubled,_web_list_step,_web_list_snapshot,_web_list_snapshot_data,_web_heap_size,_web_dispose,_destination_attempts,_destination_hits,_scheduler_mode,_destination_mode \
    -o "$results/$pair.mjs"
  node experiments/destination-passing/wasm-counts.mjs "$results/$pair.mjs" "$mode" "$dest"
done
```

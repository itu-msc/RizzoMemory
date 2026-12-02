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

## Council result

Both independent reviewers approved `600f49c` in round two. Astra scored 9.3/10 and Sol 9.1/10. The original recursive-forwarding defect, effect order, retirement coverage, slot checks and refinement documentation were considered resolved. Both reviewers accepted the documented GCC stack resource caveat for this opt-in experiment only. The remaining low-severity findings were addressed without changing production behavior: [a permanent backend RC IR test](../../src/test/test_destination_backend.ml) now covers mutual cycles, nonterminal self-calls, callers of cyclic components, closure creation and acyclic forwarding. All 186 tests passed with the flag off and again with it on. The verification JSON distinguishes the starting revision from the reviewed commit.

Additional counted native checks at `600f49c` passed the destination probe and a 20,000-event ASan/UBSan differential replay in scheduler mode 4 with destination and channel heads, destination and stable tails, and all three enabled together. A separate compiled channel-switch fixture injected one index allocation failure during the staged result's trigger refresh. The index disabled itself, both waiting owners updated exactly once, the replacement channel worked on the next event, and teardown left zero edges. This is one exercised failure path, not a proof of allocation failure equivalence.

The remaining recommendation is unchanged: retain destination passing as an opt-in research mode. The two scores are reviewer judgments, not theorem statements. Neither the Council nor the tests establish a formal C refinement, uniform stack bounds, or timing results for Wasm.

## Further optimization opportunities

### Terminal variable applications

The current compiler only forwards a destination through a terminal direct `RCall`. A terminal `RVarApp` with the same unchanged-result suffix is another candidate, provided saturation, exact-callee claiming, and ordinary fallback are preserved. Dynamic forwarding could reintroduce recursive forwarding, so a general extension needs a bound on dynamic forwarding, such as one extra dynamic hop per root, or a proof that recursive cycles do not accumulate additional continuation state. An unknown or partial callee must still return an ordinary box. The existing SCC exclusion only analyzes direct calls.

A counted [synthetic Rizzo fixture](terminal-call-opportunity.rizz) calls a signal-returning function through a higher-order terminal wrapper on every update. It builds 1,024 independent owners and executes 64 events through `rz_step`. The compiler's current output has a terminal `rz_apply1` that does not take the slot. In a disposable copy of the emitted C, I inserted a claim at this one function's entry and changed just that terminal call to `rz_apply1_destination`. No compiler/runtime branch was broadened in the repository. The [counting host](terminal-call-opportunity.c) checks all heads and updated flags on every event, persistent heap sizes, and cleanup.

| Counted measure | Current | One extra terminal hop |
| --- | ---: | ---: |
| Advances | 65,536 | 65,536 |
| Destination hits | 0 | 65,536 |
| Signal allocations | 65,536 | 0 |
| Total allocation requests | 458,752 | 393,216 |
| Requested bytes | 17,825,792 | 12,058,624 |

The narrowly patched fixture passed ASan and UBSan. This is 14.3% fewer allocation requests and 5,767,168 fewer requested bytes in this constructed workload, not a prediction for arbitrary programs. None of the existing six benchmark cases requires this extension for its staged results. No timing was taken.

Reproduce the fixture using the usual compiler setup:

```sh
results=$(mktemp -d)
opam exec -- dune exec rizzoc -- \
  experiments/destination-passing/terminal-call-opportunity.rizz -o "$results/model"
python3 - "$results" <<'PY'
from pathlib import Path
import sys
d = Path(sys.argv[1])
s = (d / 'model.c').read_text()
entry = 'rz_box_t rizz_destination_apply(size_t _, rz_box_t* args) {\n'
call = 'rz_apply1(rz_unbox_ptr(rizz_f), rizz_x)'
assert s.count(entry) == 1 and s.count(call) == 1
s = s.replace(entry, entry + '    rz_destination_t *rz_dest = rz_destination_claim(rizz_destination_apply);\n')
s = s.replace(call, 'rz_apply1_destination(rz_unbox_ptr(rizz_f), rizz_x, rz_dest)')
(d / 'extended.c').write_text(s)
PY
for model in model extended; do
  cc -O2 -Isrc/runtime -I"$results" -DRZ_HEAP_SCHEDULER=4 \
    -DRZ_HEAP_DESTINATION=1 -DRZ_HEAP_STATS -DMODEL_HEADER="\"$model.c\"" \
    experiments/destination-passing/terminal-call-opportunity.c \
    -o "$results/$model-probe" -lm
  "$results/$model-probe"
done
```

### Residual boxed returns and switch indirection

The existing mixed profile has 256 boxed fresh results left across 35,072 advances. These are nested switch results returned by projection. A safe unique-result transfer could avoid copying their payload references after the advance but would not eliminate the allocations that have already occurred. The measured residual has 256 pointer-valued payload fields, so at most 512 field RC operations and 256 result pointer decrements are removable. This is under 0.1% of the variant's measured pointer RC operations on that case. The more general terminal-call extension has a larger measured opportunity in the higher-order fixture.

Unrestricted thesis §6.5 switch indirection remains invalid for current semantics. The permanent seeded effect-switch test shares a replacement's head on the switch event, then produces two different random values (`977905` and `316867`) and two ordered output effects on the next input. Indirection would execute only one continuation, drop one effect, and make the heads equal. Even a pure-looking continuation may sample other signals at different positions in the same update order. A restricted alias optimization would need to prove equal future values and update epochs at both locations, no observable effect difference, safe source and alias lifetimes, preservation of distinct observable identities where required, and equality under the current runtime comparison rules. No aliasing change was made.

# Continuation lifetimes at the compiler pin

The 1,280-row dense replay executes 13 effective global updates and 16,640 dependent formulas. Each dependent advance allocates five objects, only one of which is temporary within that advance. Each global advance allocates four objects, again with one temporary. The other allocations construct the replacement tail of the existing destination signal. The old tail is unique at entry in this workbook, but the current force protocol transiently shares its Delay and thunk.

This study uses source at `966f97f`, product reference `7f8980f`, and experiment base `922f536`. No product files were edited and no timing was taken.

## Compiler and runtime trace

The source is [signal.rizz](../../../src/stdlib/signal.rizz), lines 7-8 and 19-21. The workbook calls `map (sheet_dependent_value row) global` at [spreadsheet.rizz:16](../../../web/spreadsheet.rizz#L16). The host retains the source for each row at [spreadsheet-host.c:204](../../../web/spreadsheet-host.c#L204).

1. [parser.mly:222-225](../../../src/lib/parser.mly#L222) represents `left |> right` as Later App of Delay of left and right. [lambda_lifting.ml:43-54](../../../src/lib/transforms/lambda_lifting.ml#L43) lifts the delayed body into a function with captured free variables followed by Unit. The lifted closure has no eager evaluation of the body.
2. [rizzoc.ml:186-200,397-425](../../../src/lib/rizzoc.ml#L186) lowers typed source, lifts functions, normalizes, inserts RC, prints final RC, and emits C. [pure_to_rc.ml:55-73](../../../src/lib/transforms/pure_to_rc.ml#L55) turns unsaturated global calls into PAPs and Later App, Tail, Wait and Delay into tagged constructors. The refcount pass treats constructor fields as owned and synthesizes all-owned PAP entries for functions with borrowed parameters at [refcount_insert.ml:54-66,124-141](../../../src/lib/refcount_private/refcount_insert.ml#L54).
3. The regenerated [final RC](final-rc.txt) is exact, apart from removal of terminal color codes. Lines 75-91 contain the wrappers, 160-183 the pure thunk bodies and `mk_sig`, 199-215 `map`, 293-296 the formula, and 323-327 the row callback construction. In particular the thunk consumes its capture and returns a PAP; the wrapper drops only Unit. The map takes owned `f,s`, transfers `s` to Tail, increments `f` for an owned callback application, and transfers the retained `f` to the new thunk. There is no reset or reuse token for these constructors.
4. [backend_c.ml:288-299,516-523,615-632](../../../src/lib/backend_c.ml#L288) fuses the retained callback application and emits allocation calls for the PAPs and constructors. Its destination eligibility check at lines 207-236 and destination emission at 591-600 eliminate the temporary result signal. The regenerated C SHA-256 matches the old [generated C](../../spreadsheet-dense-followup/allocations/generated-spreadsheet.c) exactly. C lines 164-178, 180-191, 341-378, 404-424 and 622-634 are the corresponding code. There is no `RZ_DESTINATION_HO_ADAPTERS` definition in this C, so both measured modes use the ordinary advance path.
5. [heap.h:568-587](../../../src/runtime/heap.h#L568) obtains and retains Delay, forces it, retains the argument Later, releases the old App, advances the argument, then applies the function. At lines 651-658 force retains the thunk and drops its Delay reference before calling it with Unit. [core.h:457-471](../../../src/runtime/core.h#L457) copies captured arguments with an increment and decrements the PAP before invoking its stored all-owned target through the destination helper. [heap.h:404-435](../../../src/runtime/heap.h#L404) installs the resulting head and tail in the original signal. This sequence does not cache force results.

## Classification of counted requests

Sizes are requested Wasm bytes, excluding allocator and profiler overhead. The event counts come from the prior [allocation study](../../spreadsheet-dense-followup/allocations/README.md), not a timing experiment.

| Generated C site | Allocation | Bytes each | Dense count | Lifetime and reuse |
|---|---|---:|---:|---|
| 344, thunk_69 | Temporary PAP, map with callback capture | 32 | 16,640 | Local to advance. RC 1 after force and at application. Consumed before invoking map. Does not escape. Exact elision target. |
| 414, map | Later Tail | 24 | 16,640 | Transfers the owned global signal. Escapes in new App argument. Old Tail dies during argument advance. No reset/reuse token. |
| 416, map | Delay thunk PAP | 32 | 16,640 | Captures the retained row callback. Escapes in Delay. Old thunk dies on old App release. No reuse token. |
| 417, map | Delay | 24 | 16,640 | Owns thunk, escapes in App. Old Delay dies on old App release. Not unique at force. |
| 418, map | Later App | 40 | 16,640 | Installed as destination tail, remains until next advance or retirement. Old App is unique at entry and dies before argument advance. |
| 367, thunk_71 | Temporary PAP, lifted_fun73 with Wait capture | 32 | 13 | Local to advance. RC 1 at application. Consumed before calling target. Does not escape. Same pure shape as map. |
| 374, mk_sig | Delay thunk PAP | 32 | 13 | Captures the existing Wait. Escapes in Delay. Old thunk dies on App release. |
| 375, mk_sig | Delay | 24 | 13 | Owns thunk, escapes in global App. Old Delay dies on App release. |
| 376, mk_sig | Later App | 40 | 13 | Owns Delay and another reference to the same Wait. Escapes as the global destination tail. Old App dies on release. |

The global Wait is allocated once by mk_sig_of_channel at line 383, not once per update. The row callback PAP at line 628 is allocated once per row. It holds immediate row Int, survives every advance through ownership transfer, and is distinct from the freshly allocated temporary map PAP. The global signal has 1,281 owners in this replay: the host and 1,280 dependent Tail objects or their temporarily transferred references.

The old continuation storage dies before the new continuation is constructed. Current RC insertion does not span the runtime advance and the next generated call, so ordinary constructor reuse does not connect these allocation sites. Equal layout/RC at one point does not authorize carrying an old object into a later call, or changing a shared object. The 66,599 escaping replacement requests (1,998,048 bytes) describe the remaining dense allocation work, not an established saving.

## Observed RCs

The following counts come from the new [count probe](probe.py) and [raw histograms](counts.json). Both scan and lean ready4 have identical histograms in all three scenarios. The dense values below occurred on every relevant advance, not only a selected row.

| Point | Map/Tail, 16,640 | Global/Wait, 13 |
|---|---:|---:|
| Old App at advance entry | 1 | 1 |
| Delay before retain | 1 | 1 |
| Argument Later before force | 1 | 2 |
| Delay at force, after retain | 2 | 2 |
| Thunk before retain | 1 | 1 |
| Thunk at actual application, after Delay drop | 2 | 2 |
| Thunk's captured object before application | 1 (callback) | 2 (Wait) |
| Returned temporary PAP | 1 | 1 |
| Its capture immediately after force | 2 | 3 |
| Argument Later just before old App release | 2 | 4 |
| Argument Later immediately after App release | 1 | 2 |
| Temporary PAP after argument advance | 1 | 1 |
| Its capture just before final application | 1 | 1 |
| Callback at map entry / Wait at mk_sig entry | 1 | 1 |

The Tail advance obtains the global signal at RC 1,281, retains it to 1,282, and consumes the Tail, which drops the signal back to 1,281. Map receives that reference and stores it in the new Tail. For Wait, the old App owns two paths to the Wait, one via the thunk capture and one via its argument. Force's temporary PAP adds a third owner. The argument retain adds a fourth. App destruction releases both old paths, the Wait advance drops its argument reference, and the final application passes the remaining captured Wait reference to mk_sig. Mk_sig retains it once to construct the next two paths.

The existing force protocol must treat Delay and thunk as shared at their actual consume sites, despite unique entry values. Neither the global signal nor Wait should be treated as uniquely owned at earlier points. General valid programs may share old App, Delay, thunk, or argument, unlike this workbook. The probe reads live objects only and does not inspect released pointers.

## Target and direct count opportunity

First target: recognize the exact final-RC wrapper and body that consume a single capture, ignore Unit, construct one saturated-on-next-argument PAP and return it unchanged. For map this is thunk_69_ALL_OWNED206 and thunk_69 at C lines 164-170 and 341-345. Its target is the all-owned `rizz_map` with arity two. Limit the initial alternative to the actual Later App advance, not arbitrary Delay/OSTAR forcing. Use the owned capture at the original force point, preserve the release sequence and the argument advance, then call exactly that target with the capture and argument under the original destination claim. No effectful body, partial application, overapplication or generic callable inference qualifies. The same proof shape holds separately for thunk_71 and the all-owned lifted_fun73 wrapper, including Wait aliasing. Both paths must retain a managed capture before releasing its owner and preserve ordinary fallback when the proof does not apply.

For a conservative direct-count estimate, replace the temporary PAP with an owned capture without changing any other retain/release decisions. This eliminates the allocation, the temporary PAP's decrement, and the final application capture copy increment plus destructor decrement. That is three actual RC writes for each fresh one-capture PAP whose capture is a pointer. Dense baseline reconciles exactly: 19 pointer writes per map update and 16 per global update, for `19*16640+16*13 = 316368`. The map's 19 consist of five force-related writes, six writes for argument retain and old App release, three writes to advance Tail, three writes to apply the temporary PAP, and two for the retained callback fallback. Wait replaces the three Tail writes by one Wait drop and has one mk_sig retain rather than two callback writes.

| Lean ready4 replay | JS actual formula calls | Allocator baseline requests/bytes | Map-only eligible requests/bytes | Including global/input thunk requests/bytes |
|---|---:|---:|---:|---:|
| Dense | 16,640 | 83,252 / 2,530,944 | 16,640 / 532,480 | 16,653 / 532,896 |
| Sparse | 224 | 1,624 / 54,656 | 112 / 3,584 | 168 / 5,376 |
| Switch | 160 | 1,312 / 44,800 | 64 / 2,048 | 128 / 4,096 |

Map-only dense count target is 66,612 remaining requests, 1,998,464 bytes, and 266,448 RC writes if no other operations change. Including input thunk gives 66,599 requests, 1,998,048 bytes and 266,409 RC writes. These are derived count targets, not optimized measurements. A unique full-application capture-transfer optimization could remove two RC writes per fresh PAP without removing allocations; that opportunity overlaps the final application pair in the elision estimate. Do not add the savings twice. The earlier retained-capture optimization targets a different pair (33,280 writes at map's callback) and removes no allocation.

Sparse and switch do not execute D formulas. Their map thunks are for left/right formulas (112 and 64), and their input thunks are channel roots (56 and 64). Sync argument Apps, 112 and 96 respectively, return an *existing* continuation PAP (RC 2 immediately after force, RC 1 after App release), not a fresh PAP. The thunk_58 body at RC lines 155-158 increments and returns its borrowed capture, as do the selector thunks. They are not this elision target. Diamond callback partial application and switch clock edges are unrelated allocations. The JS counts are engine computations obtained by the same workbook replay, not estimates from graph size; no JS allocator or RC count is claimed.

Do not infer elapsed-time improvement. The specialized path needs valid-program ownership/effect-order and destination verification, including sharing, non-immediate captures, argument aliases, source switches and non-destination advances.

## Reproduction

Use a new scratch directory with the existing pinned compiler and Emscripten 4.0.10. The script archives runtime, stdlib and workbook from the pin, regenerates C and final RC, checks the C identity, adds read-only RC histograms and formula counters, and builds two disposable Wasm modules. The Node replay checks the initial full workbook, every effective action count, every full workbook after each batch, visible publication, subscription notifications, output hashes and node/attachment retirement. Event histograms exclude setup and teardown. The RC histogram instrumentation neither allocates continuation objects nor modifies RC. No native count run was performed in this study.

```sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
scratch="$(mktemp -d /tmp/rizzo-lifetime-probe.XXXXXX)/archive"
python3 experiments/continuation-allocation/lifetimes/probe.py "$scratch" \
  --compiler /tmp/rizzo-research-candidate-build.RfXRJI/966f97f/_build/default/src/bin/main.exe
node "$scratch/web/replay-lifetimes.mjs" > "$scratch/counts.json"
cmp "$scratch/counts.json" experiments/continuation-allocation/lifetimes/counts.json
cmp "$scratch/final-rc.txt" experiments/continuation-allocation/lifetimes/final-rc.txt
```

Compiler executable SHA-256: `b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`. Generated C SHA-256: `3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8`. All nine scenario hashes and all stats match the prior allocation replay exactly. All scan and lean histograms agree. Histograms are keyed by Later argument tag (1 Wait, 2 Tail, 4 Sync) and stage; 7 marks a generated function entry. Tail source observations include nested Sync argument advances.

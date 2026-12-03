# Tail retention overhead diagnosis at 07cd286

Evidence is in this scratch directory. No repository source, original artifact, or shared build was edited. No timing was run. The original heap header and repository header both hash to 5ffdd298b53f9856aacc1165f0db8758b8fd48dac2b31a1105a11a19af9f39dc. The linked production artifacts are the ones in /tmp/rizzo-tail-automatic.MVgMNq.

## Dynamic counts

run.py instruments first failures in their original short-circuit order, records success, visit, dormant, ticked, and actual argument tag counts, and checks all oracle cells, reset and disposal with the original verify-only driver and actual saved generated counted C. run-production.py repeats that with actual production generated C and counts each source-level generated fusion lookup comparison. There are 72 fixture/mode verifications in each pass (12 fixtures, including two additional valid global-equality fixtures). Both executions agree on every shared counter. Counts exclude setup, reset and disposal. These are native source-control-flow counts, not Wasm executed instructions or elapsed times.

| Rows | Scenario | Ready visits = ticked | Scan visits | Scan dormant | Tail successes | Tail formula misses | Arg Tail | Arg Sync | Arg Wait | Fusion successes with tail on | Fusion misses |
|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
|128|dense|1677|11661|9984|1664|13|1664|0|13|13|0|
|128|sparse|280|53820|53540|0|280|112|112|56|168|112|
|128|switch|224|86112|85888|0|224|64|96|64|128|96|
|128|churn|178|28846|28668|0|178|82|64|32|114|64|
|128|diamond|320|57408|57088|0|320|128|128|64|192|128|
|1280|dense|16653|116493|99840|16640|13|16640|0|13|13|0|
|1280|sparse|280|537660|537380|0|280|112|112|56|168|112|
|1280|switch|224|860256|860032|0|224|64|96|64|128|96|
|1280|churn|180|286982|286802|0|180|84|64|32|116|64|
|1280|diamond|320|573504|573184|0|320|128|128|64|192|128|

All modes agree on visit and tick counts for a given scheduler. Tail attempts exactly equal ticked visits whenever enabled. Every failure is formula == NULL at heap.h:495, never any other guard. Every ticked root has old Int head, unique App/Delay/PAP with exact shape, arity two. All dense certified roots additionally pass every remaining capture and source check. Every fused attempt after an unsuccessful tail attempt repeats the common App/Delay/thunk pointer, layout and arity validation; all of these checks succeed. All source-level fusion rejection is target == NULL. The independent lookup repeats the comparison against the scalar thunk (first case) on every unsuccessful tail attempt.

Fusion on, tail off attempts equal ticked visits; its success counts equal the displayed successes plus the displayed tail successes, failures unchanged. Fusion off has zero fusion attempts; tail counts are identical. HO flag is enabled by ho-auto.h only for ready, but the actual generated workbook C has no RZ_DESTINATION_HO_ADAPTERS or rz_destination_is_adapter. Thus zero HO dispatch and extra adapter checks in these linked artifacts. Other programs can have those checks.

The production-check/counts.json includes counts for the five generated fusion source comparisons. For 1280 with tail on, dense [13,13,13,13,13]; sparse [280,280,280,168,168]; switch [224,224,224,160,160]; churn [180,180,180,96,96]; diamond [320,320,320,192,192]. Dense tail-off [16653,13,13,13,13]. These are source expression evaluation counts, not compiled comparisons (GCC reorders cases).

## Static linked artifacts

static.py parses exact linked code section body sizes, symbol sizes and static call sites with original disassemblies. Native stack subtraction excludes saved registers/return address; total pushes shown. Wasm body size excludes length prefix, includes locals and instructions. Wasm direct and indirect calls are static instruction sites, not dynamic frequencies. Native call total includes indirect. Ready Wasm functions identified by their initial cursor load, call to tick predicate, and scheduler transition paths, and by two call sites in sheet_apply. Scan inlines heap advance inside sheet_apply. Scan native size contains other inlined host logic and different GCC optimization choices, so is not a like-for-like guard size.

| Mode | Native function bytes | Native stack subtraction / saved regs | Native calls (indirect) | Wasm WAT local func ID | Wasm body bytes | Wasm stack subtraction | Wasm direct/indirect calls | Whole Wasm code section bytes |
|---|---:|---|---|---:|---:|---:|---|---:|
|ready-f0-t0|885|48/5|9 (0)|45|1006|128|8/0|52777|
|ready-f0-t1|1407|80/5|10 (0)|47|1597|208|12/1|53623|
|ready-f1-t0|1410|120/6|16 (1)|48|1537|224|14/1|53533|
|ready-f1-t1|1915|120/6|19 (1)|49|2143|256|18/2|54301|
|scan-f1-t0|3749|168/6|57 (1)|42|2552|272|24/1|40328|
|scan-f1-t1|3329|200/6|39 (2)|44|3077|320|27/2|41108|

Ready native rz_heap_advance_current.constprop.0 and ready Wasm function IDs above. In ready-f1-t1 native assembly, 0x6078 is rz_ticked; 0x6090..0x6163 checks through thunk identity, with direct field loads for Delay and thunk; 0x6181 and 0x61c5 call rz_object_get_field only on certified thunk path; 0x628e calls formula directly. Failure path 0x62ee..0x6380 repeats shape/arity validation and 0x638d..0x63c9 compares five thunk identities including scalar again. Wasm WAT function $49 starts line 20178; shape and identity check lines 20220..20398, four calls to field getter $31 in tail proof, with first two before identity (so two additional getter calls on each failed tail check). Fusion path includes two more calls to the same field getter. Native f1 stack subtraction unchanged with tail, Wasm f1 +32 bytes. Wasm ready helper +606 bytes with fusion, +591 without fusion; native +505/+522 bytes. Native scan sheet_apply shrinks 420 bytes while stack grows 32; Wasm scan grows 525 bytes and stack grows 48. No claim of cycle attribution.

## Simplifications ranked

1. Cheapest isolated candidate: move only Tail argument shape rejection before the Delay/PAP traversal once App shape proven. It rejects 13 dense input visits, 168/280 sparse, 160/224 switch, 96/178 (96/180) churn, 192/320 diamond, before the expensive nested shape and lookup. It still has to check the remaining Tail roots (all non-dense failures from nonmatching thunk) and must retain exact uniqueness, capture, source and head checks. Avoid a second field extraction on accepted roots. The extra field load can itself cost on Wasm because rz_object_get_field remains out of line in the linked artifact. Consider direct validated ordinary-field access after exact constructor shape check, not a representation change, or reusing the already-loaded root argument from tick classification if this does not expand dormant work. No benefit established by timing.
2. More complete candidate: share read-only App/Delay/PAP inspection and combined compiler-emitted fused target + retention formula dispatch with fusion enabled, so all rejected control roots avoid the duplicate shape/metadata work. Keep separate flag gates and non-fused retention path. Keep fusion checks after old-head release for non-Int old heads, or otherwise prove cached preflight is still valid after release. For Int heads the release is a no-op, but preserve every current check, including positive PAP RC for fusion versus exactly one for retention. Failed retention must still allow fusion even when uniqueness or source/capture checks fail. Preserve HO adapter exclusion; workbook happens to lack adapters, not general programs. No effectful forcing before the original ownership/drop point. This is a cleaner structural fix for all misses, but larger than early Tail check.
3. Isolate infrequent proof work out of line only after a cheap candidate check. No-inline entire existing guard alone adds one call per tick and does not remove duplicate traversal. Out-of-line remainder after identity/early Tail filter can keep fallback frames smaller; may penalize dense and must be measured later. The linked Wasm shows more stack slots and field getter calls than x86; the static evidence supports trying both layout and common-dispatch changes, not their performance conclusion.

## Source and correctness boundaries

- src/runtime/heap.h:524-537: tick before guard, no guard on dormant visits. 683-713: App tick already walks argument (Tail checks source epoch). Do not move proof ahead of tick.
- heap.h:464-520: old Int head, unique App/Delay/PAP/Tail, pointer/shape/arity/identity, immediate capture, live distinct source with Int head and current epoch. 539-563: transition and old head drop before pure formula. 586-630: original publication, epoch, delta update, notifications, survivor attachment.
- heap.h:398-455: fusion has same prefix but positive PAP RC, and adapter rejection if available. 363-389: separate HO path. 742-762: original advance obtains delayed function then advances argument, returning an owned source. Do not change it on fallback.
- src/lib/rizzoc.ml:429-450: final RC then typed eligibility and scalar specialization. src/lib/typed_backend.ml:13-86: original binding identity, all argument/result types Int, only constants/local integers/known arithmetic or previously eligible calls, excludes recursion, dynamic application, printing or other effects. src/lib/scalar_continuations.ml:68-116 exact borrowed helper wrapper and thunk proof; 119-162 exact map body including drop order and construction; 194-220 records metadata only for successful specialized caller. src/lib/backend_c.ml:406-411,426-450 emits independent compiler annotation and lookups. Actual generated spreadsheet.c:60-74 single tail target and five fusion targets; 588-593 borrowed Int add formula; 769-807 exact thunk/map clone. No generated HO adapter metadata.
- src/runtime/print.h:37-61 and 76-87: release-format constructor, PAP and signal RC visible. Unique four shells, not source, are necessary to reproduce owned graph shape and observable RC. Source shared ownership count remains identical across the completed transition; formula cannot inspect transient ownership, print, evaluate other thunks, or otherwise have effects. core.h:375-384 Int head/capture RC operations are no-ops. Keep prior current-epoch/live/nonself proof; even if tick appears to imply epoch in this exact successful path, do not remove independent proof in this diagnosis.
- Existing experiments/tail-replacement/README.md:63-91 and 145-152 explain shared-shell and effectful fallback tests; the current diagnosis does not rerun them.

Evidence: counts.json, production-check/counts.json, names.json, production-check/names.json, mode-specific verification JSON and command JSON, original linked native.asm / linked.wat / wasm.asm, static.json, scripts. No new timing.

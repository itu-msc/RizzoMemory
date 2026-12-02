# List performance inspection at 739a2c4

## Result

The three reuse policies select the same Cons reset/reuse pair for append, reverse and map. Eager and hybrid also reuse the Nil of map; drop-guided drops the Nil and constructs another. Each drop-enabled Cons attempts a generic transfer with mask 3. Both-stores preserves head slot 0 for append/reverse, not map. Map is polymorphic and higher-order even for the Int fixture. GCC's integer callback already has no RC work on its successful path.

The original Perceus timing reports unique Int map drop/off ratios 1.156 eager and 1.158 guided, despite fewer runtime RC operations. The residual generic transfer helper is a significant cost: the actual linked GCC 14.2 benchmark calls it out of line, with a 44-instruction successful path through kind, pointer, type, refcount, field-count, mask-range and full-transfer checks. The shared path pays the attempted helper and original reset. There is also a much larger map function, different spill/reload and branch layout, and unchanged per-element generic closure application. Int heads already skip generic RC at runtime, unlike managed string heads. These are concrete mechanisms that reduce the optimization's net benefit. The previously observed unique regression cannot be assigned to a single mechanism from assembly and source counts alone; in this build even the selected unique Int map path has fewer instructions with drop. A test of causal hypotheses would require a controlled timing/hardware-counter comparison. No timing was performed here.

## Build and evidence

- Current checkout HEAD: 739a2c4; source tree unchanged. Prebuilt compiler SHA256: 6956f9d229a8716ffbb3f78589405452da63ca403e44accdb43d8198cfd86f37. The existing executable recognizes all current mode flags. Attempting a fresh build failed because opam is not installed/on PATH in this environment. The compiler binary was already present; provenance is its hash, not a fresh-build claim.
- Both original benchmark source compositions reproduced: `perceus-model.rizz` (original Perceus), `model.rizz` (stores); stores source SHA256 b9daa4d55e749000a439912c6ebdfc4303f2596ecc8c92736f54db986ac48f3a matches its recorded baseline.
- Nine variants each, eager/drop-guided/hybrid times off/drop/both-stores. Explicit typed backend off, scheduler 4, destination disabled. GCC Debian 14.2.0-19, x86-64, -std=c11 -O3. Compiled existing timing-driver translation units (including emitted model.c), but **did not run** the timing binaries. This matters because compiling model.c by itself can inline the helper instead, so its assembly is secondary evidence.
- Each directory contains final RC dump, generated C, linked driver disassembly and size listing. Root variant folders use stores fixture; `perceus/<variant>/` uses original Perceus fixture. `static-sizes.md` has exact symbol sizes, disassembled instruction counts and conditional jump counts for all 18 drivers. `static-paths.py` traces selected instructions of eager Perceus map by explicit branch choices. `count.py` and `current-counts.json` contain freshly executed instrumented source-level counts, separate from native disassembly.
- Original model compiler invocation: `_build/default/src/bin/main.exe --reuse-mode eager --perceus drop --typed-backend off --print-ast:rc --overwrite-stdpath src/stdlib /tmp/rizzo-list-performance.bZYDAu/perceus-model.rizz -o /tmp/rizzo-list-performance.bZYDAu/perceus/eager-drop/model`.
- Linked original driver: `gcc -O3 -std=c11 -DRZ_HEAP_SCHEDULER=4 -DRZ_HEAP_DESTINATION=0 -I/tmp/rizzo-list-performance.bZYDAu/perceus/eager-drop -I/tmp/rizzo-list-performance.bZYDAu/perceus -Isrc/runtime experiments/perceus/timing_driver.c -o /tmp/rizzo-list-performance.bZYDAu/perceus/eager-drop/driver -lm`. Use analogous root folders and stores driver for that model. `objdump -dwC -Mintel driver` plus `nm -S --size-sort driver`.
- The count driver used the existing stores bench instrumentation on disposable copied runtime and C, GCC -O2 DP_PROFILE. It ran 72 cases (9 variants x 4 workloads x 2 sharing states). All independent output and shared retained-input checks passed, digests matched across variants.

## Compiler evidence

Source functions: src/stdlib/list.rizz:13-31, experiments/perceus/model.rizz:5-8. Reuse passes: src/lib/refcount_private/refcount_insert.ml:215-221. Immediate pass and RC printing occur before backend drop/store specialization, src/lib/rizzoc.ml:370-388. Backend recognizes contiguous distinct projections/incs ending in reset or drop at src/lib/backend_c.ml:108-135, tracks unchanged same-slot projection and nonescaping token at 139-172, emits guarded specialization at 401-435.

Final RC dump for eager: root eager-off/rc.txt:593-660. In all modes, append takes owned lst1 and borrowed lst2; reverse_acc takes borrowed acc and owned lst; map owns both f and lst. Each Cons has two proj/inc pairs before reset and a matching reuse. The difference between Perceus off and drop is in emitted C, not a new selection in RC. Both-stores' immediate elimination does not monomorphize map. Drop-guided uses ordinary dec and new Ctor0 on map's Nil arm, whereas hybrid and eager reset/reuse it.

Representative original fixture C:
- `perceus/eager-off/model.c:983-1082` ordinary projection/RC/reset/reuse.
- `perceus/eager-drop/model.c:997-1113` helper mask 3 keep_storage=true and original fallback. It reads both fields before helper; both field projections use checked rz_object_get_field.
- `perceus/eager-both-stores/model.c:992-1108` identical transfer plus preserving reuse mask 1 in append and reverse, not map.
- `perceus/eager-drop/model.c:163-176,450-461,1560-1573` map fixtures allocate zero-capture arity-one PAPs and call *the same* rizz_list_map. The lifted all-owned adapter C decrements its argument. Int callback invokes rz_builtin_add with literal 1; GCC removes the seemingly redundant box decrement after the kind check. String callback invokes rz_builtin_string_concat with literal "!".

## Native guards and operations

The linked original benchmark is the primary assembly reference below. All offsets are virtual addresses in the named driver.asm file.

**Cons, off.** Object header layout is num_fields at +0, tag +2, obj_type +3, refcount +4, then 16-byte boxes at +8 and +24. src/runtime/core.h:26-41,66-74,159-181,246-300,375-385. Tag switch checks Nil then Cons, retains invalid-tag match_fail. Each projection checks count > index; the generic RC increment checks kind > 1 and pointer nonnull. Then calls reset, which checks signal type, RC==1 and loops over every field. For a unique ordinary Cons it increments then decrements each pointer child; an immediate head skips both actual RCs. For a shared Cons it increments each pointer child, decrements parent and returns NULL. The parent reset loop does not execute on shared inputs. After recursive transformation, NULL triggers fresh Cons allocation; otherwise resets metadata and writes both boxes. Off map example: eager-off/driver.asm 8ecd-8f2f (tag/count/inc/reset), 8f95-8fb0 (reuse), 9060-9077 (alloc); reset 6840-6893 unique and 6898-68a6 shared, decrement nonzero case 63a0-63ea (the RC decrement does not recurse).

**Drop / both-stores, transfer.** Src/runtime/core.h:304-329. Valid unique path verifies pointer kind, nonnull, ordinary object, RC==1, count <=64, count==64 special case, range of supplied mask, keep_storage and whether mask is all fields. Static nonzero mask is optimized out in linked helper. On count 2/mask 3/keep true the partial-field walk and free do not run. GCC did not fold generic mask arithmetic or keep_storage although this call site has constants. The linked helper is rz_perceus_try_drop.isra.0, 287 bytes, 84 static instructions including internal alignment, 17 conditional jumps; example eager-drop/driver.asm 7180-729f. Unique path 7180-719e -> 71b0-71f1 -> 7200-7205 -> 71a2-71af: 44 executed-path instructions under the stated branch choices, eight conditional jumps and one unconditional jump. Shared normal path takes 71ba -> 71a2 and has 24 instructions. This includes helper prologue/epilogue. For shared, the fallback retains the original box kind/null checks, pointer child increments, reset type+RC checks, parent decrement and allocation; no RC savings. Map's call/test/branch at 8cfe-8d05. Fallback 8d0b-8d34. Successful path 8e00-8e0f. Recursive call and reuse/alloc are still present. The tag and field-bound checks remain in both paths. For the standalone model.o build GCC can instead specialize inline; e.g. root eager-both-stores/model.asm: rizz_list_map 456c-4581, 46a0-46b7. Do not conflate with benchmark TU.

**Append**: Drop removes all child RC along unique Cons; borrowed second list is incremented at Nil return, first Nil decremented. Eager-drop linked assembly a431-a46f helper and bound tests; a475-a497 fallback; a558-a576 starts success. Shared always runs original fallback and alloc. Both-stores unique success a5f0 onward; post-recursion postreset preserving rechecks object type, RC, num_fields, tag (a55e-a568, a638-a64d) even when prior transfer succeeded. On exact Cons skips head and metadata writes in this particular linked GCC output, joins tail-only store at a591-a597. Nonexact ordinary token path writes metadata and both fields (a56e-a597); NULL (a555-a558 taken) calls ctor. New guarded code sometimes forces out-of-line field projection (a499 rz_object_get_field.constprop.1), rather than both field bounds inline. Metadata elision in native assembly is a GCC optimization, not attributed to source counter.

**Reverse**: Keeps borrowed accumulator, so each Cons increments accumulator when handing it off to the new Cons, recursive call retains it, then decrements the newly allocated/reused Cons when returning. This leaves real RC work, and prevents tail-call conversion despite the source being tail-recursive. Both-stores eager a7c4 field helper, a80b transfer call, fallback a818-a845; unique a960-a988 accumulator increment and jumps past NULL test into preserving layout checks (a880-a88a, a990-a9a4). Exact layout skips head/metadata and writes tail at a8b2-a8c2; recursive call a8f1, decrement a8ff. Shared takes a87a alloc path a9d8-aa0b, with both fields written. The initial Nil accumulator is allocated and decremented by list_reverse wrapper; terminal input Nil dec and accumulator inc remain.

**Map**: f is a heap PAP; each Cons increments it, rz_apply1 decrements it and calls function pointer indirectly. Core.h:450-488 uses arity vs captured count, dynamic alloca for argument array, captured argument copy/RC loop (zero iterations here), decrements function, indirect call. Linked eager-drop 6870-6941, f inc 8e0b. The integer adapter successful path 6a00-6a12: kind check, add 1 via lea, return INT box, no RC or allocation. Only seven machine instructions on this path. String concat builtins.h:661-671 allocates a string, copies payloads and adapter drops old managed string. Thus Int map removes only the tail inc/dec pair per Cons, whereas string map removes both head and tail pairs. Both maps still pay closure and recursion overhead. Every resulting head and tail is replaced, so both-stores emits no masked reuse. For shared map, every Cons allocates and retains original head/tail by increment; the old parent decrement is the only parent RC. Fresh map wrapper allocation occurs once per traversal, not per node.

## Counts versus assembly

Current counts for 64 input Cons nodes, excluding setup/check/teardown. Values below are measured instrumented source operations, not retired instructions or hardware stores. Eager and hybrid match exactly. Drop-guided differs only by one extra raw pointer RC, allocation and free in unique map due to Nil. All modes match workload digests.

| Case | raw pointer RC off | drop | both-stores | generated immediate RC off/drop | payload writes off/drop/both-stores |
|---|---:|---:|---:|---:|---|
| append unique | 258 | 2 | 2 | 0/0 | 128/128/64 |
| append shared | 194 | 194 | 194 | 0/0 | 128/128/128 |
| reverse unique | 387 | 131 | 131 | 0/0 | 128/128/64 |
| reverse shared | 323 | 323 | 323 | 0/0 | 128/128/128 |
| Int map unique | 257 | 129 | 129 | 128/64 | 128/128/128 |
| Int map shared | 258 | 258 | 258 | 128/128 | 128/128/128 |
| string map unique | 449 | 193 | 193 | 0/0 | 128/128/128 |
| string map shared | 386 | 386 | 386 | 0/0 | 128/128/128 |

All unique drop/both-stores cases hit 64 specialized resets, all shared cases hit 64 shared fallbacks. No allocation delta for Perceus modes. Both-stores hits 64 unchanged fields in unique append and reverse; no hits elsewhere. Original Perceus README:187-206 gives corresponding guided counts (258 to 130 Int map; 450 to 194 string map). Previous timing ratios at README:295-316, stores README:279-292, are historical only.

Static symbol sizes, original benchmark linked translation unit, bytes (see static-sizes.md for instruction/conditional branch counts and stores fixture too):

| Policy | mode | append | reverse_acc | map |
|---|---|---:|---:|---:|
| eager | off | 429 | 538 | 520 |
| eager | drop | 540 | 615 | 671 |
| eager | both-stores | 619 | 685 | 671 |
| drop-guided | off | 473 | 593 | 535 |
| drop-guided | drop | 584 | 674 | 687 |
| drop-guided | both-stores | 604 | 663 | 648 |
| hybrid | off | 429 | 538 | 520 |
| hybrid | drop | 540 | 615 | 671 |
| hybrid | both-stores | 604 | 663 | 671 |

Static path trace, original eager fixture (script static-paths.py). Counts only one Cons activation including its own call instructions plus reset/helper and simple nonzero raw-decrement paths. Excludes recursive callee, apply1 body, callback, shared allocation body and base case. Assumes correct tag/shape, nonnull arguments and children, heap pointer heads in string case, immediate heads in Int case. Not a hardware measurement. Conditional jump totals count branch instructions, not mispredictions.

| case | off instructions | drop instructions | off conditional jumps | drop conditional jumps |
|---|---:|---:|---:|---:|
| unique Int map | 129 | 119 | 20 | 16 |
| unique string map | 151 | 119 | 24 | 16 |
| shared Int map | 110 | 142 | 14 | 18 |
| shared string map | 113 | 145 | 15 | 19 |

The integer unique path thus saves only 10 selected instructions, not 128 calls' worth of work divided by 64. String map saves 32 selected instructions. Off integer adapter's decrement disappears in native code; source instrumentation overstates that work. Both-stores produces identical map C within a reuse policy; assembly changes across whole-program modes and fixtures even when local source is the same. For example, original eager drop map 671 bytes versus guided both-stores 648, and stores fixture eager drop map 657 bytes. This is evidence of GCC's whole-program inlining/layout choices, not measured performance. Unique Int regression is consistent with the narrow savings, retained out-of-line guard/closures and code layout; it is not explained by a larger count of executed instructions on this selected current path.

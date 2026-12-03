# Continuation allocation investigation

This local branch starts at `922f536`, the dense spreadsheet
follow-up. The recommended product candidate `7f8980f` and
all earlier reports remain unchanged.

The prior dense replay has 13 effective global writes and
16,640 dependent formula evaluations in both engines.
Compiled Rizzo issues five allocations and 152 requested
bytes per dependent update: a temporary PAP, Later Tail,
Delay-thunk PAP, Delay and Later App. The global input
continuation issues four allocations and 128 bytes per
update. The event totals are 83,252 allocations,
2,530,944 requested bytes and 316,368 actual RC mutations.
Destination passing already avoids all temporary result
signal allocations in this replay.

The strongest narrow candidate is the temporary saturated-on-
next-argument PAP returned by an exact pure Delay thunk.
It accounts for 16,640 map allocations and 13 global input
continuation allocations. The other four objects in the map
continuation are retained in the next tail. The investigation
requires a final RC proof and a measured native/Wasm comparison,
not a speculative rewrite of shared Delay or Later objects.

## Lifetime evidence and selected proof

The [lifetime report](lifetimes/README.md) reproduces the exact
generated C and [final RC](lifetimes/final-rc.txt). It traces
the parser's Later/Delay lowering, lambda lifting, ANF,
partial application construction, all-owned wrapper insertion
and backend emission. Dynamic histograms show the old App is
unique at entry in this workbook, but the Delay and thunk both
have RC 2 at their actual force/application sites. The fresh
result PAP is unique and cannot escape before saturation.
The other objects construct the next tail and are retained.

The predicted fused dense count reduction, including the
global input thunk, is 16,653 allocations, 532,896 requested
bytes, and 49,959 RC mutations. Sparse and switch also execute
eligible map/input thunks. Thunks returning an existing
borrowed continuation rather than a fresh one-capture PAP
are not eligible. No speedup follows from those count
predictions alone.

The prototype certifies exact final RC leaves with two
parameters, one partial application of an exact arity-two
generated function using the first parameter, and immediate
return of the fresh binding. Exact direct wrappers can pass
both parameters unchanged and optionally decrement Unit
before return. A fixed point excludes wrapper cycles.
The runtime supplies immediate RZ_UNIT, and the final RC
partial application target already has the all-owned ABI.
The metadata maps exact function pointers; no name-based
target inference or new object layout is used.

At the root only, an opt-in guard validates the exact ordinary
Later App/Delay/PAP shape and the compiler-marked target.
It retains the Delay, retains the thunk and consumes the
Delay reference, acquires the capture and consumes the thunk,
then retains the argument Later and consumes the root App.
Argument advancement occurs at the same point as before.
The owned capture is kept directly across that advance,
rather than stored in an allocated temporary PAP. The same
target receives the owned capture and owned argument via the
existing boxed call or exact destination dispatcher. No
pointer into a consumed shell survives. If the existing
root HO adapter would forward the target, or any guard
fails, it uses the original path before any ownership
changes. OSTAR and ordinary recursive advancement stay
unchanged.

The opt-in runtime macro is RZ_HEAP_DELAY_FUSION, off by
default. The generated metadata is guarded before runtime
inclusion. The finite successful valid-program argument does
not promise allocation-exhaustion equivalence or allocator
debug trace identity.

The implementation changes `src/lib/backend_c.ml` and
`src/runtime/heap.h`. The backend test checks accepted exact
leaves and wrappers, as well as rejected bindings, arities,
extra operations and cycles. At the pinned spreadsheet settings,
the compiler emits four entries: two leaf thunks and their
all-owned wrappers. Flag-off preprocessing preserves ordinary
code apart from diagnostic file and line positions. The runtime
has no new object fields, scheduler state or public statistics.

## Measured allocation differential

The [count study](counts/README.md) compares the same new generated
C with fusion off and on. All 80 case pairs across native and Wasm
match the independent workbook oracle. This covers scan, ready4,
delta and ready4 without destination passing. The pinned product
compiler reproduces the previous event counts.

| Large workbook replay | Fused roots | Requests saved | Requested bytes saved | RC mutations saved |
|---|---:|---:|---:|---:|
| Dense | 16,653 | 16,653 | 532,896 | 49,959 |
| Sparse | 168 | 168 | 5,376 | 504 |
| Switch | 128 | 128 | 4,096 | 384 |
| Churn | 116 | 116 | 3,712 | 348 |
| Diamond | 192 | 192 | 6,144 | 576 |

Dense ready4 requests fall from 83,252 to 66,599 (20.0%),
requested bytes from 2,530,944 to 1,998,048 (21.1%), PAP
allocations from 33,306 to 16,653 (50.0%), and RC mutations
from 316,368 to 266,409 (15.8%). Each dependent formula
update now requires four instead of five allocations; the
13 input updates require three instead of four. No other
allocation site changes. The destination hits and scheduler
counters remain identical. The same exact savings hold with
destination passing disabled.

## Performance

The [timing report](results/results.md) retains both runs and raw evidence.
Two serial runs use 21 warm samples per case after three
preconditioning replays. The second reverses the mode order.
Native measures the actual host apply call. Node and Chromium
measure the same workbook trace as the matched JS engine.
Core excludes Wasm packing and projection; browser total
includes the existing synchronous rendering path. These
are ratios of medians, not paired ratios or isolated cycle
costs.

| Large dense core | First off / on, ms | Reverse off / on, ms | On/off first / reverse |
|---|---:|---:|---:|
| Native ready4, same new compiler | 2.00749 / 1.57491 | 2.01326 / 1.65285 | 0.785 / 0.821 |
| Node ready4, same new compiler | 3.11132 / 2.71422 | 3.22794 / 2.79572 | 0.872 / 0.866 |
| Chromium ready4, same new compiler | 3.235 / 2.880 | 3.305 / 2.690 | 0.890 / 0.814 |

The dense improvement holds across all three targets and
both runs. The counts attribute it to eliminating the temporary
PAP and its associated ownership operations. They do not
separate the time saved by each operation.

Fusion delta has the lowest large Node dense core median
in both blocks (2.48820 ms and 2.55418 ms). Matched JS is
0.25230 ms and 0.26279 ms, so the remaining gap is 9.862x
and 9.719x. In Chromium, fusion delta takes 2.660 ms and
2.715 ms against its bundled JS controls at 0.135 ms and
0.155 ms. The engine remains substantially slower than JS
on actual dense fanout. The ready4 total browser medians
also fall, from 3.325 to 2.960 ms and from 3.410 to 2.780 ms.

The smaller improvements are not uniform. Large sparse
ready4 core falls by about 4% in Node, but small sparse
Chromium ready4 increases 11.8% and 15.0% in the two blocks.
Native small-case medians vary between the blocks. Scan
still performs dormant visits in large sparse workloads.
Scan and delta compare against their historical compiled
controls. Their disabled binaries from the new compiler
have matching generated C with their enabled variants,
but different Wasm hashes from the historical controls.
The ready4 explicit disabled build is the clean same-source
timing reference.

## Verification and decision

The [focused regression](regression/README.md) passes
16 native ASan/UBSan/leak configurations and 16 Node Wasm
configurations. It checks shared Later, Delay and PAP ownership,
managed captures and aliases, effects, shared result signals,
ordinary nested advances and the active HO adapter fallback.
The [integration checks](integration/README.md) pass 171
selected ordinary native tests, 27 scheduler configurations
for each fusion flag, and two actual lean-ready web suites
with 35 browser tests each. These are finite valid-program
checks, not a general refinement proof.

Retain the independently switchable optimization on this
local experiment branch. Its dense count and speed gains
justify further opt-in testing, but do not establish a
universal default. Keep the existing product candidate and
its lean-ready recommendation unchanged. The remaining
continuation allocations escape into the next destination tail.
Their reuse would need a separate ownership/lifetime proof;
the present experiment does not carry pointers to old freed
objects across an advance.

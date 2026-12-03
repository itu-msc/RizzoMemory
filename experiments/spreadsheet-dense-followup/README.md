# Dense spreadsheet follow-up

This local branch starts at `7df0527`, the completed web evaluation.
Its product source is `7f8980f` and the compiler pin is `966f97f`.
The prior raw evidence and candidate branch remain unchanged.

The matched spreadsheet benchmark uses the same fixed 1,280-row
workbook and 96-cell projection for both JS and compiled engines.
The earlier production browser medians for dense outer replay
were 3.600 ms published scan, 4.135 ms published ready, 3.550 ms
lean ready and 0.220 ms paired JS. The instrumented frontend's
dense lean core was 3.360 ms and synchronous DOM work 0.085 ms.
The corresponding JS core and DOM medians were 0.155 and 0.070 ms.
The remaining dense gap is therefore predominantly engine work
in this workbook. The graph's actual update fanout, scheduling,
allocation and ownership costs need attribution before another
optimization is proposed.

The follow-up compares candidate modes at identical inputs.
Only narrow alternatives with valid-program ownership,
retirement and effect-order arguments will be tested. It uses
actual emitted C and the unchanged host interfaces. It retains
the previous benchmark setup and does not change deployed code.

## Scheduler diagnosis

The [counted scheduler study](scheduler/README.md) confirms that
the 12 dense batches execute 13 effective global writes. Each
visits the one global signal and 1,280 D formulas. There are
16,640 formula computations in both JS and Rizzo. Scan visits
116,493 heap nodes; lean ready visits 16,653. Lean already
avoids dense edge churn, temporary block moves and generic
clock collection. Its remaining per-replay counts include
242,827 order steps, 74,672 ready-tree steps and 33,306
singleton descriptor node inspections.

The first-node shortcut is the selected scheduler alternative.
The global root is first in the linked live heap for every
dense event. A first linked node precedes every other live
node, so testing pointer identity rejects self-notification
without querying the ready tree for each dependent. The
notification path keeps the original order comparison when
the source is not first. The counted prototype removes all
242,827 dense order steps with identical other scheduler
counters and workload outputs. The ordinary scheduler and
effect/differential tests will test this local proof before
any timing conclusion. The shortcut does not eliminate
actual formula evaluation or continuation allocation.

## Allocation and RC diagnosis

The [allocation study](allocations/README.md) uses the actual
generated spreadsheet C and event-region allocation prefix
profiler. For dense, the 16,640 formula evaluations issue
83,252 allocations for 2,530,944 requested bytes and 316,368
actual RC mutations. All 16,653 advances hit their destinations;
there are no temporary result signals. Candidate scan with
destination, ready4 and lean ready4 have the same counts.
Sparse is 1,624 allocations and 6,664 RC writes for 224
formula calls. Switch has 1,312 lean allocations and 5,248
RC writes for 160 formula calls. The 32 extra switch requests
relative to scan are subscription edges that are also unlinked.

The map callback for D formulas is a retained arity-two
one-field PAP whose capture holds the row number. The existing
zero-capture retained unary fast path cannot accept it. Each
of the 16,640 dense calls enters the generic application after
an extra increment of the callable and decrements it again.
Extending the retained path to a saturated one-capture PAP can
remove those 33,280 mutations without changing the all-owned
ABI. The new path must acquire the captured value before
calling the same function, including for non-immediate captures,
and preserve the original fallback for every other shape.
It does not remove allocations. This is the second selected
alternative.

The next larger allocation opportunity is the pure Delay thunk
that creates the temporary saturated-on-next-argument map PAP:
16,640 allocations and 532,480 requested bytes. Eliminating it
needs a distinct compiler provenance and effect-order proof
across forcing and argument advancement, especially because
the Delay objects are not unique at the force site. This is
outside the two scoped experiments in this branch. No claim
is made that the two selected alternatives close the JS gap.

## Verification and serial timing

Both isolated runtime alternatives use identical generated C
and the original model/host/rendering path. The
[first-node report](front-order/README.md) records native and
Wasm counts, 40 native scenario/build and 10 extra-export Wasm
comparisons, plus 18 sanitizer scheduler configurations with deterministic and
three 20,000-event churn traces, effect order and retirement.
The [retained-capture report](retained-capture/README.md)
records the exact RC reduction to 283,088, unchanged requests
and bytes, 60 sanitized workbook lifetimes, eight native
and eight Node Wasm callback configurations, and browser
checks on all three modes. Unique/shared managed captures,
aliasing and partial fallback are included. Setup script
failures are distinguished from passing model checks in
those reports.

The common baseline runner combines the exact independently
verified module manifests, with the merged verification
report retained at
[baseline/verification-combined.json.gz](baseline/verification-combined.json.gz).
The combined report contains the same oracle digest and
artifact identities for duplicate modes. The focus timing
uses 21 warm samples after three preconditioning replays.
Node rotates all 12 selected engine positions; browser pairs
JS and Wasm within each bundle, and runs the bundles serially.
The reverse-labelled dense repeat changes bundle order; it is not an exact reversal. These are
ratios of medians, not paired measurements between distinct
Wasm builds.

The [timing results](results/README.md) include both workbook
sizes and the local/sparse, switch, churn and diamond controls.
For the 1,280-row dense replay, the core medians/ratios are:

| Mode or change | Node core ms | Node ratio to named reference | Browser fixed ratio | Browser reverse ratio |
|---|---:|---:|---:|---:|
| JS | 0.2518 | reference | reference | reference |
| Lean scan | 3.1134 | 0.9316 vs default scan | 0.9117 | Not repeated |
| Lean ready | 3.1292 | 1.0051 vs lean scan | 0.9969 | 1.1032 |
| Lean delta | 2.7894 | 0.8914 vs lean ready | 0.9592 | 0.9371 |
| Front-order, ready | 2.8977 | 0.9260 vs lean ready | 0.9655 | 0.9264 |
| Retained capture, scan | 3.0016 | 0.9641 vs lean scan | 0.9016 | 0.9949 |
| Retained capture, ready | 3.1117 | 0.9944 vs lean ready | 1.0768 | 0.9755 |

The first-node shortcut removes the measured tree-order cost
and improves the dense median in Node and both browser
orders. Its fixed-browser sparse core median rises by 15.8%,
and its fixed-browser dense p95 is worse than baseline.
This is a small absolute sparse time but a genuine adverse
control. Retained capture saves exactly 33,280 RC mutations;
it does not establish a consistent elapsed-time improvement
on the large ready workload. Scan's dense browser result
also varies by run order. Counts identify the eliminated
operations, not their exclusive cycle cost.

Lean delta has the best large Node dense result and the
lowest Node control core medians among indexed modes, but increases
small dense Node core by 3.8% versus lean ready. Delta is a
pre-existing candidate scheduler mode, not a new optimization.
It is 11.079 times slower than matched JS in large dense Node
core. The best browser core median remains roughly 18 to 19
times matched JS. The phase reports independently confirm that
the dense gap is core work, not the 96-cell DOM projection.

Keep both experimental patches and the retained-capture
negative result local. Front-order warrants a longer
cross-workload opt-in evaluation, not a universal default
change. Delta is worth keeping as an independent measured
control. The remaining major opportunity is the actual
continuation allocation and ownership work, not additional
unproven queue heuristics or bridge changes. No product
integration occurred. No measurements of browser paint,
arbitrary formula graphs, or broad semantic refinement are
claimed.

The timing inputs and reports are preserved in [results/](results/).
The front-order replay accepts a new output directory through
FRONT_ORDER_OUTPUT; the syntax and existing-directory refusal
were checked after updating the replay paths. The recorded
full executions used the original paths. No full replay with
the revised arguments was performed.

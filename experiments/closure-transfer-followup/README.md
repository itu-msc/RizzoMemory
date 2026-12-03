# Consumed closure transfer follow-up

The local branch starts at thesis audit `33bb49f`. The reviewed
product candidate `7f8980f` is unchanged. The prior experiment
transferred owned captures of a consumed unique closure without
changing the boxed ABI. Its dense managed-list result regressed
under default settings despite fewer RC mutations.

## Diagnose the prior regression

The original generated C and retained histograms identify these
application frequencies for each active managed-list update.

| Application | Capture shape | Default | Lean ready |
|---|---|---:|---:|
| Shared map callback | Empty | 4 | 0 |
| Shared fold partial application | Empty | 4 | 0 |
| Unique saturated fold intermediate | One integer | 4 | 0 |
| Shared delayed thunk | Three, one pointer | 1 | 1 |
| Unique outer adapter | One pointer | 1 | 0 |
| Unique inner maker | Three, one pointer | 1 | 1 |
| Total | | 15 | 2 |

Default setup adds another 12 applications per list. The full dense
default lifetime has 397,312 unique and 598,016 shared applications.
Lean has 65,536 of each. Default transfer saves 659,456 actual RC
mutations; lean saves 196,608.

The emitted default C at
`/tmp/rizzo-owned-count.RLtZQq/default-ho/model.c:428-431,462-464`
uses an increment and ordinary boxed application for list map and
fold. The intermediate fold PAP captures an integer. The lean model
at `lean-ho/model.c:440,485` takes the retained exact callback helpers,
rather than the generic application routine. Root-only HO bypasses
the outer adapter's ordinary application, but retains its capture
increment and adapter decrement. It does not itself implement unique
capture transfer. These facts separate callback fusion from HO
forwarding; list-both also enables independent constructor transfer.

The linked default O3 application helper shrinks under blanket
transfer (2,048 to 1,524 bytes); the lean destination helper grows
(478 to 651 bytes). A code-size increase is therefore not a sufficient
explanation for the default regression. The default transfer binary
loads refcount on entry, compares it on shared empty saturated calls,
spills it across the partial allocation, and uses a copy loop for
the unique saturated one-integer capture. The latter path saves only
the shell decrement, not child pointer mutations. Those changes plus
the much larger call count are plausible explanations, not a measured
instruction-level causal attribution.

The candidate's all-owned function ABI, delayed-function order and
root destination protocol remain out of scope for changes. The
experiment tests narrower eligibility paths against the exact existing
generic application and previous blanket transfer. Unique ownership
cannot be inferred from an Owned parameter. A fresh nonescaping PAP
or an explicit retained reference needs a local proof.

## Static classification

An independent regeneration of final RC and C matched the four
archived default/lean dashboard and managed-list models byte for
byte. Managed list map and fold explicitly retain their callable.
The existing retained callback helpers therefore already provide
the proof needed for a known-shared first fallback application:
they increment their retained callable before consuming a
reference. The second application of a generic binary fallback can
saturate the first callable and return an existing closure, so it
has no general uniqueness proof.

Dashboard map, scan and merge already use retained helpers.
The first application in map2 has another live reference in its
continuation PAP; the second is unknown. The generic dh_apply,
dh_adjust and dh_consume adapters have Owned parameters, not a
uniqueness proof. Neither representative lean model directly
consumes a fresh, nonescaping local PAP at a generic application
site. An independent disposable typed Rizzo control demonstrated
adjacent creation and consumption, including managed captures,
but it did not establish prevalence in the measured applications.

The regenerated evidence was retained under
`/tmp/rizzo-ownership-analysis.PR7idC`:
`lean-ho.rc.txt:219` and `lean-ho.c:440` (list callback),
`lean-app.rc.txt:858` and `lean-app.c:1566` (map2),
`lean-ho.c:567` (unknown owned parameter), and
`local-proof.rc.txt:59` (fresh PAP control).

The existing retained wrappers are a narrower classification
boundary than a new analysis in the language compiler. A
nonempty-capture guard also has strong count evidence: none of
the dense default/lean dashboard and managed-list rows has a
unique empty callable, while the dense default dashboard and
managed-list rows have 652,288 and 532,480 shared empty calls,
respectively. Excluding empty captures retains their prior RC
savings. The experiment measures such runtime alternatives;
no compiler ownership pass is justified by these sites.

## Counted factor experiment

The [matrix report](matrix/README.md) reproduces the prior blanket
transfer and compares captured-only transfer with a retained
known-shared fallback. Captured-only omits the uniqueness read for
empty closures and separates copy-only and increment-and-copy loops.
Retained bypass passes the known-shared fact only at the first
fallback, after the existing increment. Neither variant infers
uniqueness from a function parameter or changes its layout.

All 272 count executions matched independent workload oracles
and the exact ownership predictions. Allocation counts and bytes
are unchanged. The captured-only design retains every measured
workload saving, except the separate arity control with one
unique empty callable, where it retains all child savings but
loses one shell mutation saving.

For dense managed lists, ready with list off saves 462,848
actual mutations; callback-only saves 196,608 and transfer-only
still saves 462,848. Ready both without HO saves 393,216 and
with HO saves 196,608. Thus callback fusion removes much of the
transfer opportunity; list constructor transfer changes the
baseline count independently. The retained bypass has no
opportunity on this dense lean managed-list path. It avoids
33,024 known-shared checks in dense dashboard, 57,856 in the
heavy-list workload and 131,072 in the repeated shared-only
pure control. It cannot affect default generated code that does
not call the retained helpers, although changing common helper
code can affect C optimization.

The [raw count evidence](matrix/counts.json.gz) and
[count table](matrix/counts.csv) preserve these factors separately.

## Outcome

The [sanitizer and Wasm verification](verification/README.md)
passed all 224 executions. The additional ordinary fixture checks
show that captured-only intentionally loses one shell decrement
saving for each unique empty application. The retained fallback's
known-shared assertion passed. Fresh and shared return destination
paths are both exercised.

The [timing report](performance.md) compares 1,584 adjacent pairs.
Captured-only keeps the real RC wins but does not remove the
default managed-list regression. It is close to blanket transfer
on major lean-ready workloads. The retained bypass does not
produce a material incremental improvement in the shared-only
control. Keep both alternatives as documented experiments and
keep the recommended candidate unchanged. No compiler analysis,
product integration, representation change, or default change
is justified by this evidence.

The regenerated C and final RC text are archived in
[diagnosis/emitted-source.tar.gz](diagnosis/emitted-source.tar.gz),
with source hashes and linked symbol/disassembly evidence in
the same directory. The temporary source paths above identify
the original analysis inputs.

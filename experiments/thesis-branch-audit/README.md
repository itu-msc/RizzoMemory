# Thesis branch audit

This local study starts from the completed profile correctness branch
`b094a4b`. The recommended candidate remains `7f8980f`.
No historical branch is merged or checked out, and no remote ref is updated.

## Local references

| Reference | Tip | Merge base with local origin/main | Main branch-specific commit |
|---|---|---|---|
| origin/flatten_tuples | e0b8352 | cd0a96a | 3386453 |
| origin/nan_box | 57b2979 | 424ebf2 | 2543949 |
| origin/add_owned_advance | 10c131d | f474acc | d9701d9 |

The merge base for flatten_tuples includes upstream changes merged into
the branch after the original feature commit. The feature diff is
`git show 3386453`, not a full diff against the candidate.

Reproduce the branch inspection with the existing local Git objects:
```sh
for ref in origin/flatten_tuples origin/nan_box origin/add_owned_advance; do
    base=$(git merge-base "$ref" origin/main)
    git log --oneline "$base..$ref"
    git diff --stat "$base..$ref"
done
git show 3386453
git show 2543949
git show d9701d9
git show 10c131d
```

The March 18 [backend representation roadmap](../../notes/docs/backend-representation.md)
proposes typed primitive locals and direct calls with generic boxed
boundaries. The candidate already contains an opt-in typed integer backend
and representation-aware RC elimination. The thesis
[limitations section](../../pdf/sections/body/LimitationsAndFutureWork/limitations.tex)
discusses unnecessary signal reset attempts and allocations of closures,
delays and later applications. Hybrid reuse addresses the measured
pointless signal resets, and destination passing addresses temporary
result signals. Neither change eliminates all closure ownership operations.

The local commit `ade7ecf` records the Delayed semantics change
(#44). The audit relies on local history and retained experiment notes,
not on live issue status.

## NaN boxing: defer

The historical `2543949` changes eight runtime files. It introduces
`src/runtime/box.h` and an optional `RZ_NAN_BOX` mode, disabled at
the tip. The prototype stores 32-bit integers through a double in a
64-bit box and encodes pointers in the remaining tagged bits.
It retains pointer-based Boolean singletons and managed strings.
The subsequent `57b2979` changes the editor/example code.

The candidate has 64-bit immediate integers (introduced in
`4195e4a`), a 16-byte native box, and a five-field signal reuse layout
whose metadata has a box-size assertion in `src/runtime/heap.h`.
An eight-byte box cannot preserve the candidate's full integer
domain using the old double encoding. It also cannot retain the
existing native signal layout without changes. The branch predates
signal-aware resets, masked reuse and the scheduler variants.
Its new C compilation-unit split is not wired into its old package
build command.

Halving field and capture storage is a concrete hypothetical
benefit, but it neither removes a constructor allocation nor
establishes native/Wasm portability. This is a broad value and
scheduler ABI change, not a narrow revision to the candidate.
The prior typed-backend and immediate-value experiments already
address parts of issue #9 with the current ABI. Static singleton
ownership and literal-string suffix handling are independent
questions. They are not prerequisites for this audit, and neither
is implemented here.

Branch evidence: `57b2979:src/runtime/box.h:10-70`,
`57b2979:src/runtime/rzstring.h:5-49`,
`7f8980f:src/runtime/core.h:52-74,111-156,183-240`,
`7f8980f:src/runtime/heap.h:45-87`.

## Owned advance: isolate unique closure capture transfer

The two commits after `f474acc` are `d9701d9`, which adds owned
advancement and application, and `10c131d`, which adds a list
accumulator test. The branch changes only the runtime and one test.
Its actual common ancestor with the candidate is also `f474acc`.

The candidate independently adopted consuming advance in `2ca0c8d`.
It releases the previous head before advancing the tail and already
consumes Later and Delayed references. It reuses unique SYNC shells.
The old prototype forces the argument before the delayed function;
the candidate uses the reverse order. The old unique SYNC path frees
the shell and allocates its result. Importing the old branch as a
whole would discard existing improvements and change evaluation order.

The remaining narrow operation is in `10c131d:src/runtime/core.h:383-412`.
For a consumed unique closure, copy its owned captures into the
argument array or new partial application and free the old shell.
The current `rz_apply1` instead acquires each capture, then destroys
the closure and releases those same captures. The existing all-owned
boxed function entry is sufficient. A shared closure must keep the
original copy-and-acquire path. The destination-aware entry must
continue to dispatch through the existing destination mechanism.

For a unique closure with k pointer captures, transfer can omit 2k
child RC mutations and the consumed parent's decrement. It removes
no partial-application allocations. The parent decrement is not
saved if a parent-zero write replaces it. These are static counts.
The prior retained callback optimization covers zero-capture retained
callbacks and is independent of consuming captured closures.

Other possible transfers in Later and Delayed constructors require
separate proof of signal lifetime, evaluation order and reset/reuse.
They are outside this single feasibility experiment. The old
accumulator test already does a list reverse before advancement;
its assertion for any list-cell reuse message does not attribute
reuse to the accumulator tick.

Branch evidence: `10c131d:src/runtime/heap.h:409-493`,
`10c131d:src/runtime/later.h:54-79`,
`10c131d:src/test/test_end_to_end.ml:358-404`,
`7f8980f:src/runtime/core.h:449-523`,
`7f8980f:src/runtime/heap.h:352-434,545-675`.
The February 26 supervisor notes discuss reuse during advancement.

## Tuple flattening: defer the language change

The original fork is `338f5ce`; `13a7676` changes release paths.
The feature commit `3386453` changes 27 compiler/test files and no
runtime files. The later merges incorporate main at `99b64b4`
and `cd0a96a`.

The prototype changes binary tuple AST nodes to n-ary types,
patterns and expressions, and lowers the new tuple to a single
ordinary constructor. It changes product-type unification and
projection indices. The candidate deliberately parses a comma
tuple with more than two components as a right-associated pair
tree. Binary polymorphic fst/snd and host code rely on this.
Consequently the prototype changes existing tuple semantics and
the observable constructor layout at boxed boundaries.

A fresh n-field tuple would use one allocation rather than n-1.
For six fields this removes four allocations, but the change
would also need type, projection, RC/reuse, equality and host
compatibility work. The candidate supports flat multi-field named
constructors already. An ordinary named-constructor comparison
could establish the layout benefit without altering the tuple
language; this is a separate study and is not necessary for the
selected ownership experiment. The six-signal dashboard panel
tuple is constructed at startup, not on each update.

Branch evidence: `e0b8352:src/lib/ast_private/ast_core.ml:35,58,72`,
`e0b8352:src/lib/parser.mly:245,273,296`,
`e0b8352:src/lib/transforms/pure_to_rc.ml:65-67,153`,
`7f8980f:src/lib/parser.mly:23-31,383-385`,
`7f8980f:src/test/test_parser.ml:46-56`,
`7f8980f:src/test/scheduler_native.c:72-85`.
The thesis describes binary products. No locally recorded issue
specifically tied to flat tuples was found.

## Selected experiment and decision

Only the consumed unique-closure transfer was implemented in
disposable runtime copies. No product runtime changes are included.

[Counted feasibility and historical reproduction](owned-application/README.md)
compares the historical fork and prototype directly. On a finite
single-signal fixture, the fork records 189 actual RC mutations;
the complete historical prototype records 69. Disabling just
its closure-transfer helper raises that count to 149. The 80
mutations attributable to the helper exactly match the ownership
prediction. This does not justify the old wider advance.

In the candidate's lean profile, dense dashboard saves 934,752
actual RC mutations (12.7%), sparse dashboard saves 109,408
(18.1%), and all allocation counts remain unchanged. All 104
count and plain execution controls passed. The independent
[native sanitizer and Wasm verification](owned-application/verification.md)
passed 96 more executions, including unique and shared captures,
partial and saturated applications, reactive history and switch,
and fresh/share-return destination paths.

[Serial timing](owned-application/performance.md) shows a 4.4%
dense-dashboard and 5.0% dense-managed-list reduction in elapsed
time under lean ready on the 24-pair repeat. The default dense
managed-list workload instead takes 4.5% longer. A repeated
captured-call control takes 11.8% less time, and the shared-only
structures control has a median ratio close to one. These
results justify the narrow experiment, not a product default
change. The reviewed candidate stays unchanged.

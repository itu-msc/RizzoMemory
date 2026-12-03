# Core phase attribution preparation

Source: cumulative B, ready scheduler, destination/HO, deferred blocks, stable-tail
mode 2, delay fusion and tail replacement enabled. The source is
`/tmp/rizzo-tail-overhead.agnsXw/ready-f1-b` at local checkout `74ca09f`.
No product modifications, commits, or elapsed samples were made during preparation.

## Reproduction

```sh
cd experiments/stable-dispatch-research/phases
s=$(cat scratch-path.txt)
# Existing scratch is built and oracle verified. To rebuild:
# s=$(mktemp -d /tmp/rizzo-phases.XXXXXX); rmdir "$s"
# python3 prepare.py "$s"
# python3 "$s/run.py" verify "$s/verification.json"

# Only after the parent releases the quiet window:
CONTINUATION_QUIET_WINDOW=confirmed PHASE_CASES=1280-dense \
  PHASE_REPS=200 PHASE_SAMPLES=5 \
  python3 "$s/run.py" time "$s/dense-timing.json"
```

Omit PHASE_CASES to run all ten cases. Increase PHASE_REPS if core sample counts
are insufficient. Use fresh output names. The runner checks every scratch file
against the manifest before execution. The verification report ties the exact
artifact hashes to the ten pinned native fixtures. The original fixture oracle
is the independent spreadsheet workbook oracle, not either engine. Every
verification variant checks every cell, every effective-action count, reset
and disposal. JS and Wasm also check the workbook store window after every
batch. The timed loop checks effective counts and verifies trace and reset
endpoints, outside the measured core. The original Wasm binary is preserved
as the unmodified baseline.

## Native attribution

The phase marker is one volatile signal-safe integer. A scoped cleanup restores
the enclosing phase on every return. A thread CPU-clock timer samples the
current marker at configurable intervals (100 and 257 microseconds). The
signal handler counts hits only within sheet_apply. Each hit belongs to one
of six mutually exclusive categories in this order:

1. Other: input/host orchestration and unmarked code.
2. Seed/queue/order: seed traversal, block order comparison, enqueue, pop,
   dequeue, clear, insert and removal. A nested ready operation inside
   notification replaces the notification marker, rather than adding to it.
3. Dependency notification: the remainder of rz_heap_notify, including the
   edge traversal and mask checks.
4. Dispatch/representation: rz_heap_advance_current and attachment processing,
   minus child phases. This includes tick checks, root inspection, generic
   advancement, destination writes and representation work inside that scope.
5. Scalar formula: the six generated formula body functions, including their
   boxing, primitive calls and selector evaluation. This is not pure ALU time.
6. Refresh: rz_heap_delta_update, minus nested queue operations.

The native baseline compiles scope markers away. The markers-only control uses
exactly the same executable as both sampling intervals without arming the
timer. Counts are collected by a separate mode that must not be timed.
Counts are call entries, not exclusive work units; nested queue functions
can count twice. Compare core times between baseline, markers-only and both
sampled runs before applying proportions to baseline. The CPU timer counts
thread CPU, while the core interval uses monotonic wall-clock time. Delayed
signal delivery, scheduler preemption, periodic aliasing, marker overhead,
compiler optimization changes and sample uncertainty limit the interpretation.
Do not convert tiny or absent categories into exact time estimates. Report
sample counts and agreement across intervals; if controls differ materially,
report proportions only for the instrumented program, or leave attribution
unresolved.

## Node Wasm and JS

The runner uses the existing Wasm/JS engine and createWorkbook store. Preparation
and publication happen outside the named coreApply frame. The inspector CPU
profiler samples stacks, not per-formula clocks. The deepest recognized
function within coreApply selects a mutually exclusive category; samples
outside coreApply are counted separately. Retained leaf names allow inspection
of unresolved frames. A sampled Wasm function named for a queue operation
takes precedence over an enclosing notification function.

- JS categories: formulaValue, enqueueDependents, bookkeeping functions
  (recompute, storeValue, propagate, applyAction, addEdge, removeEdge), other.
  The original JS source is used for elapsed runs. The counted copy is for
  verification only. It separately reports formula calls, edge traversal,
  enqueues and bookkeeping calls.
- Wasm optimized: cumulative B rebuilt with names (-g2) and the same
  optimization flags. Wasm named: the same build but phase boundary functions
  are noinline, to make stacks more distinguishable. The named build is a
  diagnostic variant, not the original. Both have unprofiled controls.
- JS also runs with --no-turbo-inlining and its own unprofiled control, to
  test the sensitivity of the attribution to optimized inline frames.

The inspector can omit optimized or inlined frames and report inaccurate
stack attribution for Wasm. If recognized frames are missing, the optimized
profile cannot identify their cost independently. The noinline variants alter
optimization and can change both absolute performance and phase proportions.
The controls quantify profiler and noinline perturbation, but cannot repair
large perturbations. Use the exact original Wasm and JS core controls for
the actual residual gap; profile data is diagnostic, not a substitute for
those measurements. Sampling resolution can be inadequate for thin formula
bodies. Do not claim precision beyond the observed core sample counts.

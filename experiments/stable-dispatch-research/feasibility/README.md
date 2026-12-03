# Direct publication after certified root retention

This experiment changes a disposable copy of cumulative B from
`/tmp/rizzo-tail-overhead.agnsXw`. It uses the same generated C, mapped
thunk table, compiler certificate, runtime headers and toolchain as B.
Both members of every pair have Delay fusion and tail replacement
enabled. No product source, generated workbook, raw host ABI or object
tag changes.

[direct-runtime.patch](direct-runtime.patch) is the entire runtime change.

## Legality

B already checks the live App, Delay, PAP and Tail shapes, all four unique
reference counts, immediate old head and capture, exact mapped compiler
certificate, distinct live source, current source epoch and immediate
source head. The original tick test, transition setup and old-head release
remain. The formula executes exactly once at B's original point. The
certificate says the formula accepts borrowed immediate arguments,
returns an immediate head, and has no allocation, effect or ownership
mutation. The old immediate head release cannot retire a source.

The direct path writes the formula head and current epoch to the existing
signal. It does not fill a destination slot, replace the tail, or touch
any of the four owned objects. With scheduler 3 or 4, it also requires
that the previous signal is not unindexed. If the index is available, it
checks that the installed subscription is a singleton owned by the
current signal with mask RZ_DEP_TAIL and the exact source key. Graph
identity implies the new descriptor would match this edge. The explicit
edge test checks the installed index as well as the descriptor. On
mismatch, the already evaluated formula head follows the original B
destination and refresh path. The same applies if there is an outstanding
unindexed predecessor. An unavailable index takes the original no-op
refresh. The direct path clears the transition marker and invokes the
unchanged notification function at the same point. It omits the survivor
loop only when its original first condition would be false. No formula
allocation or ownership mutation can introduce a new predecessor.

Schedulers 1 and 2 still detach and attach. Scan 0 has no index work.
Independent Delay fusion and higher-order destination fallback retain
their original targets and ownership sequencing. The destination slot is
initialized on these ordinary paths and on the guarded B fallback, not
on the direct path.

Destination attempt and hit counters count actual slot operations, so
both decrease by one per direct publication. Delta attempts, refreshes,
stable hits, stable-tail checks, skips and visited nodes count work that
actually executes, not avoided work. Three internal counted-build fields
record direct publications, available-index refresh skips and survivor
loop skips. No export or existing statistics array changes.

## Verification

- Six matched builds: ready4, scan0 and delta3, each B and direct. All use
  the pinned compiler output and the same scheduler-specific flags as the
  existing count and verification drivers. The toolchain is GCC 14.2.0,
  Emscripten 4.0.10 and Node 24.21.0.
- Native production and counted binaries each passed the ten workbook
  cases. Node production and counted Wasm each passed 970 events over
  twenty lifetimes, with full values, formula counts, visible
  notifications and disposal matching the prior oracle hash
  `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
  Every direct Node record matches its B record except the artifact hash.
- Native allocation and reference-count profiles are identical to B
  across all ten cases per mode. Wasm profiles are identical except
  destination attempts and hits decrease by the exact retention hit
  count. The sparse, switch, churn and diamond cases have zero retention
  hits at both row counts. Full count records match B for those cases.
- Shared global equality and repeated-lifetime controls passed for all
  six production and counted artifacts on both targets.
- Separate native and Wasm graph probes checked exact addresses and
  reference counts of all four owned objects across six lifetimes per
  mode, plus singleton subscription and edge address identity for
  scheduler 3 and 4. Each target and scheduler pair exercised 48 global
  events, including equality no-ops, and the direct artifact recorded
  21,120 direct publications. Scheduler 3 and 4 each recorded 21,120
  refresh skips and 21,120 survivor-loop skips. Actual descriptor checks
  decreased by 21,120 and visited descriptor nodes by 42,240. Edge
  links, unlinks, enqueue, candidate, scan and dependent visit counts
  matched B. Native scheduler 1 and 2 graph probes also passed.

Large dense case, B and direct have identical allocation and RC counts:

| Scheduler | Native allocations / RC writes | Wasm allocations / RC writes | Retention hits |
|---|---:|---:|---:|
| ready4 | 39 / 169 | 39 / 169 | 16,640 |
| scan0 | 39 / 169 | 39 / 169 | 16,640 |
| delta3 | 47 / 169 | 43 / 169 | 16,640 |

The graph probes verify identity and skip counters for ordinary available
indexes. They do not force a malformed subscription, a deferred
predecessor, allocation failure or unavailable-index state. The
fallbacks are preserved by inspection, not by a fault injection test.
The certificate and proof are specific to exact scalar retention; they
do not permit skipping publication or refresh for arbitrary formulas or
a shared/replaced tail. No elapsed measurements were collected.

## Evidence and replay

Scratch: `/tmp/rizzo-stable-dispatch.9KD73z`. Production native binaries
are in `native/<mode>/production`. Production Wasm and loaders are in
`<mode>/web/src/generated/spreadsheet.{wasm,mjs}`. Mode names are
`ready-f1-b`, `ready-f1-direct`, `scan-f1-b`, `scan-f1-direct`,
`delta-f1-b`, and `delta-f1-direct`.

[check.json](check.json) records exact artifact hashes, sizes, and
comparison results. [evidence.tar.gz](evidence.tar.gz) contains exact
build inputs, all binaries, build commands, oracle and count reports and
graph probes. Every member passed [the SHA256 manifest](evidence.sha256).
The [archive check](archive-check.log) records the verification.

For another fresh scratch directory, run prepare.sh, build.sh, graph.sh
and check.py in that order. Archive with `archive.sh "$scratch" "$(mktemp -d)/evidence"`
so no retained evidence is overwritten. These scripts reuse the historical drivers.
The initial count profiler setup failed because its source matcher
expected the destination declaration immediately after the destination
preprocessor guard. The experiment now preserves that declaration
position while leaving the slot uninitialized on the direct path. The
complete verification passed after this recovery. All heavy processes
have exited.

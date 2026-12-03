# Compiler-generated scalar continuation

The automatic compiler transform reproduced every historical source-clone
setup and event metric on the unchanged workbook. At 1,280 rows with Delay
fusion enabled, it removed 66,560 RC mutations per dense event trace and
1,280 setup callback PAP allocations. Event allocations did not change.
This document records the count and preparation work. The separate serial timing results are in results/.

## Inputs and reproduction

The compiler executable SHA256 is
`1f668e76988cce7b746236a2a63121d773c24062fe147f35fc7bc1d21898c1fb`.
The compiler module `src/lib/scalar_continuations.ml` SHA256 is
`597f5a2dc3dca232114e05202fc672d02b9219ce9e0f760212dc738d6a97bca2`.
The workbook, stdlib, host and runtime come from
`d6bd48ac531411d758e69d03b24de9c312fb5461`. The workbook SHA256 is
`b3ff58a879a0b92a0d5a5940e1a62cf64ea89062e6094923d79562dd864e6acc`.
All eight builds used that exact workbook with no patch.

The mode names are `original-off`, `original-int`, `automatic-off` and
`automatic-int`. The original modes explicitly set scalar continuations
off. The automatic modes explicitly set scalar continuations int. The
suffix denotes the separate typed backend setting. All modes use hybrid
reuse, Perceus off, list both, ready4 with destination, HO auto policy,
deferred blocks, stable tail 2 and channel heads off. Fusion on and off
use identical generated C for each scalar/typed pair. The scalar-off C
hashes also match the historical source-clone control exactly.

To reproduce with the specified compiler and the existing toolchain
environments, use a fresh scratch directory:

```sh
bash experiments/scalar-continuations/automatic/matrix.sh /tmp/new-automatic-matrix
bash experiments/scalar-continuations/automatic/archive.sh /tmp/new-automatic-matrix /tmp/new-automatic-evidence
```

The preserved scratch root is `/tmp/rizzo-scalar-automatic.gWXlg0`.
Fusion 0 uses its `no-fusion` subdirectory. The production native timing
binaries are `native/MODE/production`. The production Node and browser
modules are `MODE/web/src/generated/spreadsheet.{mjs,wasm}`. Both roots
contain the matching full native and Node verification reports and
`lean-ready/web/bench/dense-baseline-replay.mjs`. The timing script requires
an explicit parent-approved quiet window. The final timing matrix uses timing-matrix.sh.

## Generated code

In the original typed-off C, line 640 allocates the retained one-row
callback PAP. In automatic typed-off C, line 644 passes the immediate
row and global signal directly to `rizz_map_SCALAR_CONTINUATION0` with the
destination. The specialized body at lines 768-798 claims the destination,
calls `rizz_sheet_dependent_value` directly, and allocates the same Tail,
thunk PAP, Delay and LaterApp objects. Its thunk captures the row as an
immediate box, not a managed callback. Line 785 uses
`rz_destination_signal`.

Line 59 in both automatic C files registers
`rizz_map_SCALAR_CONTINUATION_THUNK0` with
`rizz_map_SCALAR_CONTINUATION0` as its fusion target. In the large dense
trace the actual hook recorded 16,640 specialized target hits with zero
pointer captures, plus 13 input target hits with pointer captures.
Destination attempts and hits both equal 16,653 in the large dense
trace, with and without fusion, for both typed modes. In the non-fused
case the specialized thunk creates the temporary map PAP as expected.

The typed-int C has the same continuation at lines 816-846 and the
guarded raw integer formula body. It does not eliminate the boxed signal
head, the temporary PAP without fusion, or the actual event allocations.

## Counts

The counts below agree for native and Wasm and both typed settings.
Requested bytes exclude allocator overhead and host buffers.

| Rows | Fusion | Scalar | Requests | Requested bytes | PAPs | Actual RC writes |
|---:|---:|---|---:|---:|---:|---:|
| 128 | 0 | off | 8,372 | 254,592 | 3,354 | 31,824 |
| 128 | 0 | int | 8,372 | 254,592 | 3,354 | 21,840 |
| 128 | 1 | off | 6,695 | 200,928 | 1,677 | 26,793 |
| 128 | 1 | int | 6,695 | 200,928 | 1,677 | 20,137 |
| 1,280 | 0 | off | 83,252 | 2,530,944 | 33,306 | 316,368 |
| 1,280 | 0 | int | 83,252 | 2,530,944 | 33,306 | 216,528 |
| 1,280 | 1 | off | 66,599 | 1,998,048 | 16,653 | 266,409 |
| 1,280 | 1 | int | 66,599 | 1,998,048 | 16,653 | 199,849 |

The per-site profile records four allocations per dependent tick in the
fused automatic body, with requested sizes 24, 32, 24 and 40 bytes. Without
fusion it records an additional 32-byte temporary PAP. The original and
automatic event allocation totals match. Every setup profile removes
exactly the original callback PAP allocation site, one 32-byte PAP per
row. In the large workbook the automatic setup has 1,280 fewer allocation
requests, 40,960 fewer requested bytes and 2,560 fewer actual RC writes.

All allocation and actual RC event counts are unchanged for sparse,
switch, churn and diamond. The automatic continuation has zero recorded
generated-site hits in those traces. Formula counts, effective actions,
publication digests, scheduler steps, destination hits and index deltas
match.

## Verification and evidence

Production and counted native passed the ten full workbook fixture
cases across eight builds, a total of 160 checks. Production and counted
Node passed 970 operations across 20 lifetimes in each build. Every
full-workbook digest is
`99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
Every lifetime retired its live nodes and attachments. Counted lifetimes
retired their counted edges. Separate ordinary global-input equality
and sharing checks passed 32 native cases and 96 Node repeated
lifetimes, including restorations of the initial workbook.

The per-site profile independently checked allocator totals for both setup
and event regions. [check.py](check.py) compared every setup and event
metric to the archived clone results in all 80 target/typed/fusion/fixture
cases, and checked the direct call, fusion metadata, destination lowering,
site-level setup PAP removal and lack of specialized work on unrelated
event traces. All comparisons passed.

[evidence.tar.gz](evidence.tar.gz) preserves the generated C, final RC,
commands, hashes, raw profile and verification records and the
`prediction-check.json` report. [evidence.sha256](evidence.sha256)
verifies the extracted archive members. [input.sha256](input.sha256)
records the exact input workbook, binaries and fixture hashes.
[differential.json.gz](differential.json.gz) contains the full normalized
setup and event comparisons. The production binaries and counted
modules remain in scratch.

No malformed or security probes were run. No product files were edited.
The build, replay and profile jobs have completed.

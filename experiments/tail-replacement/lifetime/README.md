# Exact scalar continuation lifetimes

The current generated specialized map in the previous
[automatic evidence](../../scalar-continuations/automatic/README.md)
allocates the following objects on every dense dependent update.

| Object | Type | Tag/arity | Requested bytes |
|---|---|---:|---:|
| Later Tail | RZ_OBJECT | 2 | 24 |
| Thunk PAP | RZ_PARTIAL_APP | 2 | 32 |
| Delay | RZ_OBJECT | 0 | 24 |
| Later App | RZ_OBJECT | 6 | 40 |

The old App dies before the argument is advanced. Its destructor
releases Delay and thunk, and the old Tail is consumed by ordinary
argument advancement. The source reference transfers to the next
Tail. Eager and drop-guided reuse are local to the generated function:
the old App and its children are not available to its replacement
constructor sites. The source is shared, not an eligible storage token.

The fresh native histogram checks the actual scalar-fused workbook
at 128 and 1,280 rows. The archived probe adds read-only observations
to the fused runtime before retaining Delay, after the additional Delay
reference is released, after App destruction and after Tail advancement.
The original driver checks every workbook cell after each batch and
reset, as well as disposal. The RESET marker excludes reset work.

For all 1,664 and 16,640 dependent event advances, respectively:

| Stage | 128 | 1,280 |
|---|---:|---:|
| App, Delay, PAP and Tail at entry | 1 each | 1 each |
| Source at entry | 129 | 1,281 |
| Delay and PAP after extra Delay release | 1 and 2 | 1 and 2 |
| Tail after App release | 1 | 1 |
| Source after Tail advance | 129 | 1,281 |

[Raw archive](evidence.tar.gz) contains the exact probe source,
binary, generated counted C, runtime, raw traces and verification JSON.
The saved [histograms](histograms.json) exclude reset. Member hashes
verify the original files. The scratch directory is
`/tmp/rizzo-tail-research.i1aqZZ`. No performance samples were taken.

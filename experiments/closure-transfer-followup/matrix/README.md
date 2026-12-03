# Closure transfer follow-up count matrix

All 272 counted executions passed. The prepared 80 plain O3 binaries
have not been executed. No performance samples were taken. All
variants use the prebuilt compiler at
`966f97f9eb490d6582877c2b299e084f88e9c874` with SHA256
`b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798`.
No product source changed.

## Designs

* Baseline and blanket reproduce the prior audit's exact plain and
  instrumented runtime hashes before any new modification.
* [Captured](captured.patch) transfers only closures with at least one
  capture and refcount one. It has separate copy-only and
  acquire-and-copy loops. Empty closures keep the original drop path.
* [Retained](retained.patch) retains the blanket transfer but bypasses the
  uniqueness read on the first application of a retained fallback. The
  fallback has acquired an additional reference and the caller keeps
  its original reference. The counted implementation asserts the first
  application is shared. The second application remains ordinary
  consuming application.

Both narrower variants retain the original arity and allocation
behavior. Destination-aware saturated calls use the original
destination dispatcher. The all-owned argument array and the
acquire-before-drop shared path remain unchanged. No compiler
inference or capture-kind scan is introduced.

The baseline/blanket patch is [here](blanket.patch).
The recorded runtime hashes cover both plain and counted copies.

## Controls and factors

The matrix uses the prior compiler-generated dashboard, heavy-list and
managed higher-order list/scan programs and their independent host
oracles. The pure controls repeat 4,096 iterations of eight existing
compiler-generated probes. Their strings are checked against the
independent expected-output files on every call. Pure structures is
shared-only on the lean profile, not on the default profile.

The ready profiles fix hybrid reuse, Perceus off, typed backend off,
deferred blocks on, stable tail 2 and channel heads off. The list
factor is off, callback, transfer or both. With list both, the runtime
factor is scan without destination, scan with destination, ready4 with
destination and HO disabled, or ready4 with destination and HO enabled.
The first two have no deferral or stable tail. HO is enabled only in
ready4/destination. Default keeps the original compiler and runtime
defaults. Pure controls are included for default and ready-both.

The evidence contains the full counted snapshots, histogram and hash
manifest. For every design and configuration the script validates
independent outputs, cross-variant semantic traces, signal teardown,
requested-byte balance, PAP allocation balance and exact histogram
predictions. Full-lifetime and cumulative-through-events deltas are in
[counts.csv](counts.csv). Setup counts are in
[counts.json.gz](counts.json.gz) if event-only deltas are needed.

## RC count result

Full-lifetime mutations and exact blanket savings. Captured and
retained save the same mutations as blanket here.

| Profile | Workload | Baseline mutations | Saved mutations |
|---|---|---:|---:|
| Default | Dashboard dense | 10,720,615 | 1,354,848 |
| Default | Managed list dense | 4,641,792 | 659,456 |
| Default | Map/scan dense | 4,161,536 | 525,312 |
| Default | Heavy list | 5,571,072 | 575,488 |
| Ready-off | Dashboard dense | 9,941,255 | 1,354,848 |
| Ready-callback | Dashboard dense | 8,299,015 | 934,752 |
| Ready-transfer | Dashboard dense | 8,979,207 | 1,354,848 |
| Ready-both | Dashboard dense | 7,336,967 | 934,752 |
| Ready-off | Managed list dense | 4,314,112 | 462,848 |
| Ready-callback | Managed list dense | 2,982,912 | 196,608 |
| Ready-transfer | Managed list dense | 3,781,632 | 462,848 |
| Ready-both, HO off | Managed list dense | 2,778,112 | 393,216 |
| Ready-both, HO on | Managed list dense | 2,450,432 | 196,608 |
| Ready-both | Map/scan dense | 2,972,672 | 458,752 |
| Ready-both | Heavy list | 3,723,776 | 344,064 |
| Ready-both | Repeated capture | 3,309,568 | 1,572,864 |
| Ready-both | Repeated shared structures | 4,411,392 | 0 |

List transfer alone changes the baseline mutation count but not the
closure-transfer opportunity. Callback fusion removes many applications
and reduces the remaining transfer opportunity. HO forwarding likewise
removes one unique captured application per managed-list event. On
ready-both dense managed lists the retained fallback count is zero;
the retained design therefore has no known-shared bypass opportunity.
On the dense dashboard it bypasses 33,024 shared first applications,
on heavy lists 57,856 and on pure shared structures 131,072.
On default it bypasses none.

All measured application workloads and pure repeat probes have zero
unique empty applications. Captured therefore loses no savings on them.
The separate managed HO arity/share-return controls exercise one
unique empty application, where captured saves one fewer mutation.
Every design preserves allocation counts and requested allocation bytes.
These counts do not determine timing.

## Replay and timing

Build and count (new output directory and evidence path):

```sh
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
root=$(mktemp -d /tmp/rizzo-closure-matrix-replay.XXXXXX)
python3 count.py /tmp/rizzo-research-candidate-build.RfXRJI "$root/work" "$root/counts.json.gz"
```

Prepared work path: `/tmp/rizzo-closure-matrix.kObJXn/work`.
Only the parent should execute the following serial timing command after
all concurrent build and verification tasks have stopped:

```sh
python3 timing.py /tmp/rizzo-closure-matrix.kObJXn/work --cpu 4 --pairs 24 \
    --config default --config ready-both \
    --case ho-list-dense --case ho-list-sparse --case ho-adverse-scan \
    --case dashboard-dense --case dashboard-sparse --case list-heavy \
    --case capture --case pure-structures --output /tmp/closure-matrix-time.json
```

Select design(s) with repeated `--design`, default all three. The
serial runner validates binary hashes and every timed semantic result.
Pure probes validate all strings inside the host. The other hosts
compare each update against independent arithmetic/data oracles and
the timing runner checks their trace digests against counted outputs.
Pairs alternate adjacent baseline/candidate executions and record raw
samples. No timed binary has run as part of this count experiment.

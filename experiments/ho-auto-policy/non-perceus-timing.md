# Baseline micro-optimization timing preparation

The original native timing binaries were prepared at
`/tmp/rizzo-non-perceus-timing-5bb255b`. The original manifest and
recorded timing results are historical evidence. The runner has since
changed to permit replay across evidence-only commits, so prepare a fresh
directory before timing. The fresh preparation phase takes no samples.

All nine O3 binaries passed their original native semantic oracles
on all 57 fixture/variant combinations. Preparation also ran 57 O3
instrumented count cases. Every count profile, site counter, digest
and new branch counter matches the previous O2 count reference
exactly. The native oracle runs used the unchanged timed binaries
with a verification-only constant monotonic-clock preload, so no
clock duration was measured. All durations were zero. The timing
runner removes preload variables and uses the real clock.

[Preparation manifest](non-perceus-timing-prepared.json) records the
compiler, GCC version, count reference, generated C, original source
and driver hashes, disposable runtime headers, actual binary hashes,
commands and each oracle result. All 143 recorded file hashes were
rechecked after preparation. The original compiler settings are eager
reuse, Perceus off, typed backend off, list performance off, scheduler 4,
destination and HO off, defer blocks off, stable tail off and channel
heads off. There are no count hooks or heap stats in the timed binaries.

## Timing protocol

The default run compares each variant independently with the exact
flags-off baseline. It covers the eight 64-element append, reverse,
integer map and managed-string map controls, with unique and retained
shared inputs, and the list-heavy, sparse dashboard and dense dashboard
controls. Both pure source compositions were verified. The default uses
the original Perceus composition; select `--fixture perceus-stores`
to repeat the other composition. All comparisons alternate adjacent
AB and BA process invocations serially on a single allowed CPU.
There are 12 pairs per comparison by default, six in each order. Each
pure sample performs 2,048 transforms in batches of 256. The original
driver excludes construction, independent result checking and
destruction. The dashboard driver measures only the `rz_step` region.
The runner checks the digest and available heap invariants after every
sample, and retains all raw samples, per-event samples, pair orders
and paired ratios. It verifies the prepared file hashes before and
after the timed run.

First prepare and verify in a fresh directory, then run only after
agreement on a quiet window:

```sh
python3 experiments/ho-auto-policy/non-perceus-timing.py prepare \
  --directory /tmp/rizzo-non-perceus-timing-rebuilt \
  --output /tmp/rizzo-non-perceus-timing-rebuilt.json
python3 experiments/ho-auto-policy/non-perceus-timing.py verify \
  --directory /tmp/rizzo-non-perceus-timing-rebuilt
python3 experiments/ho-auto-policy/non-perceus-timing.py run \
  --directory /tmp/rizzo-non-perceus-timing-rebuilt \
  --output experiments/ho-auto-policy/non-perceus-timing-results.json \
  --cpu 4 --pairs 12
```

Use repeatable `--fixture`, `--case` and `--variant` selectors to
restrict this run. For example, the strongest shared reset prediction
is `--variant reset --case append-shared --case reverse-shared --case
list-heavy --case dashboard-dense`. Its matching unique controls
measure the cost of the extra branch. The small-app prediction is
strongest for integer map and the recurrent dashboard fold. Append and
reverse are controls with zero saturated application hits. Do not
compare ratios across runs to infer a paired comparison.

The runner checks the compiler, runtime and fixture hashes rather than
requiring the working checkout to have the archived count revision. It
records the count reference, preparation and timing revisions separately.
The recorded hashes of the prepared runner and inputs must still match.

## Cost tradeoffs

The reset variant saves 16 selected instructions per positive shared
reset in the linked original pure fixture. It adds one branch to unique
resets. It changes no raw RC count or allocation count. The original
list-heavy and dense dashboard event regions have 258,048 and 289,536
hits, respectively; sparse has 4,608. Unique list controls have none.
Shared-map hits include its Nil. The previous HO event region had none.

The small-app variant saves six selected instructions for exact
zero-capture saturated application but grows the shared apply helper
from 398 to 543 bytes in that fixture. It allocates a larger fixed
stack frame and introduces two tests on the general path. It still
retains all PAP allocations and all capture/owner RC operations, and
does not replace the existing list callback flag. The two changes can
affect whole-program native layout, so the measured effect is not
predictable from the selected path instruction counts alone.

Neither variant is enabled by the existing experiment header. Each
binary is built against a separate copied runtime. No product files
changed.

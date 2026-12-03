# Replay preservation

The initial Council review approved the comparison at `c790adc`
and found a replay issue: the todo example commands directed new
output to the archived reference files. Its preparation script also
wrote new build metadata into the experiment directory.

The updated todo runner refuses existing output paths before opening
a browser and creates files exclusively. Fresh build metadata stays
in the new empty scratch directory. Use ARCHIVE_ROOT to select it
without replacing the original archive-path record. The documentation
uses new output directories. Spreadsheet timing commands also refuse
existing output reports, and the preparation notes point to the
completed results. No production code or measured artifact changed.

The follow-up checked all shell script syntax and the todo JavaScript
syntax. It invoked each timing entry with an existing output path:
todo timing, spreadsheet Node, spreadsheet production browser and
spreadsheet phase timing all rejected the path before executing a
workload. The original todo result hash did not change. The original
scripts remain in `c790adc`. No fresh full browser rebuild,
measurement or replay was performed in this follow-up.

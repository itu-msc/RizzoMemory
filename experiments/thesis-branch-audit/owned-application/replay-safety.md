# Replay preservation follow-up

The Council review of `714817a` approved the experiment and noted
that the documented replay scripts could replace the archived
measurements. The two count runners now take explicit new output
paths and refuse existing files before building or executing anything.
They open those outputs exclusively. Historical replay requires a
fresh empty build directory. The timing runners can use rebuilt
evidence explicitly and record the evidence hash and binary hashes
in future timing reports.

The following checks used only the scripts' output-path preflight,
not generated Rizzo program execution:

- Both count runners rejected the respective tracked evidence file
  as an output path with FileExistsError.
- Neither rejected invocation created its specified work directory.
- The original two compressed count files retained their hashes.
- All experiment Python scripts parsed; all three checksum manifests
  pass after updating the hashes of changed replay scripts and docs.

The original run scripts and their original checksum manifest remain
in `714817a`. No archived count, verification or timing samples
changed. A fresh run with the revised output arguments and a timing
report with the new metadata have not been executed in this follow-up.

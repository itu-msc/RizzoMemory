# Replay corrections

The first Council review of `154b149` approved the compiler and runtime,
but identified three replay defects. This follow-up changes only
experiment scripts and documentation. Product source and all original
benchmark samples, builds and evidence remain byte-identical.

1. Browser output names previously used only the final path component.
   A second forward/reverse run in a fresh outer directory could collide
   with the original scratch reports. The suffix now hashes the complete
   absolute output path. The wrapper preflights every browser destination
   before running any measurement. Two fresh parent directories, each
   containing forward and reverse preflights against the already used
   original scratch, produced four distinct suffixes. An existing output
   directory was rejected. The preflight-only switch ran no benchmarks.
2. Fresh preparation omitted the two exact compiler executable copies and
   their manifest. It now copies or verifies the exact compiler binaries
   and generates `compilers.sha256`. The archive script checks those pins,
   creates a complete regular-member hash manifest and both outer pins,
   and rejects existing outputs. A full fresh preparation, both complete
   integrated web suites, the native and Node workbook oracles, browser
   and Todo verification, and archiving all passed. All 698 new archive
   members and nested source/artifact manifests pass SHA-256 checks.
   The prior 699-member archive includes an initial setup diagnostic
   absent from the fresh replay. The analyzer validates complete
   manifest coverage instead of assuming that fixed member count.
3. The profile script's negated grep did not enforce its failure under
   Bash errexit. An explicit error branch now rejects ready metadata.
   The real compiler replay passed with identical generated C and
   macro hashes. A disposable mock emitting retention metadata for
   ready was rejected with the expected error.

The new [prepared archive](prepared.tar.gz) is correctness and replay
evidence only. Its three production spreadsheet Wasm hashes reproduce the
original benchmark artifacts. No new performance samples were collected
and no historical timing analysis was rewritten. The original offline
spreadsheet analyzer still reproduces every derived file byte for byte.
A fresh elapsed replay would require a separately agreed quiet window;
this check does not claim it was performed.

## Reproduce the checks

Run the preparation and archive in a new scratch directory with the
recorded compiler and toolchain paths:

```sh
D=experiments/research-publication
R=$(mktemp -d)
"$D/benchmark/prepare.sh" "$R/scratch" /tmp/rizzo-publication-native.Nkqt9s
"$D/benchmark/todo-verify.sh" "$R/scratch"
"$D/benchmark/archive.sh" "$R/scratch" "$R/prepared.tar.gz"
(cd "$R" && sha256sum -c prepared.tar.gz.sha256 prepared-members.sha256.sha256)
PUBLICATION_QUIET_WINDOW=confirmed PUBLICATION_PREFLIGHT_ONLY=1 \
  "$D/benchmark/time.sh" "$R/scratch" "$R/preflight" forward
```

The preflight-only setting checks the artifacts and output paths and
exits before the native, Node or browser timing runner starts. The
recorded [fresh preparation log](fresh-preparation.log),
[preflight and profile log](preflight-and-profile.log),
[negative assertion log](negative-profile.log) and
[verification summary](verification-summary.txt) retain the checks.

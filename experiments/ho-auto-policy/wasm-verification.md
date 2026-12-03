# Wasm policy verification

Revision 5bb255b, compiler SHA-256 b7afc092dead0b885daba85f00d8b89ba4a4e10b0b41897ab03d64cacd7b1798.
Emscripten 4.0.10, Node 24.21.0. The compiler was not rebuilt.
Each compilation force-included the experiment header `ho-auto.h`. No runtime or compiler source changed.

## Web

Four complete `npm test` runs passed: auto and explicit HO=0 with scheduler 4 and destination=1, for each default compiler configuration and the combined configuration (list performance both, Perceus both-stores, hybrid reuse, typed backend int).
Each run passed the ABI smoke test (20,480 signed updates, 190 list transitions, 10 lifetimes and 1,027 keys), all spreadsheet core checks, and 35 Playwright browser tests.

Two explicit HO=1 build-only runs and six extended spreadsheet core runs also passed. The latter asserted scheduler mode 4 for both spreadsheet binaries and checked 1,798 batches across 24 lifetimes per binary. The five generated C files and five Wasm files had identical hashes across auto, explicit 0 and explicit 1 for each compiler configuration. The combined generated C had no HO adapter macros. Therefore web tests establish compatibility, not positive HO execution.

A supplemental scheduler export check rebuilt the exact npm-tested spreadsheet binaries and ran six attach, edit, switch, detach and dispose lifetimes for each production/counted binary under all four policies/configurations. The counted export reported 38,034 edge links and 38,034 unlinks with zero live edges after teardown. Production and counted modules reported mode 4, zero live nodes and zero attachments after each lifetime. The first supplemental build used alternate output paths and failed the byte-identity check before executing any test. Rebuilding at the original paths resolved that setup issue. See `wasm-web-scheduler.log`.

The original web artifacts were restored and verified with per-file SHA-256 hashes after both test sequences. See `wasm-web-*.log`, `wasm-web-*.args`, `wasm-web-*.sha256`, and the scheduler JSON logs.

## Actual compiled Node Wasm

The pinned compiler generated C for the existing higher-order fixture under both compiler configurations. Eight policies per configuration tested scheduler 0 and 4 with destination=1 and HO auto, 0 and 1, plus scheduler 4 with destination=0 and HO auto and 0. Each executable ran the existing independent C oracle for the seven workloads at both sparse and dense settings, and shared-source/partial-application controls. All 240 runs passed. All event digests matched prior native results. Every run verified empty heap, zero live edges and cleared pending destination at teardown.

Auto and explicit 1 had byte-identical Wasm and identical counts at scheduler 4 with destination=1. Auto and explicit 0 had byte-identical Wasm and identical counts at scheduler 0 and with destination disabled. Explicit 1 under scan still enabled HO reuse.

For the managed-list workload with 32 active roots, 4,064 dormant roots and 64 events:

| Compiler mode | Policy | Attempts | Hits | Signal allocations | Allocation requests | Requested bytes |
|---|---|---:|---:|---:|---:|---:|
| Default | ready4 auto | 2,048 | 2,048 | 0 | 34,816 | 1,228,800 |
| Default | ready4 explicit 0 | 2,048 | 0 | 2,048 | 36,864 | 1,409,024 |
| Combined | ready4 auto | 2,048 | 2,048 | 0 | 26,624 | 966,656 |
| Combined | ready4 explicit 0 | 2,048 | 0 | 2,048 | 28,672 | 1,146,880 |

Dense managed-list runs hit all 65,536 attempts under auto and none under explicit 0. The adjusted-argument control had zero hits. The mixed dense workload hit 32,768 of 65,536 attempts. Shared-source controls had one attempt and zero hits, and no signal allocations during the event. Each case preserved its semantic digest.

The combined compiler configuration also passed 24 counted dashboard/list-heavy runs across the same eight policies. All three digests matched the native oracle evidence. For each scheduler, auto, explicit 0 and explicit 1 produced identical Wasm and counts. The dashboard fixture already hits every direct destination attempt, so the policy did not affect its counts. The dashboard host verified zero live signals and balanced ordinary and partial-application allocation/free counts at teardown.

See `wasm-node-results.json.gz` for generated C, Wasm and runtime hashes, full counts, event digests and commands. The reproduction script is `wasm-node.py`.

## Timing

No performance samples were collected. `wasm-timing-prepare.sh` built uncounted -O3 ready4 auto, explicit 0 and explicit 1 binaries for both compiler configurations. The auto/1 Wasm matched byte for byte. Paths and hashes are in `wasm-timing-directory.txt` and `wasm-timing-prepared.sha256`. The binaries can be used for a later coordinated serial AB/BA measurement.

The raw logs are also archived in `wasm-logs.tar.gz` because the repository ignores individual log files.

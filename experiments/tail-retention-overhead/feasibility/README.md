# Exact workbook feasibility

At `07cd28629c216d8244e5d52abdb98ba15a521766`, these are disposable patches to the verified actual scalar generated C and runtime in `/tmp/rizzo-tail-automatic.MVgMNq`. No compiler integration or product source edits were made.

A moves the full Tail shape and uniqueness check before the Delay and PAP traversal. It preserves the original preflight point and all other guards.

B combines the App, Delay and PAP checks and dispatch at the original root fusion point. It records whether the old head was Int before the ordinary head release. The combined table recognizes the same five thunk pointers as the original fusion table and returns the original fusion target and, for the scalar continuation only, the certified formula. The latter path checks RC1 on all four objects, immediate capture, distinct live source, current epoch and immediate source head. It evaluates the formula at that point and fills the destination with the existing tail. When retention fails, ordinary fusion uses the already recognized target and the unchanged higher-order adapter exclusion. No ownership change occurs inside the shared inspection before fallback.

B is active only with both flags. With fusion off, the A preflight is available instead.

## Verification

- Eleven modes: ready4 fusion-on tail-off, original tail-on, A and B; ready4 fusion-off tail-off, original tail-on and A; scan fusion-on tail-off, original tail-on, A and B.
- Native production and counted builds passed ten oracle cases per mode, with heap disposal. Node production and counted builds passed 970 events over twenty lifetimes per mode. The complete oracle hash is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
- The native and Wasm exact count records for every A/B case equal the original tail-on records, including setup, sites, workload, resets and disposal. Each of the eight non-dense cases per mode also equals tail-off, with zero retention hits.
- All five variants passed six graph identity checks each across valid repeated global edits and workbook lifetimes. Shared global equality controls passed native and Node across all eleven modes.

| 1280-row dense, both targets | Tail off allocations / RC writes | Tail on, A and B allocations / RC writes | Retention hits |
|---|---:|---:|---:|
| ready4 fusion on | 66599 / 199849 | 39 / 169 | 16640 |
| scan fusion on | 66599 / 199849 | 39 / 169 | 16640 |
| ready4 fusion off | 83252 / 216528 | 52 / 208 | 16640 |

B was not built with fusion off. All checks use the historical count and workbook replay drivers. These are feasibility results, not elapsed time results or a proof for arbitrary programs.

## Artifacts

Scratch: `/tmp/rizzo-tail-overhead.agnsXw`. Production native binaries are in `native/<mode>/production`. Production Wasm and JS loaders are in `<mode>/web/src/generated/spreadsheet.{wasm,mjs}`. The original reference artifacts are reused by symlink or copied exact native binary. [check.json](check.json) records the build hashes and full count comparisons. The compressed archive records the exact generated C and runtime, binaries, build commands, count records, oracle reports and graph tests. All archived members pass the included SHA256 manifest.

[timing.sh](timing.sh) prepares the same verified native/Node timing matrix for a coordinated quiet window. It accepts an optional mode subset after its scratch and output arguments. The preparation did not collect timings. The subsequent serial native and Node results are in [the guard report](../results/guard/README.md). All build and verification processes exited before timing.

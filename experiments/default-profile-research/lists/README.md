# Pure-list scheduler controls

These controls extend the earlier list mode comparisons only where they lack matched scheduler timing at the approved compiler pin. They use the exact linked Perceus model from [the previous list experiment](../../list-performance/baseline/linked-code.tar.gz), its independent C oracle from [the original driver](../../perceus/driver.c), and its transformation-only batch measurement design from [the earlier timing driver](../../perceus/timing_driver.c). The earlier results establish list transfer/callback savings at fixed reuse and Perceus policies. They do not compare the accepted scan and ready profiles at the same compiler and continuation settings. No RC, transfer or reuse attribution matrix is repeated here.

The model contains other functions because the original benchmark retained the full linked fixture. The host never calls its generated entry point, initializes the scheduler, creates a signal, or performs a step. Each case calls the existing generated append, reverse or map entry directly. The oracle constructs native or Wasm inputs with one or two owning references. Append also retains the second input, which the compiler borrows. The checks validate every output constructor, element, list length and retained input before releasing all owners. The runner calculates the exact expected FNV digest independently in Python. It checks every returned digest, including all warmup and measured samples. The digest alone is not the value oracle.

## Cases and profiles

Use each original 64-node workload: append, reverse, integer map and managed string map with unique and shared first inputs. Add four 1,024-node controls: shared append, unique reverse, unique integer map and shared string map. Shared append and shared string map allocate fresh results; string map also allocates new string payloads. Unique reverse is a reuse-heavy control. The integer map distinguishes immediate heads and callback application from managed string work. These four longer inputs probe allocation and live working-set scaling without expanding the entire case matrix. Append joins two input lists of the designated length, so its output is twice that length.

All four variants use compiler executable SHA-256 `2f97b23d5b0057721420233e9273eaa8b8ded4f5c6992b394fa27f3a1685aedb`, from commit `07cd28629c216d8244e5d52abdb98ba15a521766`. The runtime and standard library match that commit and the pinned archive. Set hybrid reuse, Perceus off, list both, typed off, destination=1, deferred blocks=1, stable tail=2 and channel heads=0. The two members of each pair share byte-identical generated C. The C scheduler setting is the sole requested pair difference. The same auto-HO header resolves HO off with scan and on with ready, so these are matched auto-policy profiles, not a forced-equal-HO comparison. The pure workload does not exercise any HO forwarding. Dense sets scalar int, Delay fusion and unique tail replacement; base leaves them off.

The production builds use GCC O3 and Emscripten O3 with the Node target and 1 MiB stack. Counted and sanitized binaries are separate. Each count run uses one batch of 16,384 first-input nodes (256 transforms at length 64 or 16 at length 1,024). The count runtime copies only the pinned runtime, plus an allocation header that wraps `rz_malloc` and `rz_free` and preserves allocator alignment. It records the actual requested payload bytes, not allocator overhead, RSS, host sample array size or Wasm linear-memory capacity. It also enables the real heap stats and asserts every counter remains zero. The production and sanitizer hosts check heap epoch, size and updating state at setup, after each transformation batch, and after teardown. The host checks zero live requested bytes and balanced allocation/release counts after each counted batch.

A full Wasm ASan+UBSan attempt stopped at the existing zero-field constructor in `src/runtime/core.h:170`: the type has a one-element trailing array and the allocation for zero fields contains only its header. The object-size instrumentation diagnoses member access as insufficient space. The [failed run](wasm-full-sanitizer-failure.log) is preserved. The second run excludes only the Wasm UBSan object-size check and retains ASan, leak detection and the other enabled UBSan checks. Native uses full ASan+UBSan. This is a sanitizer scope limitation, not a full Wasm UBSan pass or a change to the pinned runtime.

## Serial timing

No elapsed timing is collected during preparation. The timing protocol measures only the transformation loop, with input construction and all oracle checks outside the clock interval, as in the prior pure-list protocol. The prepared protocol specified 2,097,152 first-input nodes per sample in 16,384-node batches. The first timing attempt at that size stopped after two completed case streams because of excessive total wall duration. No completed raw report exists for that attempt. The final forward and reverse runs uniformly use 262,144 first-input nodes per sample (16 of the original verified batches). The runner exposes `--sample-nodes` for this change. The run retained the full case, mode and sample matrix. No case was selected or excluded based on its timing. Three complete untimed warmup samples precede 21 measured samples. One process per profile executes its entire warmup and measurement stream before the next process starts. The Node Wasm stdin implementation did not handle a live interleaved pipe reliably; a complete command stream with closed stdin passed the untimed protocol check. The runner alternates the initial scheduler and continuation pair across cases. Reverse inverts both the case/target order and the profile order within each case. This is a serial warm-process design, not adjacent AB/BA sample pairing. Each iteration checks the full oracle.

The coordinator confirmed the quiet window. The completed runs used the following commands serially on CPU 4 with fresh result paths. To reproduce them, use a new confirmed quiet window and fresh output paths. The wrapper checks hashes for every prepared artifact and the exact Node version before starting. It refuses to run without the quiet-window environment variable.

```sh
PUBLICATION_QUIET_WINDOW=confirmed ./experiments/default-profile-research/lists/time.sh /tmp/list-forward.json forward 4 --sample-nodes 262144
PUBLICATION_QUIET_WINDOW=confirmed ./experiments/default-profile-research/lists/time.sh /tmp/list-reverse.json reverse 4 --sample-nodes 262144
```

Append `--preflight` to check artifacts and expected results without collecting timing. Both final result files retain all 21 raw samples per mode and case, process commands, sequence, four matched-profile comparisons, median ordinal ratios, and absolute medians and p95s. The runner validated the three untimed warmups in each process but did not retain their records. See [timing results](results/README.md) for the raw reports, separate forward and reverse comparisons, and offline checks. The ordinal ratios align sample indices across separate processes, not adjacent measurements. Ratios below one favor the numerator. The size comparison includes the entire linked historical fixture, including its unused functions. Pure-list timing cannot estimate scheduler scan savings because no scheduler runs; any difference reflects secondary compiled-code layout, linked-runtime differences or measurement noise. The evidence covers Node Wasm, not browser execution or general program equivalence.

## Prepared verification and measurements

All 288 untimed case runs passed: 96 production, 96 counted and 96 sanitized. Every result and retained input passed the original independent oracle and the separately calculated expected digest. All 96 counted runs reported zero scheduler statistics, zero final requested live bytes and balanced allocation/release counts. The count records match exactly between all four profiles at each target. The following table reports first-input batch size of 16,384 nodes and the maximum requested live bytes during transformation, with setup live bytes and transformation requests/bytes retained in the full JSON. Native and Wasm differ in string representation and layout.

| Case | Native setup live | Native transform peak | Wasm setup live | Wasm transform peak | Transform requests |
|---|---:|---:|---:|---:|---:|
| append-unique-64 | 1,974,784 | 1,974,784 | 1,843,712 | 1,843,712 | 0 |
| append-shared-64 | 1,974,784 | 2,630,144 | 1,843,712 | 2,499,072 | 16,384 |
| reverse-unique-64 | 982,528 | 982,536 | 916,992 | 917,000 | 256 |
| reverse-shared-64 | 982,528 | 1,639,936 | 916,992 | 1,574,400 | 16,640 |
| map-int-unique-64 | 657,408 | 657,424 | 657,408 | 657,424 | 256 |
| map-int-shared-64 | 657,408 | 1,314,816 | 657,408 | 1,314,816 | 16,896 |
| map-unique-64 | 982,528 | 998,948 | 916,992 | 933,408 | 16,640 |
| map-shared-64 | 982,528 | 1,981,440 | 916,992 | 1,850,368 | 33,280 |
| append-shared-1024 | 2,014,112 | 2,669,472 | 1,883,040 | 2,538,400 | 16,384 |
| reverse-unique-1024 | 998,176 | 998,184 | 932,640 | 932,648 | 16 |
| map-int-unique-1024 | 655,488 | 655,504 | 655,488 | 655,504 | 16 |
| map-shared-1024 | 998,176 | 2,012,736 | 932,640 | 1,881,664 | 32,800 |

All production and counted Node runs have 17,891,328 bytes of initial and final linear-memory capacity, with no observed growth in the verified batches. This is the capacity of the complete Wasm linear memory, not live requested allocation. Sanitizer builds have a different capacity and are not used for production comparisons.

The generated C is byte-identical even across base and dense, SHA-256 `b5e68af5ba2a7d9b9089643a7cc80328910bbf9132b1fcfe4bd50a311111905d`. The native executable carries assertion source paths that differ by build directory, but its `.text` hash is identical within each scheduler across base and dense. The production Wasm bytes and JS glue are also identical within each scheduler across base and dense. See [native section hashes](native-sections.txt). Thus the dense within-scheduler timing contrasts are negative measurement controls for these pure cases, not continuation optimization hits.

| Production linked size | Scan base and dense | Ready base and dense | Ready difference |
|---|---:|---:|---:|
| Native file | 76,552 | 81,752 | +6.79% |
| Native size(1) text | 58,022 | 63,517 | +9.47% |
| Wasm module | 28,168 | 32,244 | +14.47% |
| Node JS glue | 56,304 | 56,304 | 0% |

The ready index adds linked code even when no scheduler executes. No requested-memory penalty appears in these pure batches. These static results cannot establish an elapsed ranking.

Reproducibility: [manifest](manifest.json), [all untimed case records](verification.json), [build/verification log](prepare.log), [prepared artifacts and exact build inputs](prepared.tar.gz), and [SHA-256 checksums](evidence.sha256). The archive includes all emitted C files, runtime and stdlib, oracle source, the preparation script as invoked, and compiled native and Node artifacts. The archive has SHA-256 `b737c5e2938b0eae138efcb2859cf64c2c82c04563bca9b1aec823ffbd7903e8` and contains the original preparation script with SHA-256 `4f2bc6fbe4b4051790485e86cfab7694e581fd87227e579fafe344ae4f5c8e90`. The working runner has the same preparation logic and changes only the post-preparation timing protocol. The final reports pin that timing runner separately. No production binary was rebuilt or changed after verification. The wrapper preflight passed before timing. The original manifest, verification records and prepared archive remain unchanged.

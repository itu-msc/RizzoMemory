# Research candidate application comparison

This study uses merge `966f97f` and the pinned published compiler `c299016`, combined-runtime compiler `9faacb6`, and list/HO compiler `5f34c8e`. It does not change compiler, runtime or web source. All applications use the exact source concatenation and host oracles from [consolidated](../consolidated/README.md). Managed list, map-scan and shared/partial controls use [destination-higher-order](../destination-higher-order/host.c). The published compiler supports scheduler 4. It does not have destination passing, deferral, singleton refresh or channel heads. The driver omits those unavailable configuration and diagnostic fields instead of reporting fabricated values.

## Counts and correctness

137 native and 113 Node/Wasm counted/plain pairs passed the independent host oracles. The 113 overlapping pairs match digest, configuration, signal counts, actual RC operations, allocation requests, callback outcomes, advances, destination hits and comparable scheduler work counters. Requested byte counts are target-specific. Both targets reproduce 20 archived consolidated count rows, including the exact original application source hash and hybrid endpoint generated C hashes. The 90 managed HO rows match the archived per-event digests and heap sizes. See [verification](results/count-verification.txt), [native manifest](results/native-manifest.json), [native counts](results/native-counts.json.gz), [Wasm manifest](results/wasm-manifest.json), [Wasm counts](results/wasm-counts.json.gz) and [support hashes](results/support.sha256).

The profiler records every runtime allocation request through an aligned prefix and intercepts the two runtime host-global list allocation/reallocation sites, as in the previous consolidated study. Peak is live requested bytes through setup and events. It excludes allocator overhead, instrumentation metadata, host oracle allocation, C stack and unused Wasm pages. RC mutations count actual pointer increments, decrements and transfer-drop parent zero writes. The instrumented generated C counts every directly emitted fused shared decrement and zero write; the retained-callback helper records exact and fallback calls. PAP allocations and RC are separately counted. All teardown requested bytes and PAP allocation balances are zero. The profiler records real destination attempts/hits where available, and HO forwarding only at the actual captured-adapter forwarding branch. It does not reproduce historical fine-grained constructor-store or logical return-site classifications. There are no event-region reallocations in these compared cases.

Event-region native malloc requests / RC mutations. Published scan uses compiler defaults. Combined and candidate both use hybrid reuse, both-stores, scheduler 4, deferral 1, singleton 2, destination 1 and heads 0; the candidate also enables list both and HO auto. Typed backend remains off.

| Workload | Published scan | Combined stores | Candidate stores |
| --- | ---: | ---: | ---: |
| Sheet sparse | 2,016 / 8,208 | 1,760 / 6,928 | 1,760 / 6,704 |
| Sheet dense | 491,840 / 1,967,296 | 409,856 / 1,557,504 | 409,856 / 1,557,504 |
| Sheet mixed | 124,432 / 497,696 | 103,760 / 394,336 | 103,760 / 394,176 |
| Dashboard sparse | 158,240 / 739,296 | 145,408 / 660,352 | 114,304 / 557,824 |
| Dashboard dense | 2,192,800 / 10,688,096 | 2,037,120 / 8,866,304 | 1,683,584 / 7,226,624 |
| List-heavy | 1,404,928 / 5,533,696 | 1,290,240 / 4,902,912 | 1,060,864 / 3,698,688 |
| List unique | 256 / 99,072 | 256 / 33,536 | 256 / 33,536 |
| List shared | 16,640 / 115,968 | 16,640 / 115,968 | 16,640 / 115,968 |
| Todo | 12,715 / 80,922 | 12,203 / 61,986 | 11,947 / 60,706 |
| Web FRP | 11,360 / 52,288 | 9,696 / 42,944 | 9,184 / 39,616 |
| Managed list sparse | 36,864 / 143,360 | 36,864 / 126,976 | 26,624 / 75,776 |
| Managed list dense | 1,179,648 / 4,587,520 | 1,179,648 / 4,063,232 | 851,968 / 2,424,832 |
| Adverse map-scan dense | 1,245,184 / 4,128,768 | 1,048,576 / 3,276,800 | 983,040 / 2,949,120 |

Candidate hybrid/off with list both reaches the same unique-list RC count as candidate hybrid/both-stores. Shared-list resources remain unchanged; 16,384 direct fused shared decrements replace generic decrements. The candidate dense dashboard removes 353,536 malloc requests and 1,639,680 RC mutations compared with combined stores. The peak remains 769,088 bytes. The removed allocations equal the reduction in PAP allocations. The candidate list-heavy peak remains 512,072 bytes. For the dense dashboard and dense sheet, candidate scan+destination peaks are 633,360 and 2,314,752 bytes versus 769,088 and 3,055,968 under candidate combined mode. For the sparse sheet, candidate delta+singleton+destination peaks at 2,937,744 bytes versus 3,060,288 under candidate combined mode, with one extra event allocation.

The consolidated application source has no marked HO adapter, so auto and 0 do not change its HO path. The managed list source does have one. At fixed candidate compiler/runtime combined mode, auto forwards 2,048 sparse and 65,536 dense events. Dense managed list auto versus explicit 0 removes 65,536 allocations and 327,680 RC mutations. Map-scan auto forwards zero, and its count-only auto and 0 rows have identical resource counts. The shared/partial controls pass, including an actual forwarding attempt whose result falls back to a boxed signal. These counts alone do not establish a latency win. The native `5f34c8e` ready+destination rows and candidate ready+destination rows reproduce the same counts on these selected workloads. The full matrix is deliberately not repeated. This runner leaves fallback timing and unrelated typed-int comparisons to the other experiments.

## Reproduction

Reference builds are supplied by the build worker at `/tmp/rizzo-research-candidate-build.RfXRJI` with manifest [`build-reference.json`](build-reference.json). The runner hashes the matching archives' compiler executable, stdlib and runtime files. The build manifest records compiler source hashes and the archive build commands. The runner records actual C/Node/OCaml/Dune versions, flags, commands, disposable host and instrumented runtime hashes, generated C hashes, and all binary hashes. It verifies binary hashes before each replay. The reference compilers are rebuilt pinned controls, not historical compiler binary archives. No shared Dune build is needed.

```sh
# Activate the pinned OCaml/Dune, GCC and Emscripten toolchains first.
# These are the paths on the measurement machine; use the corresponding
# local environment files on another machine.
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
# If the original archives still exist, use them. Otherwise use the
# rebuild procedure below and set pins to that new archive root.
pins=/tmp/rizzo-research-candidate-build.RfXRJI
work=$(mktemp -d /tmp/rizzo-candidate-app.XXXXXX)
r=experiments/research-candidate/runner.py
python3 "$r" prepare --archives "$pins" --work "$work/native" --output "$work/native/manifest.json"
python3 "$r" count --work "$work/native" --output "$work/native-counts.json.gz"
args=()
for v in published-scan published-ready combined-off combined-stores candidate-off candidate-stores candidate-no-ho candidate-scan candidate-delta; do args+=(--variant "$v"); done
python3 "$r" prepare --wasm --archives "$pins" --work "$work/wasm" --output "$work/wasm/manifest.json" "${args[@]}"
python3 "$r" count --wasm --work "$work/wasm" --output "$work/wasm-counts.json.gz"
```

The prepared binaries for this run are in `/tmp/rizzo-candidate-app.QFofTK`. Timing execution is separate from preparation and count verification. The parent coordinates the quiet window. Each timing comparison uses six serial adjacent pairs, AB then BA, with fresh processes. The runner uses plain O3 binaries and verifies their hashes, configuration and oracle against the count reference. Native and Node timing both cover the same seven main representative cases and four managed HO/adverse cases where both paired variants exist. Pure list uses the original short call boundaries; Node starts fresh each trial and does not represent browser latency. The consolidated hosts time `rz_step`, `sheet_apply(1)` or the pure-list transform and retain per-event samples. The managed HO host retains the total step interval; the runner does not invent missing per-event samples. Count-only plain oracle runs also emit incidental timing values; these are not quiet-window timing evidence.

```sh
# Use the work directory from preparation above. For historical artifacts
# on the measurement machine, work=/tmp/rizzo-candidate-app.QFofTK.
r=experiments/research-candidate/runner.py
# Run only after the build and count lanes have stopped.
python3 "$r" timing --work "$work/native" --counts "$work/native-counts.json.gz" --cpu 4 --pairs 6 --output "$work/native-timing.json.gz"
python3 "$r" timing --wasm --work "$work/wasm" --counts "$work/wasm-counts.json.gz" --cpu 4 --pairs 6 --output "$work/wasm-timing.json.gz"
```

The native and Wasm count controls precede the timing window. Timing results
are archived in [timing-results.tar.gz](results/timing-results.tar.gz).
To repeat the longer controls after preparation and count verification,
in the same quiet-window discipline:

```sh
python3 experiments/research-candidate/repeat.py --work "$work/native" --cpu 4 --pairs 12 --output "$work/native-repeat.json.gz"
python3 experiments/research-candidate/repeat.py --wasm --work "$work/wasm" --cpu 4 --pairs 12 --output "$work/wasm-repeat.json.gz"
```

### Rebuild archived references after temporary files are deleted

From this branch, with OCaml 5.3.0, Dune 3.20.2, GCC 14.2.0 and
Emscripten 4.0.10 (Node 24.21.0 for Wasm), create fresh disposable
archives using the exact local Git objects. This does not switch any branch
or alter another working tree. The new manifest captures rebuilt
binary and source hashes; the existing historical manifest is not
overwritten.

```sh
pins=$(mktemp -d /tmp/rizzo-candidate-pins.XXXXXX)
for ref in 966f97f c299016 9faacb6 5f34c8e; do
    mkdir "$pins/$ref"
    git archive "$ref" | tar -xf - -C "$pins/$ref"
    (cd "$pins/$ref" && opam exec -- dune build -j 2 src/bin/main.exe)
done
python3 - "$pins" <<'PYTHON'
import hashlib, json, pathlib, subprocess, sys
root=pathlib.Path(sys.argv[1])
sha=lambda p: hashlib.sha256(p.read_bytes()).hexdigest()
report={"archive_root":str(root),"references":{}}
for rev in ("966f97f","c299016","9faacb6","5f34c8e"):
    d=root/rev
    report["references"][rev]={
        "commit":subprocess.check_output(["git","rev-parse",rev],text=True).strip(),
        "compiler_sha256":sha(d/"_build/default/src/bin/main.exe"),
        "sources":{str(p.relative_to(d)):sha(p) for p in sorted((d/"src").rglob("*")) if p.is_file()}
    }
(root/"build-reference.json").write_text(json.dumps(report,indent=2)+"\n")
PYTHON
```

Then repeat the preparation/count commands above using the new
`pins` and fresh `work`. Historical compiler binaries need not be
byte-identical after a rebuild; the generated C and oracle/count
comparisons are the relevant cross-build controls. Do not use the old
timing manifest with rebuilt binaries.

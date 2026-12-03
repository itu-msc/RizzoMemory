# Todo browser comparison

## Build and correctness

The two local production builds have the same Rizzo todo model, host API, UI code, CSS, storage behavior and React 19.3.1 dependency. The comparison is between the published experimental revision `c299016` with its defaults and the local candidate `7f8980f` with the lean-ready profile. The candidate reuses the compiler pinned at `966f97f`. The complete `src` tree, `dune-project` and `rizzoc.opam` are identical at those two revisions. The baseline uses its own pinned compiler, runtime and stdlib. `prepare.sh` verifies both compiler hashes and checks the common todo sources against both revisions.

The candidate uses hybrid reuse, Perceus off, list performance both, typed backend off, scheduler 4, destination passing enabled, deferred blocks enabled, stable tail 2 (single), channel heads off and the destination-HO auto header. The generated todo C has no `RZ_DESTINATION_HO_ADAPTERS` definition, so the HO auto selection does not establish an HO adapter improvement in this workload. The baseline has no profile flags. Both use the existing todo-specific Emscripten build invocation, including O2, the 1 MiB stack and growing linear memory. The baseline wasm is 51,802 bytes. The candidate wasm is 66,111 bytes. Both use Emscripten 4.0.10, Vite 8.4.0 and the same local node_modules symlink. No network dependency installation or remote deployment occurred.

The production output is local to the archive paths in `archive-path.txt`. Only the todo entry is built. An opt-in memory accessor exposes the actual module's linear-memory byte length when the page is opened with `?memory=1`. It does not change the model or action path. The same accessor is included in both builds. The archive Playwright server readiness URL points at `/todo.html` because the isolated build has no index entry. No product files in the checkout are changed.

Both builds pass the ten existing Playwright oracle cases using valid input. The two malformed-storage cases were intentionally excluded. The oracle covers add/edit/delete/toggle, all three filters, save/reload with the next ID, keyboard/focus preservation, distant row accessibility/scrolling and subscriptions/disposal. Playwright's incidental test durations are not benchmark samples.

The focused replay checks both renderer paths with deterministic 50, 500 and 5,000-row localStorage fixtures. It starts with newest-first IDs and half completed. Each case runs two cycles of add and delete, two toggles of the target, two actual title edits and two Active/All filter pairs. After every model action the replay checks exact order, titles, completion, remaining text, filter, subscriptions, live signals and persisted version, nextId, filter and total rows. It then reloads without overwriting storage, checks the restored state and next added ID, and disposes the view/model. Both variants must produce the same final state hash for each case. The 5,000-row target remains ID 1, as in the existing benchmark.

## What the benchmark measures

Both the DOM view and the React view use the Rizzo Wasm model through `createTodoModel`. React is not a JavaScript engine baseline. Compare revisions within the same renderer, task count and action. Cross-renderer results compare presentation implementations only; they do not isolate the engine.

- `update` is the JS call into `_todo_step`. It includes C host event construction and the Rizzo step, not scheduler time alone.
- `transfer` includes title encoding and the Wasm input copy for add/edit, plus model summary and delta reads, snapshot generation for filter, JS decoding and mirror updates. It is not pure Wasm transfer time.
- `persist` includes full JSON serialization and synchronous `localStorage.setItem` on every changed operation. It is not disk flush latency.
- `commit` measures synchronous model subscriber notification. The direct DOM view mutates the DOM in those callbacks. React can render/commit after notification, so do not subtract or compare these as equivalent DOM-only times.
- `syncMs` is elapsed time around the synthetic control click. `microtaskMs` extends to the first awaited microtask continuation. Both include event handlers and all work completed inside their respective boundaries. Neither guarantees paint or React completion.
- `rafMs` is the gap between adjacent requestAnimationFrame callbacks, with the click immediately after the first. It is not an input-to-presented-frame measurement. Compare the no-op rAF distribution to action distributions; report observed frame intervals and missed 16.7 ms budgets, not FPS or painted latency.
- The optional geometry pass forces a list bounding-box read and reports that read's elapsed time. Run it on a separate fresh seeded page; it changes layout scheduling and is not part of the natural-frame pass.
- A startup sample is navigation start to a MutationObserver timestamp after the root loses aria-busy. This includes seeded storage, JS/Wasm loading and instantiation, restoring rows through the model, the first snapshot and initial view mount. It does not isolate compiler instantiation, model restore, renderer mount or first paint. The resource timing entries supply asset size and load/response timings. Each sample opens a new browser context in the same Chromium process, not a cold process or a remote-network measurement.
- Memory uses separate fresh pages, no action timing. The script requests Chromium GC and reads CDP Runtime.getHeapUsage and Memory.getDOMCounters, plus the Wasm HEAPU8 buffer byte length at ready, after the fixed replay and after disposal. Wasm byte length is addressable linear-memory capacity, not live allocations or physical memory. V8 heap and backing-store numbers and DOM counters cover only the scopes exposed by CDP. They are not total browser/process memory, and must not be added to Wasm capacity. Live signal and subscription counts are model correctness diagnostics, not byte counts.

The existing `web/bench/todo.mjs` is preserved in both archives. The derivative `replay.mjs` uses its seed, control activation path, target IDs, phase timing boundaries and warmup defaults. It adds a separately measured delete, exact untimed state checking, per-case selection, separate startup/memory modes and fresh pages for each measurement pass. The timed path checks basic rendered state per action and exact state at the pass boundaries, outside the measured intervals. The exhaustive checks are reserved for verification because repeated full DOM and storage scans would affect the following sample.

## Reproduction

Run from the repository root. `prepare.sh` needs the recorded local compiler pins and toolchain files. To regenerate builds, use a new empty temporary directory:

```sh
D="$PWD/experiments/web-research-evaluation/todo"
export ARCHIVE_ROOT=$(mktemp -d /tmp/rizzo-todo-rebuild.XXXXXX)
out=$(mktemp -d /tmp/rizzo-todo-verification.XXXXXX)
"$D/prepare.sh" "$ARCHIVE_ROOT"
"$D/run.sh" baseline oracle
"$D/run.sh" candidate oracle
"$D/run.sh" baseline verify --output "$out/baseline-verification.json"
"$D/run.sh" candidate verify --output "$out/candidate-verification.json"
```

The original two production builds are already prepared. Unset `ARCHIVE_ROOT` to use the retained archive in `archive-path.txt`. A fresh preparation stores its own build manifests in its scratch directory, not in this experiment. Only start the following when the machine is available for serial measurements. Interleave revisions by alternating baseline/candidate order between independent blocks. Record every raw sample and avoid concurrent browser or build activity.

The reasonable minimum is both renderers at 500 and 5,000 rows (50 is a small-case control if time permits), natural pass, eight warmup cycles and 30/12 retained samples per action at 500/5,000 respectively. Include startup for the same cases using ten fresh contexts per size/renderer, and the separate memory diagnostic at the same sizes. For startup, run a second block in reverse order if the first block shows a meaningful difference. A reverse-order action block also guards against order effects. One geometry pass is optional and should be reported separately.

```sh
D="$PWD/experiments/web-research-evaluation/todo"
out=$(mktemp -d /tmp/rizzo-todo-results.XXXXXX)
for label in baseline candidate; do
  "$D/run.sh" "$label" timing --counts 500,5000 --passes natural --output "$out/$label-timing-block1.json"
done
for label in candidate baseline; do
  "$D/run.sh" "$label" timing --counts 500,5000 --passes natural --renderers react,dom --output "$out/$label-timing-block2.json"
done
for label in baseline candidate; do
  "$D/run.sh" "$label" startup --counts 500,5000 --warmup 0 --repetitions 10 --output "$out/$label-startup.json"
  "$D/run.sh" "$label" memory --counts 500,5000 --output "$out/$label-memory.json"
done
```

Preparation and verification were untimed. The completed serial measurement reports are summarized in [results.md](results.md). New outputs must not exist; the runner never replaces retained results.

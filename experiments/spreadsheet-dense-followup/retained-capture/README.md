# Retained unary callback with one capture

The patch removes 33,280 actual callback reference-count writes on the 1,280-row dense replay, without changing allocation counts, scheduler visits, formula calls or workbook outputs. Sparse and switch counts are unchanged. No timing samples were taken. The change is local to the experiment, not the compiler or product runtime.

## Ownership

The [patch](retained-capture.patch) starts with the unchanged zero-capture exact path in `core.h:506`. It then checks for a pointer box containing a live PAP, exactly one capture and arity two. The caller retains its original reference to the PAP. The new path reads its captured box and acquires one owned reference before calling the same all-owned entry with that capture and the owned unary argument.

The old path retained the PAP, acquired the capture, restored the original PAP refcount and invoked the same entry. Both paths therefore enter the callback with the same ownership, including when the argument aliases the capture or a field in the captured list. A shared PAP remains shared. The callback runs at the original point in the evaluation order. The direct function call also matches `rz_apply1_destination(..., NULL)`, which does not change the pending destination. The old fallback remains for every other shape, including undersaturated calls and saturated calls with more captures. No object layout, ABI, function signature, static pointer assumption, Delay force or PAP construction changes.

The original generated spreadsheet C is in [the allocation study](../allocations/generated-spreadsheet.c). Its SHA-256 is `3762ce6413c774c8e3aae77c97faddf94e363806d9e85bd06733c7f9729b4ba8`. The per-row callback originates at line 628, uses the all-owned entry at line 123 and is called by `rizz_map` at line 415. The capture is an immediate Int in this workbook.

## Counted actual spreadsheet replay

All three counted profiles (candidate scan, candidate ready4 and lean ready4) reproduce the same delta. They share the original allocation study's generated source, source-site identifiers and counters. The sole added instrumentation is a callback hit increment inside the new branch.

| Dense event region | Before | After |
| --- | ---: | ---: |
| Formula calls | 16,640 | 16,640 |
| Retained callback saturated-capture fallbacks | 16,640 | 0 |
| PAP reference-count increments | 66,573 | 49,933 |
| PAP reference-count decrements | 99,879 | 83,239 |
| All actual RC mutations | 316,368 | 283,088 |
| Allocator requests | 83,252 | 83,252 |
| Requested bytes | 2,530,944 | 2,530,944 |

The dense call site executes 16,640 times in both versions and allocates nothing itself. Sparse and switch retain their zero-capture paths. All of their existing source-site, allocation and reference-count counters match. Full workbook and publication hashes, destination counters, scheduler index counters and disposal agree for each replay. The counted results do not establish a speedup.

[Exact counter deltas and artifact hashes](count-results.txt), [raw counted output](count-results.json.gz), [counted build commands](manifests/allocation-study.args).

## Tests and artifacts

Each of the following passed:

- Eight native callback configurations with ASan, UBSan and leak detection, and eight Node Wasm callback configurations. Baseline and variant each use schedulers 0 and 4 with destination off and on. The existing real generated list regression exercises ordered effects, managed captures, mixed list ownership, signal retirement and escaped callbacks. The added cases check a captured managed string aliased by the owned argument, a captured list whose child aliases the argument, retained result identity, exact refcounts with unique and shared PAPs, and one-capture undersaturation followed by two-capture saturation. The destination marker checks that the callback preserves the unrelated pending claim.
- 60 sanitized native spreadsheet lifetimes, each using the actual compiled host and generated C. Both workbook sizes, five scenarios, batched and individual actions, and three runtime profiles are covered. Every effective edit and all workbook cells match the independent oracle. No live heap nodes or edges remain.
- Production and counted Node spreadsheet modules passed the full baseline oracle. Each of the three modes passed 970 operations over 20 lifetimes, including reset and disposal, with digest `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`.
- The production DOM oracle passed all 344 batches per mode. Each has digest `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`, and the browser fetched the exact production Wasm bytes.

The [build manifests](manifests/) retain exact compiler/runtime options and SHA-256 hashes. Native and Wasm callback commands/hashes are in [callback-test.log](callback-test.log), and actual Node module instantiation outputs are in [callback-wasm-run.log](callback-wasm-run.log). Native spreadsheet commands/hashes and reports are in [sheet-native.log](sheet-native.log) and [sheet-native-results.json](sheet-native-results.json). The complete Node workbook verification is in [verification.json.gz](verification.json.gz). The baseline verification script returned a shell parse error after producing all reports during concurrent script edits; all four Node entries and three complete browser reports were checked against the expected digests and counts. The current script passes shell syntax checks.

Prepared isolated scratch: `/tmp/rizzo-retained-capture.vm7k27`.

| Timing artifact mode | Scheduler | Destination | Defer blocks | Stable tail | Production Wasm SHA-256 |
| --- | ---: | ---: | ---: | ---: | --- |
| lean-scan-retained-capture | 0 | 1 | 0 | 0 | `740f62e81bed9a02bc83a509d10804b172f40ba17eb0cb2c0d0cd4f9c8a1b7c6` |
| lean-ready-retained-capture | 4 | 1 | 1 | 2 | `9bd88d6d7dd1dd89696697038fd0aafb7529b5012f3a51cecd822112907c887e` |
| lean-ready-no-dest-retained-capture | 4 | 0 | 1 | 2 | `cc28d47e495a729da25a84c55641220c24f8469a52665d34836d48d14efc887a` |

These production builds are uninstrumented `-O2` Emscripten builds with the same lean compiler pin and flags as the baseline. They are distinct from the counted binaries. Use the baseline runner and matching baseline controls only in the coordinated quiet window.

## Reproduce

From the repository root, use a new scratch directory and the previously prepared baseline archive.

```sh
R=experiments/spreadsheet-dense-followup/retained-capture
S=$(mktemp -d /tmp/rizzo-retained-capture.XXXXXX)
"$R/prepare.sh" "$S"
"$R/callback-test.sh" "$S"
"$R/sheet-native.sh" "$S"
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
# A is a completed disposable baseline allocation study archive.
A=$(cat /tmp/rizzo-dense-followup-alloc-path)
python3 "$R/count.py" "$A" "$S/allocation-study"
```

The baseline allocation study has its own reproducible preparation command in [allocations/README.md](../allocations/README.md). The count script copies that archive before patching. It compares the two reports and asserts the expected RC delta and unchanged allocations. No compilation step modifies the repository runtime.

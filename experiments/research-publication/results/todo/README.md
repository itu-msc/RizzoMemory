# Todo control

## Result

The same 500-row Rizzo Wasm model ran with the DOM and React renderers. The integrated-ready compiler is not uniformly faster than lean-ready. The integrated-dense configuration is not uniformly faster than integrated-ready. In particular, the DOM update measurements show no consistent acceleration with either change. The React measurements for integrated-dense show a reduction in filter action time, but the measured Wasm update time does not explain it.

This is a limited application control, not a comparison between a Rizzo model and a JavaScript model. Each comparison holds the renderer fixed.

## Evidence and validation

The input files in `raw/` are exact copies of the six Todo timing JSON files, the two mode order files and the timing window log from `/tmp/rizzo-publication-time.tVwhJC`. Their SHA-256 checksums are in `raw/SHA256SUMS`. The analyzer checks the prepared archive and its member manifest, the build manifests, the source files against local Git objects, and the replay source against the repository copy. It does not build or run any benchmark.

The first window ran at 07:00:36 to 07:01:11 CET on 2026-12-03 in lean-ready, integrated-ready, integrated-dense order. The second ran at 07:01:11 to 07:01:45 CET in reverse order. Both logs record six successful Todo cases. Each order also includes the preceding spreadsheet runs. The recorded CPU is an AMD Ryzen 5 8600G. Both reports use Chromium 159.0.8154.6, Node v24.21.0, Vite 8.4.0 and a 1280 by 720 viewport.

| Mode | Source revision | Scalar / fusion / retention | Git source files checked |
| --- | --- | --- | ---: |
| lean-ready | `7f8980f9f6bacd38d9bd1356e018d1415f64deb8` | unavailable / 0 / 0 | 169 |
| integrated-ready | `07cd28629c216d8244e5d52abdb98ba15a521766` | off / 0 / 0 | 171 |
| integrated-dense | `07cd28629c216d8244e5d52abdb98ba15a521766` | int / 1 / 1 | 171 |

All three use the web source from `7f8980f`. The analyzer matches the reported HTML hash to the archive for all twelve timing cases and six verification cases, follows the HTML script reference to the bundled loader, then matches the loader's Wasm URL to the archived Wasm. The generated and bundled Wasm bytes match exactly in every mode.

| Mode | Wasm asset | SHA-256 of generated and bundled Wasm |
| --- | --- | --- |
| lean-ready | `todo-C75FNTuj.wasm` | `43b3322147381bdb995f8602399a2432608a928779b1c7936da1140ee41f2014` |
| integrated-ready | `todo-BpR0eLyz.wasm` | `0ce8585fbae0104d1cf531c701a5168ffc7d697aa9b27a9096c7647d952f49a6` |
| integrated-dense | `todo-Dbwrlm4H.wasm` | `b8fc8cb80eea92691b1f41fa2c926941ec3dd112c669c8e93f1c83e37db7ad0d` |

**Evidence limit.** The Todo replay recorded the dist HTML hash, not the browser response bytes or their hash. The table identifies the expected fetched asset, but cannot independently establish the hash of the bytes actually fetched during timing. The spreadsheet browser hash checks refer to a different Wasm module and do not close this gap. The analyzer reports the fetched Wasm hash as null rather than substituting an archive hash.

All six prepared verification cases report the state digest `6ad1f765135882272696153885ba7b0bcb55113720046a62f4ddb37dd0f22b58` after 12 actions. All twelve timing cases report `179f9cd7c5b1b0b04241eac87ba140c9aadc16eab1f0c07b2a3cae379cb21ee0` after 96 actions. The digests differ because timing runs 16 cycles instead of 2, so the saved next ID is 517 instead of 503. The analyzer reconstructs both states independently from the replay's seed and transitions and matches both hashes. Each case starts with 500 rows, targets row 250 and reports two live signals. The verification pass also checks storage, rendering, reload, ID continuity and disposal. The timing pass checks final state, action rendering and disposal without the reload.

Each timing case contains four warmup cycles and twelve retained cycles. There are six measured actions per cycle plus the no-op control. Across twelve cases this gives 864 retained action samples and 144 no-op samples. The analyzer recomputes and matches every supplied median, nearest-rank p95, maximum and count above 16.7 ms. It keeps the two orders separate. With twelve retained measurements per action, p95 equals maximum. Many update measurements are at or near the browser timer's 0.005 ms increments.

## Timing phases

- Update measures the Wasm `_todo_step` call alone.
- Transfer covers input encoding and copying where applicable, delta or snapshot reads, visible ID updates and JavaScript row objects. It is not just Wasm memory copy time.
- Persist covers storage serialization and the storage write.
- Commit measures synchronous model subscriber notifications. For DOM it includes synchronous view work. For React it does not measure the later React commit in full.
- Sync is the click call's synchronous elapsed time. Microtask includes the next microtask. Frame is the interval between two animation frame callbacks around the action, not a paint or input latency measurement.

## Median ratios

Each cell below gives forward / reverse candidate median divided by baseline median. A ratio below 1 is lower elapsed time. The CSV retains the original unrounded values and ratios for median, p95 and max, including no-op controls. A zero baseline has no defined ratio. No phase ratios are added together.

### integrated-ready / lean-ready, DOM

| Action | Update | Transfer | Persist | Commit | Sync | Microtask | Frame |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| add | 0.800 / 1.000 | 1.087 / 0.962 | 0.842 / 0.914 | 0.921 / 0.968 | 0.954 / 1.000 | 0.948 / 0.994 | 1.000 / 1.000 |
| delete | 1.000 / 1.000 | 1.000 / 0.923 | 0.879 / 0.968 | 0.883 / 0.761 | 0.875 / 0.886 | 0.883 / 0.894 | 1.000 / 1.000 |
| toggle | 1.083 / 1.083 | 1.250 / 0.800 | 1.034 / 0.966 | 1.000 / 1.167 | 1.062 / 0.957 | 1.062 / 0.957 | 1.000 / 1.000 |
| edit | 1.091 / 0.929 | 1.000 / 0.857 | 1.023 / 0.977 | 1.000 / 0.750 | 0.975 / 0.960 | 0.979 / 0.962 | 1.000 / 1.000 |
| filterActive | 1.250 / 0.833 | 0.923 / 1.000 | 1.026 / 1.053 | 1.052 / 0.991 | 1.051 / 0.988 | 1.049 / 0.988 | 1.000 / 1.000 |
| filterAll | 0.667 / 1.000 | 0.909 / 0.952 | 1.206 / 1.053 | 0.988 / 1.033 | 0.995 / 1.058 | 0.995 / 1.058 | 1.000 / 1.000 |

### integrated-ready / lean-ready, React

| Action | Update | Transfer | Persist | Commit | Sync | Microtask | Frame |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| add | 0.833 / 1.000 | 1.050 / 1.150 | 0.968 / 1.071 | 1.000 / 1.000 | 1.027 / 1.018 | 1.074 / 0.961 | 1.000 / 1.000 |
| delete | 1.000 / 1.000 | 1.100 / 1.091 | 1.000 / 1.000 | 0.833 / 1.200 | 1.000 / 1.000 | 1.026 / 1.000 | 1.000 / 1.000 |
| toggle | 1.167 / 1.231 | 1.000 / 1.250 | 1.154 / 1.179 | 1.000 / 1.000 | 1.130 / 1.144 | 1.128 / 1.149 | 1.000 / 1.000 |
| edit | 1.077 / 1.000 | 1.400 / 0.917 | 1.021 / 1.062 | 1.200 / 0.667 | 1.015 / 1.060 | 1.017 / 1.027 | 1.000 / 1.000 |
| filterActive | 1.250 / 1.200 | 1.083 / 1.154 | 1.158 / 1.075 | 1.500 / 0.833 | 1.178 / 1.054 | 1.131 / 1.027 | 1.000 / 1.000 |
| filterAll | 1.000 / 1.200 | 1.045 / 1.400 | 1.158 / 1.053 | 1.000 / 1.000 | 1.186 / 1.140 | 1.208 / 0.991 | 1.000 / 1.000 |

### integrated-dense / integrated-ready, DOM

| Action | Update | Transfer | Persist | Commit | Sync | Microtask | Frame |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| add | 1.000 / 1.250 | 0.960 / 0.960 | 0.938 / 0.969 | 1.052 / 1.000 | 1.034 / 0.962 | 1.034 / 0.962 | 1.000 / 1.000 |
| delete | 1.000 / 1.167 | 1.167 / 1.000 | 1.034 / 1.000 | 1.132 / 1.118 | 1.107 / 1.051 | 1.106 / 1.042 | 1.000 / 1.000 |
| toggle | 1.077 / 1.154 | 0.800 / 1.000 | 0.967 / 1.071 | 1.333 / 1.000 | 1.000 / 1.030 | 1.000 / 1.030 | 1.000 / 1.000 |
| edit | 1.167 / 1.077 | 1.000 / 1.167 | 0.978 / 0.977 | 1.000 / 1.000 | 1.024 / 1.031 | 1.024 / 1.029 | 1.000 / 1.000 |
| filterActive | 1.200 / 1.200 | 1.000 / 1.000 | 0.974 / 0.950 | 0.954 / 1.009 | 0.956 / 1.014 | 0.957 / 1.014 | 1.000 / 1.000 |
| filterAll | 1.500 / 1.000 | 1.150 / 1.000 | 1.000 / 1.000 | 1.045 / 1.005 | 1.056 / 0.994 | 1.057 / 0.993 | 1.000 / 1.000 |

### integrated-dense / integrated-ready, React

| Action | Update | Transfer | Persist | Commit | Sync | Microtask | Frame |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| add | 0.800 / 1.250 | 1.000 / 0.913 | 1.000 / 0.967 | 1.000 / 1.000 | 0.965 / 1.081 | 0.914 / 1.056 | 1.000 / 1.000 |
| delete | 1.000 / 1.000 | 1.000 / 0.917 | 0.969 / 0.941 | 1.000 / 0.667 | 0.989 / 0.957 | 0.957 / 1.017 | 1.000 / 1.000 |
| toggle | 1.000 / 1.062 | 1.250 / 0.800 | 0.867 / 0.848 | 1.000 / 1.000 | 0.977 / 1.000 | 1.000 / 1.005 | 1.000 / 1.000 |
| edit | 0.929 / 1.167 | 0.857 / 1.091 | 1.042 / 0.824 | 1.000 / 1.500 | 0.995 / 0.972 | 1.017 / 1.003 | 1.000 / 1.000 |
| filterActive | 1.200 / 1.000 | 0.923 / 0.767 | 0.886 / 1.140 | 1.000 / 1.200 | 0.908 / 0.975 | 0.964 / 0.967 | 1.000 / 1.000 |
| filterAll | 0.667 / 1.000 | 0.957 / 0.714 | 0.886 / 1.050 | 1.000 / 1.500 | 0.896 / 0.965 | 0.852 / 0.937 | 1.000 / 1.000 |

## Mixed and adverse controls

- Integrated-ready DOM delete has sync ratios 0.875 / 0.886, but identical Wasm update medians at about 0.015 ms. DOM toggle update is 1.083 / 1.083. Its sync ratios reverse direction, 1.062 / 0.957.
- Integrated-ready React toggle update is 1.167 / 1.231, as the sync ratios are 1.130 / 1.144. Its persistence ratios are 1.154 / 1.179. React filterActive sync is 1.178 / 1.054 and filterAll sync is 1.186 / 1.140. These are adverse controls rather than a broad speedup.
- Integrated-dense DOM edit update is 1.167 / 1.077, filterActive update is 1.200 / 1.200 and delete sync is 1.107 / 1.051. DOM filterAll sync changes direction, 1.056 / 0.994.
- Integrated-dense React filterAll microtask is 0.852 / 0.937, with medians of 3.0525 / 2.8875 ms versus 3.5825 / 3.0825 ms. The update ratios are 0.667 / 1.000 and transfer ratios are 0.957 / 0.714. The reduction in total measured time is not evidence of an isolated compiler effect. React add update reverses direction at 0.800 / 1.250.
- Every no-op frame median is about 16.665 ms. Every action frame median is between 16.665 and 16.670 ms. One forward integrated-dense DOM filterAll sample took 33.335 ms between frames, versus a 16.670 ms maximum in integrated-ready. It is the only sample above 16.7 ms in any metric. Reverse order has no such event. The frame medians cannot establish a speedup or reliable tail regression.

These comparisons describe the two observed windows on this workload. The small number of samples, timer quantization, mixed order effects, and persistence and renderer work prevent a generalized application performance claim.

## Reproduce the analysis

Run from the repository root with Python 3 and the local pinned Git objects available. This creates a fresh output directory, checks the raw input hashes and archive, reconstructs both state digests and recomputes the summaries and comparisons without running benchmarks.

```sh
d=experiments/research-publication/results/todo
out=$(mktemp -d)
python3 "$d/analyze.py" "$out/analysis"
diff -r "$d/analysis" "$out/analysis"
```

- `analysis/verification.json` records artifact hashes, source checks, digests and counts.
- `analysis/summaries.csv` has 540 phase and action summary rows with ms units.
- `analysis/ratios.csv` has 1,080 per-window comparisons of median, p95 and max, with the candidate and baseline values and candidate/baseline ratio.

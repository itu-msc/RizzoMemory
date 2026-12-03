# Todo browser results

The lean-ready candidate `7f8980f` did not establish a general browser latency or memory improvement over the default experimental baseline `c299016`. Model updates were already small relative to storage and rendering work. The most reproducible large-list latency improvement was the direct DOM edit action, but the exact source of that improvement is not isolated. The candidate increased the Wasm file size by 27.6%.

## Scope and correctness

Both builds use the same todo model, C host API, storage format, renderers and React 19.3.1. Both the direct DOM and React paths call the Rizzo Wasm model. React is not a JavaScript engine baseline. The build profiles differ as described in [README.md](README.md); the experiment does not isolate a single profile flag or compiler change.

Both revisions passed the ten valid-input Playwright oracle cases. The two malformed-storage cases were excluded. The deterministic verification replay passed all six count/renderer cases per revision, including state, subscriptions, reload, next ID and disposal. The two timing blocks also passed their state checks. The final state SHA-256 matches across revisions and renderers for each size and mode, and across both timing blocks:

| Rows | Verification hash | Timing hash |
|---:|---|---|
| 50 | `74802c034c01e89dbb597633e6088cdc70b431eedc4e3d493c3cacaaa66a30ea` | Not measured |
| 500 | `6ad1f765135882272696153885ba7b0bcb55113720046a62f4ddb37dd0f22b58` | `854bc457a092d4e92274c5e6c9c7da471e68ebc1c9bd71979b078c3e452c94af` |
| 5,000 | `ccf6468ded219eef09b095efb29724cc56b0031c171185423636a60fc1118687` | `a735de77db5b936f7192a0f9ba31f7e6cbc1b7b1cfec6820bf247e60dd750734` |

Each timing page uses eight warmup cycles plus 30 retained cycles at 500 rows or 12 at 5,000 rows, with six actions per cycle and a separate no-op frame sample per cycle. Thus each size/renderer/action has 60 or 24 retained samples per revision across two blocks. The timing run contains 1,176 retained samples per revision, of which 1,008 are actions. Block 1 ran baseline then candidate, DOM then React. Block 2 reversed both orders. The 500-row target is ID 250; the 5,000-row target is ID 1. The initial live-signal count was two in every verification and timing replay. Only natural-frame passes were collected. Chromium 159.0.8154.6, Node 24.21.0, Vite 8.4.0, AMD Ryzen 5 8600G, viewport 1280 by 720.

## Action timing

All table cells show baseline / candidate medians in milliseconds, pooled by action, renderer and size across the two blocks. The median is calculated from the raw samples, not from block medians. The clock resolves approximately 0.005 ms, so differences of one tick in the shortest phases are not persuasive.

- Update measures the call into `_todo_step`, including host event construction, not just the scheduler.
- Transfer includes input encoding/copy, delta or snapshot reads, decoding and JS mirror updates.
- Persist includes JSON serialization and synchronous localStorage writes, not a disk flush.
- Subscriber measures the raw `commit` field. Direct DOM mutates the DOM in the subscriber; React can render and commit later. These are not equivalent DOM-only measurements.
- Sync measures the synthetic click. Microtask extends through the first awaited microtask continuation. Neither guarantees paint or React completion. rAF measures adjacent animation frame callback intervals, not presentation latency.

### 500 rows, DOM

| Action | Update | Transfer | Persist | Subscriber | Sync | Microtask | rAF |
|---|---:|---:|---:|---:|---:|---:|---:|
| add | 0.010/0.010 | 0.058/0.060 | 0.085/0.085 | 0.140/0.145 | 0.370/0.373 | 0.373/0.373 | 16.665/16.665 |
| delete | 0.015/0.015 | 0.030/0.030 | 0.085/0.080 | 0.135/0.140 | 0.305/0.305 | 0.305/0.305 | 16.665/16.665 |
| toggle | 0.030/0.030 | 0.010/0.010 | 0.070/0.070 | 0.020/0.020 | 0.165/0.167 | 0.165/0.170 | 16.665/16.665 |
| edit | 0.035/0.035 | 0.035/0.035 | 0.115/0.115 | 0.020/0.020 | 1.245/1.235 | 1.248/1.240 | 16.665/16.665 |
| filterActive | 0.015/0.015 | 0.050/0.055 | 0.097/0.100 | 2.780/2.818 | 2.973/3.025 | 2.975/3.027 | 16.665/16.665 |
| filterAll | 0.015/0.015 | 0.045/0.048 | 0.095/0.100 | 1.887/1.950 | 2.072/2.137 | 2.072/2.142 | 16.665/16.665 |

### 500 rows, React

| Action | Update | Transfer | Persist | Subscriber | Sync | Microtask | rAF |
|---|---:|---:|---:|---:|---:|---:|---:|
| add | 0.010/0.010 | 0.055/0.055 | 0.090/0.087 | 0.010/0.010 | 0.300/0.305 | 0.702/0.700 | 16.665/16.665 |
| delete | 0.015/0.015 | 0.030/0.030 | 0.090/0.085 | 0.015/0.015 | 0.233/0.235 | 0.582/0.592 | 16.665/16.665 |
| toggle | 0.030/0.030 | 0.010/0.010 | 0.070/0.070 | 0.010/0.010 | 0.423/0.397 | 0.428/0.403 | 16.665/16.665 |
| edit | 0.030/0.030 | 0.030/0.030 | 0.115/0.115 | 0.010/0.010 | 0.480/0.523 | 0.705/0.748 | 16.665/16.665 |
| filterActive | 0.015/0.015 | 0.060/0.055 | 0.105/0.100 | 0.010/0.010 | 0.275/0.255 | 2.017/1.968 | 16.665/16.665 |
| filterAll | 0.010/0.015 | 0.050/0.045 | 0.100/0.100 | 0.010/0.010 | 0.252/0.255 | 3.078/3.070 | 16.665/16.665 |

### 5,000 rows, DOM

| Action | Update | Transfer | Persist | Subscriber | Sync | Microtask | rAF |
|---|---:|---:|---:|---:|---:|---:|---:|
| add | 0.010/0.010 | 0.168/0.170 | 0.888/0.760 | 0.565/0.565 | 1.750/1.670 | 1.755/1.678 | 16.665/16.665 |
| delete | 0.015/0.015 | 0.150/0.157 | 0.895/0.833 | 0.590/0.610 | 1.720/1.692 | 1.725/1.692 | 16.665/16.665 |
| toggle | 0.185/0.185 | 0.020/0.015 | 1.093/1.060 | 0.030/0.030 | 1.387/1.340 | 1.387/1.340 | 16.665/16.665 |
| edit | 0.202/0.190 | 0.040/0.035 | 1.090/1.040 | 0.025/0.020 | 9.600/8.812 | 9.605/8.815 | 16.665/16.665 |
| filterActive | 0.010/0.015 | 0.255/0.248 | 1.017/1.020 | 22.773/23.400 | 24.018/24.655 | 24.020/24.657 | 33.330/33.330 |
| filterAll | 0.010/0.015 | 0.180/0.163 | 0.840/0.978 | 18.148/17.808 | 19.320/19.065 | 19.325/19.067 | 100.000/100.000 |

### 5,000 rows, React

| Action | Update | Transfer | Persist | Subscriber | Sync | Microtask | rAF |
|---|---:|---:|---:|---:|---:|---:|---:|
| add | 0.010/0.010 | 0.163/0.150 | 0.892/0.863 | 0.015/0.010 | 1.255/1.175 | 2.665/2.522 | 16.665/16.665 |
| delete | 0.015/0.015 | 0.150/0.145 | 1.060/1.150 | 0.015/0.015 | 1.335/1.420 | 2.642/2.638 | 16.665/16.665 |
| toggle | 0.188/0.183 | 0.015/0.015 | 1.080/1.215 | 0.015/0.015 | 2.087/2.205 | 2.090/2.210 | 16.665/16.665 |
| edit | 0.175/0.180 | 0.030/0.030 | 1.350/1.358 | 0.015/0.015 | 1.917/1.933 | 2.545/2.540 | 16.665/16.665 |
| filterActive | 0.015/0.015 | 0.250/0.240 | 1.125/1.220 | 0.015/0.015 | 1.500/1.635 | 14.295/14.270 | 16.670/16.670 |
| filterAll | 0.010/0.012 | 0.170/0.158 | 1.163/1.085 | 0.015/0.015 | 1.448/1.385 | 24.710/24.317 | 116.660/116.660 |

At 500 rows the largest pooled update median is 0.035 ms, and sync and microtask medians are under 3.1 ms. The small differences do not indicate a general speedup. At 5,000 rows, add/delete/filter updates are still 0.010 to 0.015 ms; toggle/edit updates are 0.175 to 0.202 ms. For these latter actions the full storage write is much larger than the model update. At 5,000 rows direct DOM filter changes spend about 18 to 23 ms in synchronous subscriber notification alone. React filter notification takes about 0.015 ms, but the microtask interval reaches 14 to 25 ms. Direct DOM edit has a large gap between the four model phases and sync; the timing does not separate other click-handler work and layout costs. Do not add or subtract independently computed medians to attribute that gap.

The following block comparisons show how the apparent changes hold up after reversal. All pairs are baseline / candidate medians in ms.

| 5,000-row case, metric | Block 1 | Block 2 |
|---|---:|---:|
| DOM add sync | 1.700/1.670 | 1.808/1.647 |
| DOM delete sync | 1.633/1.732 | 1.767/1.600 |
| DOM toggle update | 0.183/0.192 | 0.192/0.180 |
| DOM edit update | 0.225/0.188 | 0.195/0.192 |
| DOM edit sync | 9.767/8.775 | 9.270/8.830 |
| DOM filterActive sync | 24.567/24.643 | 23.525/24.777 |
| React toggle persist | 1.048/1.210 | 1.185/1.262 |
| React filterActive sync | 1.515/1.552 | 1.470/1.640 |
| React filterAll microtask | 24.852/24.040 | 24.613/24.815 |
| React filterActive rAF | 33.330/16.670 | 16.665/16.670 |

- DOM edit sync falls by 8.2% pooled, with reductions in both blocks (10.2% and 4.7%). Its update phase falls by 0.012 ms pooled, far less than the 0.788 ms sync difference. The update difference also shrinks in block 2. Pooled edit sync p95 is 10.52/9.37 ms, with a 25.86/9.50 ms maximum. Despite that baseline outlier, all retained edit frame gaps are under 16.7 ms. DOM add shows a smaller repeated sync improvement with unchanged update and lower storage medians, but its sync p95 is 2.13/2.18 ms.
- DOM filterActive is slower in both blocks, with a pooled sync increase of 2.7%. DOM delete and toggle have reversals. React toggle has higher persistence and sync medians in both blocks despite a slightly lower model update median. The React filterAll microtask and filterActive frame comparisons reverse or disappear after the order change.
- The results demonstrate sensitivity to non-model costs, block and renderer. They do not establish the cause of any of these secondary changes.

### Frame distributions

The pooled no-op rAF median is 16.665 ms and p95 is 16.670 ms in every case. No no-op or 500-row action exceeds 16.7 ms in either revision. The following table shows the 5,000-row action distribution, including the exact number of samples above 16.7 ms out of 24 per revision. All p95 values use nearest rank. The table preserves frame outliers that the medians omit.

| Renderer | Action | Median ms | p95 ms | Max ms | >16.7 ms, count |
|---|---|---:|---:|---:|---:|
| dom | add | 16.665/16.665 | 33.330/33.335 | 33.330/33.335 | 3/4 |
| dom | delete | 16.665/16.665 | 16.670/16.670 | 16.670/16.670 | 0/0 |
| dom | toggle | 16.665/16.665 | 16.670/16.670 | 16.670/16.670 | 0/0 |
| dom | edit | 16.665/16.665 | 16.670/16.670 | 16.670/16.670 | 0/0 |
| dom | filterActive | 33.330/33.330 | 50.000/50.000 | 50.000/50.000 | 24/24 |
| dom | filterAll | 100.000/100.000 | 149.995/133.325 | 183.325/149.995 | 24/24 |
| react | add | 16.665/16.665 | 33.330/33.330 | 33.335/33.335 | 2/2 |
| react | delete | 16.665/16.665 | 16.670/16.670 | 33.330/16.670 | 1/0 |
| react | toggle | 16.665/16.665 | 16.670/16.670 | 16.670/16.670 | 0/0 |
| react | edit | 16.665/16.665 | 16.670/16.670 | 16.670/16.670 | 0/0 |
| react | filterActive | 16.670/16.670 | 50.000/33.335 | 50.000/49.995 | 10/8 |
| react | filterAll | 116.660/116.660 | 116.665/116.665 | 116.665/133.330 | 24/24 |

At 5,000 rows every DOM filterActive and filterAll sample exceeds 16.7 ms, as does every React filterAll sample. Returning to All takes roughly six or seven nominal frame intervals in both revisions. React filterActive exceeds the budget in 10/24 baseline and 8/24 candidate samples (block 1: 7/12 vs 5/12, block 2: 3/12 vs 3/12). The lower candidate DOM filterAll p95 and max do not change its median or budget miss count. These are observed frame callback gaps, not FPS or painted latency. The synthetic click and fixed action sequence do not model real user input distribution.

## Startup

One startup block ran ten fresh contexts per size and renderer per revision, within each revision's Chromium process. Readiness is navigation start to the MutationObserver mark when the root loses aria-busy, including local asset loading, instantiation, seeded state restore, initial snapshot and view mount. It is not an isolated engine startup time or paint measure.

| Rows | Renderer | Ready median ms | Ready min to max ms |
|---:|---|---:|---:|
| 500 | dom | 48.35/44.88 | 41.88 to 73.71 / 42.80 to 60.01 |
| 500 | react | 69.78/71.64 | 67.98 to 71.43 / 68.83 to 81.65 |
| 5,000 | dom | 99.21/100.32 | 97.26 to 110.10 / 97.41 to 102.58 |
| 5,000 | react | 146.74/146.86 | 141.49 to 151.35 / 143.83 to 154.64 |

Only the 500-row DOM median is lower for the candidate. The baseline distribution is wider there, and ranges overlap for all four cases. The two 5,000-row medians are within 1.2 ms. No reverse startup block was retained, so these small differences do not establish a startup improvement or regression.

Asset sizes are stable across the startup samples and row counts. Resource Timing transfer bytes include response overhead and depend on the local HTTP encoding. The sums below are the resource entries only, excluding the HTML navigation response.

| Asset | Decoded bytes, baseline / candidate | Transfer bytes, baseline / candidate |
|---|---:|---:|
| Wasm | 51,802/66,111 | 21,666/27,336 |
| Common todo JS | 50,694/50,694 | 18,213/18,215 |
| CSS | 2,566/2,566 | 1,225/1,225 |
| DOM renderer JS | 5,136/5,136 | 2,312/2,312 |
| React renderer JS | 222,651/222,651 | 69,103/69,103 |
| DOM total | 110,198/124,507 | 43,416/49,088 |
| React total | 327,713/342,022 | 110,207/115,879 |

The generated Wasm is 14,309 bytes larger. The measured local transfer increases by 5,670 bytes for Wasm and 5,672 bytes in total per page. The renderer JS and CSS hashes are identical.

## Memory

One fresh page per size/renderer/revision was sampled after a CDP garbage collection at ready, after the fixed 12-action replay and after disposal. These are snapshots, not replicated distributions. Wasm linear-memory capacity is exactly 17,891,328 bytes (17.0625 MiB) for both revisions at every stage of all four cases. That capacity is not live allocations or resident memory.

The CDP V8 used heap and embedder heap below are separate fields. Do not add them to Wasm capacity. Values are decimal MB, rounded to two places. Each cell shows baseline / candidate.

| Rows | Renderer | Stage | V8 used MB | Embedder used MB | Nodes | Event listeners |
|---:|---|---|---:|---:|---:|---:|
| 500 | dom | ready | 2.08/2.08 | 5.22/5.22 | 8,101/8,101 | 1,522/1,522 |
| 500 | dom | afterReplay | 2.25/2.25 | 5.40/5.40 | 8,101/8,101 | 1,522/1,522 |
| 500 | dom | afterDispose | 1.90/1.90 | 2.84/3.33 | 31/31 | 14/14 |
| 500 | react | ready | 4.18/4.17 | 5.14/4.95 | 5,050/5,050 | 1,664/1,664 |
| 500 | react | afterReplay | 4.78/4.78 | 5.12/5.12 | 5,050/5,050 | 1,664/1,664 |
| 500 | react | afterDispose | 2.88/2.88 | 2.75/3.27 | 24/24 | 159/159 |
| 5,000 | dom | ready | 5.43/5.47 | 47.30/47.30 | 80,101/80,101 | 15,022/15,022 |
| 5,000 | dom | afterReplay | 5.57/5.58 | 47.79/47.80 | 80,101/80,101 | 15,022/15,022 |
| 5,000 | dom | afterDispose | 1.94/1.94 | 2.39/2.41 | 31/31 | 14/14 |
| 5,000 | react | ready | 20.38/20.38 | 46.26/46.26 | 50,050/50,050 | 15,164/15,164 |
| 5,000 | react | afterReplay | 21.26/21.25 | 46.71/46.71 | 50,050/50,050 | 15,164/15,164 |
| 5,000 | react | afterDispose | 2.92/2.92 | 3.16/3.16 | 24/24 | 159/159 |

Node, listener and document counts match at each stage within each renderer across revisions. V8 used heap stays close across revisions. At 500 rows the candidate has about 0.5 MB more embedder heap after disposal for both renderers; at 5,000 rows that difference is absent. The CDP backing-storage snapshots differ by at most two bytes between the revisions; V8 total heap capacity differs at some stages without a consistent direction. Disposal removes model subscriptions, signals and almost all row nodes but does not shrink linear-memory capacity. One snapshot per case does not establish a live-memory reduction, leak or total process-memory change.

## Reproduce summary

Run `python3 summarize.py` in this directory to regenerate per-block and pooled counts, minimum, quartiles, median, nearest-rank p95, maximum, and the number above 16.7 ms for timing fields. This script also reports per-resource load durations and byte counts, startup readiness distributions, exact CDP fields and verification hashes. It reads retained JSON only. Verify the raw inputs with `sha256sum -c raw-results.sha256`; build and correctness evidence hashes are in `evidence.sha256`. No additional browser runs or product changes were made for this analysis.

# Keyed list benchmark

The recorded run compares `7dcb852` with `c379e29`. Run these commands from the repository root. They use the existing local browser lane and extract the old sources into a temporary directory.

```sh
set -euo pipefail
lane=/tmp/rizzo-web.hFZAnf
export PATH="$lane:$PATH"
export OPAMROOT="$lane/opam-root" OPAMSWITCH=web OPAMSAFE=1
export EM_CONFIG="$lane/emsdk-4.0.10/.emscripten"
export EMCC="$lane/emsdk-4.0.10/upstream/emscripten/emcc" EM_FROZEN_CACHE=1
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$lane/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
npm --prefix web ci --offline --cache "$lane/npm-cache" --no-audit --no-fund

baseline=$(mktemp -d /tmp/rizzo-web-baseline.XXXXXX)
evidence=$(mktemp -d /tmp/rizzo-web-results.XXXXXX)
git archive 7dcb852 | tar -xf - -C "$baseline"
opam exec -- dune build --disable-promotion @install
RIZZOC="$PWD/_build/install/default/bin/rizzoc" npm --prefix "$baseline/web" run build:wasm
"$EMCC" -O2 --no-entry \
  -I "$baseline/src/runtime" -I "$baseline/web/.build" "$baseline/web/host.c" \
  -sMODULARIZE=1 -sEXPORT_ES6=1 -sENVIRONMENT=web -sWASM_BIGINT=1 \
  -sSTACK_SIZE=1048576 -sALLOW_MEMORY_GROWTH=1 -sABORTING_MALLOC=0 \
  -sEXPORTED_RUNTIME_METHODS=HEAPU8 \
  -sEXPORTED_FUNCTIONS=_web_start,_web_step,_web_total,_web_doubled,_web_list_step,_web_list_size,_web_list_key,_web_heap_size,_web_dispose \
  -o "$baseline/web/src/generated/rizzo.mjs"
node "$baseline/web/tests/wasm-smoke.mjs"
npm --prefix web test -- --workers=1 2>&1 | tee "$evidence/web-test.log"
node web/bench/run.mjs --baseline "$baseline/web" \
  --output "$evidence/chromium-isolated.json" --warmup 12 --repetitions 60 \
  | tee "$evidence/chromium-isolated.log"
```

The baseline's default 64 KiB stack trapped during reverse at 1,000 and 5,000 rows. The benchmark rebuilds the old host with the current 1 MiB stack and matching heap settings. Both use the same Rizzo model, compiler, optimization level, and renderers.

## Method

Warmup defaults to 5 cycles and accepts zero. Measured repetitions default to 30. Run without other builds or browser jobs. The runner stages the inputs in a temporary directory, builds them with production Vite, and serves the build on loopback. Both model variants use the current `mountDomView` and `mountReactView` source and the same production React 19 bundle.

One Chromium instance runs all 12 cases in sequence, with a fresh page and a single mounted renderer in each case. The runner visits 100, 1,000, and 5,000 rows in that order. At 100 and 5,000 rows it runs baseline DOM, current DOM, current React, and baseline React. It reverses that order at 1,000 rows.

The model grows to the target size before the renderer mounts. Each cycle increments the counter by one with the same keys, reverses the list, inserts one row, and deletes the first row. An untimed delete undoes the measured insert and an untimed insert restores the size after the measured delete. Each measured dispatch starts at the stated row count. The runner yields to a browser frame between cycles. Halfway through a case it types into an input with Playwright, reverses the list, and checks row identity, input identity, text, and focus. It clears focus and restores the order before continuing. This edit and the two reversals are outside the timed intervals. Final assertions cover the published model and rendered counter and list, subscriber cleanup, and model disposal.

The runner records three durations in milliseconds for each measured dispatch.

- `wasmMs` is the time between entering and returning from the call to `_web_step` or `_web_list_step`.
- `snapshotMs` is the time from the end of the Wasm update call to entry into the first store subscriber. It includes list reads or copies and any conversion and freezing done by the model.
- `rendererMs` is the time from that subscriber to the return of `flushSync`, which encloses the complete dispatch in both cases. It includes store notification, DOM updates or React reconciliation, and synchronous commit work. It excludes browser paint.

The phases include timer and instrumentation overhead. The preview enables cross-origin isolation for finer clock resolution. Short operations can still register zero. Dispatch validation before the Wasm update, initial mount, and teardown are outside the phases. The runner prints the median and nearest-rank p95 for each action and phase. The JSON includes sample counts, unrounded samples, case order, runtime versions, and input file hashes.

## Recorded results

The December 1, 2026 run used headless Chromium 159.0.8154.6, React 19.3.1, Vite 8.4.0, Node 24.21.0, and Emscripten 4.0.10 on Linux x86-64 on an AMD Ryzen 5 8600G host. It ran 12 warm-up cycles and 60 measured cycles in each of 12 cases. That gives 60 samples per action per case and 2,880 measured actions in total. The p95 is the 57th ordered sample in each group.

At 5,000 rows the median snapshot phase took 15.125 to 15.198 ms with the old export and 0.168 to 0.195 ms with the new export. With the new export, the median reverse commit took 72.857 ms in direct DOM and 80.690 ms in React. The Wasm reverse itself took about 0.24 ms in each. The single update, insert, and delete commits took under 0.7 ms in direct DOM and 5.7 to 6.5 ms in React.

Each cell is median / p95 in milliseconds.

### 100 rows

| Renderer | Action | Wasm old | Wasm new | Snapshot old | Snapshot new | Commit old | Commit new |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| DOM | Add 1 | 0.010 / 0.015 | 0.010 / 0.015 | 0.025 / 0.035 | 0.020 / 0.030 | 0.035 / 0.055 | 0.030 / 0.055 |
| DOM | Reverse | 0.010 / 0.015 | 0.010 / 0.015 | 0.015 / 0.020 | 0.005 / 0.015 | 0.363 / 0.430 | 0.353 / 0.465 |
| DOM | Insert | 0.000 / 0.005 | 0.005 / 0.005 | 0.015 / 0.020 | 0.005 / 0.015 | 0.035 / 0.050 | 0.035 / 0.045 |
| DOM | Delete | 0.000 / 0.005 | 0.000 / 0.005 | 0.015 / 0.020 | 0.005 / 0.010 | 0.010 / 0.020 | 0.010 / 0.020 |
| React | Add 1 | 0.010 / 0.020 | 0.010 / 0.020 | 0.025 / 0.040 | 0.020 / 0.030 | 0.225 / 0.305 | 0.222 / 0.300 |
| React | Reverse | 0.010 / 0.015 | 0.010 / 0.015 | 0.015 / 0.020 | 0.010 / 0.015 | 0.505 / 0.555 | 0.510 / 0.665 |
| React | Insert | 0.005 / 0.010 | 0.005 / 0.010 | 0.015 / 0.020 | 0.010 / 0.010 | 0.150 / 0.185 | 0.153 / 0.175 |
| React | Delete | 0.000 / 0.005 | 0.000 / 0.005 | 0.015 / 0.015 | 0.005 / 0.010 | 0.115 / 0.155 | 0.115 / 0.150 |

### 1,000 rows

| Renderer | Action | Wasm old | Wasm new | Snapshot old | Snapshot new | Commit old | Commit new |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| DOM | Add 1 | 0.010 / 0.025 | 0.010 / 0.025 | 0.700 / 0.795 | 0.063 / 0.090 | 0.170 / 0.265 | 0.205 / 0.355 |
| DOM | Reverse | 0.050 / 0.070 | 0.055 / 0.080 | 0.675 / 0.720 | 0.040 / 0.115 | 5.763 / 8.300 | 5.640 / 8.600 |
| DOM | Insert | 0.005 / 0.010 | 0.005 / 0.010 | 0.678 / 0.750 | 0.040 / 0.065 | 0.130 / 0.270 | 0.130 / 0.230 |
| DOM | Delete | 0.000 / 0.005 | 0.000 / 0.005 | 0.670 / 0.730 | 0.035 / 0.060 | 0.090 / 0.230 | 0.090 / 0.130 |
| React | Add 1 | 0.015 / 0.020 | 0.015 / 0.025 | 0.700 / 0.785 | 0.070 / 0.120 | 1.255 / 1.730 | 1.430 / 1.845 |
| React | Reverse | 0.050 / 0.070 | 0.050 / 0.070 | 0.675 / 0.765 | 0.040 / 0.070 | 7.817 / 9.180 | 7.880 / 9.420 |
| React | Insert | 0.005 / 0.010 | 0.005 / 0.015 | 0.680 / 0.730 | 0.045 / 0.075 | 1.030 / 1.455 | 1.070 / 1.415 |
| React | Delete | 0.000 / 0.005 | 0.000 / 0.010 | 0.675 / 0.750 | 0.040 / 0.065 | 0.970 / 1.475 | 0.993 / 1.215 |

### 5,000 rows

| Renderer | Action | Wasm old | Wasm new | Snapshot old | Snapshot new | Commit old | Commit new |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| DOM | Add 1 | 0.015 / 0.025 | 0.015 / 0.025 | 15.198 / 15.990 | 0.195 / 0.410 | 0.660 / 0.850 | 0.688 / 0.945 |
| DOM | Reverse | 0.257 / 0.390 | 0.228 / 0.330 | 15.152 / 16.415 | 0.170 / 0.195 | 78.973 / 127.730 | 72.857 / 126.410 |
| DOM | Insert | 0.010 / 0.015 | 0.010 / 0.015 | 15.145 / 15.405 | 0.185 / 0.220 | 0.643 / 0.745 | 0.665 / 0.900 |
| DOM | Delete | 0.005 / 0.010 | 0.000 / 0.005 | 15.125 / 15.460 | 0.168 / 0.190 | 0.550 / 0.780 | 0.465 / 0.880 |
| React | Add 1 | 0.015 / 0.025 | 0.015 / 0.025 | 15.180 / 15.515 | 0.190 / 0.215 | 7.058 / 9.595 | 6.485 / 7.695 |
| React | Reverse | 0.238 / 0.315 | 0.245 / 0.320 | 15.153 / 15.470 | 0.175 / 0.195 | 89.158 / 116.225 | 80.690 / 107.205 |
| React | Insert | 0.010 / 0.015 | 0.010 / 0.015 | 15.148 / 15.510 | 0.185 / 0.200 | 6.863 / 7.810 | 5.942 / 7.305 |
| React | Delete | 0.010 / 0.015 | 0.010 / 0.015 | 15.175 / 15.525 | 0.180 / 0.195 | 6.475 / 8.390 | 5.748 / 6.255 |

## Verification and limits

The production app passed all 12 Chromium tests at its usual routes, `/` and `/?renderer=dom`. The new browser test checks edits through growth to 131 rows, focus across reversals, disposal, and restart. The Node smoke test also passed, including growth to 1,027 keys. All benchmark cases passed the focused edit, final state, and teardown checks.

The timings come from one serial run on one host. The benchmark forces synchronous React commits and times the rendering code through its return. It does not measure paint, asynchronously scheduled React work, initial buffer allocation, or the real input event path. It does not establish a memory limit or browser behavior outside headless Chromium. Treat variations in commit times between ABI builds as run variation, since both use the same renderer code.

The raw JSON for this run has SHA-256 `7e8dac8571cb6bbb1e7a096435203d62cfb41021c8264f79eafb38965d9ed67b`.

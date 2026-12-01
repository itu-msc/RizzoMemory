# To-do interaction profile

## Run

Use the browser lane environment described in the [run guide](../README.md#browser-lane-commands). From the repository root, run:

```sh
npm --prefix web run build
node web/bench/todo.mjs --output /tmp/rizzo-todo-profile.json
```

The runner starts an ephemeral loopback preview of the production bundle. It seeds a fresh browser context with synthetic tasks, half complete. It invokes the app's buttons and forms in the page, with setup and correctness checks outside the timed interval. Each add has an unmeasured delete to keep the size constant. Toggle and edit use the middle ID at 50 and 500 tasks and the oldest ID at 5,000. The filter alternates between All and Active. The harness checks visible order, remaining count, subscription counts and disposal.

Each action has eight warmups and 30 measured samples at 50 and 500 tasks. The 5,000-task stress run has eight warmups and 12 measured samples per action. The runner repeats the actions in a second pass for forced layout and reports medians and nearest-rank p95 values in milliseconds. At 12 samples, p95 is the maximum. The JSON file preserves the individual measurements and environment metadata.

- **Update** measures the Wasm action call. **Transfer** includes UTF-8 conversion, the Wasm export and the cache update. Filter visibility runs as compiled Rizzo during the export and lands in transfer.
- **Publication** measures synchronous store notifications. It includes the direct DOM updates driven by the store. React schedules its rendering separately. **Persistence** measures encoding and writing the complete JSON save to `localStorage`.
- **Event** measures the browser event and one microtask checkpoint, including any view work that has run by then. **Layout** measures a forced geometry read in a separate pass. **Frame** measures the interval between consecutive `requestAnimationFrame` callbacks around the action. The no-op uses the same sampling code without triggering an event. These measurements do not directly measure paint or physical input latency.

## Baseline at `8d78101`

This run used headless Chromium 159.0.8154.6, Node 24.21.0 and Vite 8.4.0 on an AMD Ryzen 5 8600G with a 1280 × 720 viewport. The loopback server used cross-origin isolation for timer precision. This is a single machine and browser. It excludes startup and reload timings, physical input and platform accessibility testing.

### 50 and 500 tasks

Median / p95 in milliseconds. No measured event at either size exceeded 16.7 ms. The highest event p95 was 4.300 ms for React's Active to All at 500 tasks. The highest layout p95 was 5.575 ms for the same action in direct DOM. The no-op and all measured actions had a next-frame p95 of 16.670 ms.

| Tasks | View | Action | Update | Transfer | Publication | Persistence | Event | Layout | Frame |
| ---: | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 50 | DOM | No-op |  |  |  |  | 0.000 / 0.005 | 0.005 / 0.010 | 16.665 / 16.670 |
| 50 | DOM | Add | 0.010 / 0.015 | 0.045 / 0.070 | 0.115 / 0.160 | 0.035 / 0.045 | 0.270 / 0.330 | 0.293 / 0.505 | 16.665 / 16.670 |
| 50 | DOM | Toggle | 0.015 / 0.020 | 0.012 / 0.025 | 0.015 / 0.025 | 0.030 / 0.045 | 0.110 / 0.145 | 0.123 / 0.155 | 16.665 / 16.670 |
| 50 | DOM | Edit | 0.015 / 0.025 | 0.035 / 0.045 | 0.015 / 0.020 | 0.040 / 0.075 | 0.545 / 0.670 | 0.000 / 0.010 | 16.665 / 16.670 |
| 50 | DOM | All to Active | 0.010 / 0.030 | 0.018 / 0.030 | 0.390 / 0.425 | 0.048 / 0.070 | 0.502 / 0.560 | 0.160 / 0.200 | 16.665 / 16.670 |
| 50 | DOM | Active to All | 0.010 / 0.015 | 0.015 / 0.040 | 0.330 / 0.395 | 0.050 / 0.065 | 0.447 / 0.515 | 0.715 / 0.775 | 16.665 / 16.670 |
| 50 | React | No-op |  |  |  |  | 0.000 / 0.005 | 0.000 / 0.005 | 16.665 / 16.670 |
| 50 | React | Add | 0.010 / 0.020 | 0.040 / 0.050 | 0.010 / 0.015 | 0.035 / 0.055 | 0.482 / 0.555 | 0.300 / 0.395 | 16.665 / 16.670 |
| 50 | React | Toggle | 0.015 / 0.030 | 0.010 / 0.015 | 0.010 / 0.020 | 0.030 / 0.045 | 0.322 / 0.405 | 0.110 / 0.130 | 16.665 / 16.670 |
| 50 | React | Edit | 0.015 / 0.025 | 0.030 / 0.040 | 0.010 / 0.015 | 0.040 / 0.045 | 0.602 / 0.705 | 0.205 / 0.300 | 16.665 / 16.670 |
| 50 | React | All to Active | 0.010 / 0.015 | 0.015 / 0.020 | 0.010 / 0.070 | 0.035 / 0.045 | 0.502 / 0.650 | 0.165 / 0.205 | 16.665 / 16.670 |
| 50 | React | Active to All | 0.010 / 0.015 | 0.015 / 0.085 | 0.010 / 0.020 | 0.035 / 0.055 | 0.770 / 1.115 | 0.712 / 0.810 | 16.665 / 16.670 |
| 500 | React | No-op |  |  |  |  | 0.000 / 0.010 | 0.005 / 0.010 | 16.665 / 16.670 |
| 500 | React | Add | 0.010 / 0.015 | 0.055 / 0.065 | 0.010 / 0.015 | 0.082 / 0.115 | 0.705 / 0.805 | 0.907 / 1.300 | 16.665 / 16.670 |
| 500 | React | Toggle | 0.020 / 0.030 | 0.010 / 0.015 | 0.010 / 0.015 | 0.080 / 0.110 | 0.415 / 0.500 | 0.118 / 0.170 | 16.665 / 16.670 |
| 500 | React | Edit | 0.020 / 0.030 | 0.030 / 0.040 | 0.010 / 0.020 | 0.100 / 0.175 | 0.707 / 0.840 | 0.780 / 0.845 | 16.665 / 16.670 |
| 500 | React | All to Active | 0.010 / 0.020 | 0.040 / 0.060 | 0.010 / 0.065 | 0.095 / 0.140 | 1.998 / 2.430 | 0.435 / 0.465 | 16.665 / 16.670 |
| 500 | React | Active to All | 0.010 / 0.015 | 0.035 / 0.060 | 0.010 / 0.015 | 0.095 / 0.135 | 2.965 / 4.300 | 4.990 / 5.535 | 16.665 / 16.670 |
| 500 | DOM | No-op |  |  |  |  | 0.000 / 0.005 | 0.005 / 0.010 | 16.665 / 16.670 |
| 500 | DOM | Add | 0.010 / 0.015 | 0.060 / 0.080 | 0.160 / 0.190 | 0.080 / 0.115 | 0.387 / 0.475 | 0.960 / 1.020 | 16.665 / 16.670 |
| 500 | DOM | Toggle | 0.020 / 0.035 | 0.010 / 0.020 | 0.020 / 0.025 | 0.070 / 0.100 | 0.168 / 0.200 | 0.230 / 0.245 | 16.665 / 16.670 |
| 500 | DOM | Edit | 0.025 / 0.035 | 0.035 / 0.045 | 0.020 / 0.030 | 0.105 / 0.130 | 1.178 / 1.330 | 0.005 / 0.005 | 16.665 / 16.670 |
| 500 | DOM | All to Active | 0.010 / 0.020 | 0.043 / 0.070 | 2.678 / 2.950 | 0.095 / 0.150 | 2.847 / 3.190 | 0.430 / 0.525 | 16.665 / 16.670 |
| 500 | DOM | Active to All | 0.010 / 0.015 | 0.040 / 0.075 | 1.862 / 2.160 | 0.095 / 0.110 | 2.022 / 2.385 | 5.070 / 5.575 | 16.665 / 16.670 |

### 5,000-task stress

Active to All mounted 2,500 rows. It exceeded 16.7 ms of event time in 12 of 12 samples in each view. All to Active also exceeded that threshold in 12 of 12 direct DOM samples and one of 12 React samples. The Active to All transfer p95 was at most 0.315 ms. The larger costs were mounting rows and browser layout. The direct DOM publication p95 was 19.735 ms. The layout p95 was 67.575 ms for direct DOM and 70.950 ms for React.

| Tasks | View | Action | Update | Transfer | Publication | Persistence | Event | Layout | Frame |
| ---: | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 5000 | DOM | No-op |  |  |  |  | 0.000 / 0.005 | 0.002 / 0.010 | 16.665 / 16.670 |
| 5000 | DOM | Add | 0.010 / 0.015 | 0.192 / 0.265 | 0.603 / 0.885 | 0.723 / 1.330 | 1.662 / 2.180 | 9.855 / 10.870 | 16.665 / 16.670 |
| 5000 | DOM | Toggle | 0.150 / 0.195 | 0.015 / 0.025 | 0.030 / 0.035 | 0.910 / 1.280 | 1.160 / 1.580 | 0.590 / 0.825 | 16.668 / 16.670 |
| 5000 | DOM | Edit | 0.150 / 0.160 | 0.035 / 0.040 | 0.020 / 0.030 | 0.920 / 0.950 | 8.097 / 8.905 | 0.008 / 0.010 | 16.665 / 16.670 |
| 5000 | DOM | All to Active | 0.010 / 0.015 | 0.248 / 0.325 | 23.822 / 38.985 | 1.015 / 13.805 | 25.712 / 40.720 | 2.865 / 3.115 | 33.335 / 66.670 |
| 5000 | DOM | Active to All | 0.010 / 0.015 | 0.163 / 0.315 | 18.067 / 19.735 | 1.012 / 1.275 | 19.482 / 21.015 | 62.468 / 67.575 | 116.660 / 116.665 |
| 5000 | React | No-op |  |  |  |  | 0.002 / 0.005 | 0.005 / 0.010 | 16.665 / 16.670 |
| 5000 | React | Add | 0.010 / 0.015 | 0.180 / 0.205 | 0.015 / 0.020 | 0.988 / 1.330 | 2.840 / 3.300 | 12.825 / 16.095 | 16.665 / 33.335 |
| 5000 | React | Toggle | 0.148 / 0.185 | 0.017 / 0.025 | 0.018 / 0.025 | 1.050 / 1.575 | 2.012 / 2.415 | 0.618 / 0.750 | 16.665 / 16.670 |
| 5000 | React | Edit | 0.145 / 0.170 | 0.030 / 0.035 | 0.013 / 0.015 | 1.020 / 1.330 | 2.193 / 2.355 | 13.475 / 14.105 | 16.665 / 16.670 |
| 5000 | React | All to Active | 0.010 / 0.015 | 0.205 / 0.340 | 0.018 / 0.050 | 1.122 / 1.405 | 14.985 / 21.065 | 3.095 / 3.315 | 16.670 / 33.330 |
| 5000 | React | Active to All | 0.010 / 0.010 | 0.140 / 0.275 | 0.015 / 0.070 | 1.123 / 1.560 | 25.595 / 37.470 | 62.102 / 70.950 | 116.660 / 133.330 |

Across all six cases, the model had two linked Wasm signals. The row subscription count matched the visible row count after every filter. App disposal returned all reported counts to zero. The counts measure graph and subscription lifetime. They do not measure retained linear memory or browser heap size.

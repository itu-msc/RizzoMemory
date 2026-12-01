# Rizzo in the browser

The browser demos compile Rizzo to C with `rizzoc` and build that C and its host with Emscripten. Rizzo runs the reactive model. JavaScript sends inputs, reads snapshots, and updates the DOM or React view.

## Run locally

Use the [repository's compiler setup](../README.md#development), Node.js 24, and Emscripten. The recorded builds used Emscripten 4.0.10. Make `emcc` available on `PATH` or set `EMCC` to its absolute path. `RIZZOC` can point to a compatible prebuilt compiler from this checkout. [Emscripten installation](https://emscripten.org/docs/getting_started/downloads.html)

From the repository root:

```sh
npm --prefix web ci
npm --prefix web run dev
```

Open the loopback address that Vite prints. The default is `http://127.0.0.1:5173`.

| Route | Demo |
| --- | --- |
| `/` | The direct DOM and React views share a counter and a keyed list. Batch edits publish one snapshot. Unmount and remount a view to check its subscription independently of the model. |
| `/?renderer=dom` | The same counter and list with the direct DOM view alone. |
| `/nested.html` | Independent parent and row models. Hiding rows disposes their graphs. Showing rows creates fresh graphs. |
| `/todo.html` | Direct DOM to-do app. Rizzo owns tasks, IDs, filter and counts. JavaScript persists them in the browser's local storage. |
| `/todo.html?renderer=react` | The same to-do model with a React view. |
| `/spreadsheet.html` | Switch between the JavaScript and Rizzo Wasm engines in a shared grid. Edit an input with Enter, switch a formula's source, or attach a child and replay a seeded trace. |

## Test and build

```sh
(cd web && npx playwright install chromium)
npm --prefix web test
npm --prefix web run preview
```

The test command builds the production bundle, runs a Wasm ABI smoke test and a DOM-free spreadsheet oracle, then runs the Chromium tests against the production preview. Set `PLAYWRIGHT_CHROMIUM_EXECUTABLE` to use an existing compatible Chromium binary, or `PLAYWRIGHT_PORT` to change the test preview port.

The spreadsheet build uses scan by default. To test its ready-block variant, run:

```sh
RZ_HEAP_SCHEDULER=4 npm --prefix web run test:spreadsheet-core
```

The spreadsheet build also accepts `RIZZO_SCHEDULER` with a value of `scan`, `candidate`, `auto`, `delta`, or `ready-blocks`. `RZ_HEAP_SCHEDULER` takes precedence. To test all demo hosts with each opt-in, also give the mode to Emscripten.

```sh
for mode in 1 2 3 4; do
  RZ_HEAP_SCHEDULER="$mode" EMCC_CFLAGS="-DRZ_HEAP_SCHEDULER=$mode" npm --prefix web test
done
```

The combined revision passed the two Node checks and 35 Chromium tests per mode, including the default build. [Scheduler modes and Wasm replay comparison](../experiments/README.md)

After building the production bundle, run `node web/bench/todo.mjs` to compare warm interactions at 50, 500, and 5,000 synthetic tasks in direct DOM and React. The frame samples measure the interval between animation callbacks. The benchmark does not measure paint completion. [To-do benchmark](bench/todo.mjs)

## Spreadsheet comparison

The workbook has 128 or 1,280 rows. Each row has two integer inputs, a diamond of derived formulas, a formula that switches between the input sources, a formula driven by a shared input, and an optional child. Seeded traces exercise sparse edits, dense fan-out, source switches, child lifetimes, and repeated edits to a diamond. The workload uses fixed formulas and predefined references. Arbitrary formula text, arbitrary cell references, cycles, and simultaneous multi-channel ticks are outside its scope.

Both engines process effective edits in order and publish a shared projection once per batch if its values change. The benchmarks use a 96-cell projection. The JavaScript engine uses reverse edges and a rank-ordered dirty queue. The Wasm engine runs compiled Rizzo formulas and sends projected cells across the host bridge. The Node runner checks cell values and publications against a full recomputation before timing. The Chromium runner measures the production grid, including the bridge and synchronous DOM updates. [Workbook oracle](tests/spreadsheet-core.mjs) · [Node runner](bench/spreadsheet-node.mjs) · [Chromium runner](bench/spreadsheet-browser.mjs)

```sh
npm --prefix web run build
results=$(mktemp -d)
node web/bench/spreadsheet-node.mjs --output "$results/spreadsheet-node.json"
node web/bench/spreadsheet-browser.mjs --output "$results/spreadsheet-browser.json"
```

On the 1,280-row sparse replay, the first combined build measured a Node median total of 0.030 ms for JavaScript and 3.785 ms for scan-mode Wasm. Each engine evaluated 224 formulas, and scan checked 537,660 signals. The Chromium medians for the outer replay span were 0.080 ms and 3.880 ms respectively. Each runner collected 21 warm samples per engine. Node total includes input packing, projection and publication. Chromium's outer span also includes the replay loop and timing records. These measurements compare two implementations of this workbook. The scheduler timing table uses a core-only metric. [Measured revision](https://github.com/itu-msc/RizzoMemory/commit/6210222e6ce6612d3fb1d52b80eb7f337886ae04) · [Scheduler measurements](../experiments/README.md#representative-measurements)

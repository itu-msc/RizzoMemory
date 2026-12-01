# Rizzo in the browser

This experiment runs Rizzo in WebAssembly and displays the same snapshot in a React view and a direct DOM view. The Rizzo counter accumulates button deltas with `scan`, doubles the total with `map`, and uses `map2` to join the two branches into one output signal.

A second Rizzo signal uses `scan` to own a keyed list. It starts with keys `1, 2, 3`. Insert prepends a fresh key, reverse changes the order, and remove drops the first key. Both views use the same ordered keys.

## Run locally

Use the repository's OCaml and opam setup, a native C compiler, Node 24, and Emscripten 4.0.10. Make `opam` and `emcc` available on `PATH`. `EMCC` can point to an absolute path for `emcc`. `RIZZOC` can point to a compatible prebuilt compiler from this checkout.

From the repository root, run:

```sh
npm --prefix web ci
npm --prefix web run dev
```

Open the loopback URL printed by Vite. Try **Add 1 then 2**, unmount either view, and send another input. Remount the view to read the latest snapshot. **Dispose model** removes both views and releases both Rizzo signals. **Start model** resets the counter and list.

Type into a list row, then try **Insert item**, **Reverse list**, and **Remove first item**. The text belongs to the input for that key. **Insert, remove, then reverse** dispatches three list edits as one publication. From a fresh model, Rizzo assigns key `4`, removes it, and publishes `3, 2, 1`. The next insert gets key `5`.

Open `/?renderer=dom` to run the direct DOM view without downloading React.

Open `/nested.html` for the nested widget. Each instance has a Rizzo parent that tracks row visibility and counts, and each mounted row has its own Rizzo signal graph. Edit a number and press Enter, or toggle a row's completion. Hiding the rows releases their subscriptions and graphs. Showing them creates fresh rows with their initial values.

Open `/todo.html` for the local to-do app, or `/todo.html?renderer=react` for the React view. Enter a task and press Enter to add it. Use its checkbox to complete or reactivate it. Edit opens an input with Enter to save and Escape to cancel. All, Active, and Completed change the visible rows. Reloading restores the tasks and selected filter in the same browser origin.

Open `/spreadsheet.html` for the synthetic workbook. Edit inputs with Enter, choose a row's source, or attach a child formula. Select either engine and replay the same seeded scenarios in the shared grid. [Spreadsheet verification and results](bench/spreadsheet.md)

To build the production bundle and test it in Chromium:

```sh
cd web
npx playwright install chromium
npm test
```

Set `PLAYWRIGHT_CHROMIUM_EXECUTABLE` to use an existing compatible Chromium binary. Run `npm run preview` in `web/` to serve the built bundle locally.

## Browser lane commands

Run these commands from the repository root to use the cached dependencies, read-only opam switch, Emscripten, and Chromium in the local browser lane.

```sh
lane=/tmp/rizzo-web.hFZAnf
npm --prefix web ci --offline --cache "$lane/npm-cache" --no-audit --no-fund
export PATH="$lane:$PATH"
export OPAMROOT="$lane/opam-root" OPAMSWITCH=web OPAMSAFE=1
export EM_CONFIG="$lane/emsdk-4.0.10/.emscripten"
export EMCC="$lane/emsdk-4.0.10/upstream/emscripten/emcc" EM_FROZEN_CACHE=1
export PLAYWRIGHT_CHROMIUM_EXECUTABLE="$lane/playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell"
npm --prefix web test
```

## Verification

The production preview tests cover the Wasm response, counter batching, the DOM-only route, remounting, and disposal. [Counter tests](tests/counter.spec.js)

The keyed-list tests cover `/` and `/?renderer=dom`. Both renderers keep the same row and input nodes and preserve typed text and focus when the focused row moves. The growth test edits inputs between insert batches and reverses the 131-row list with each renderer focused in turn. Deleting the focused row clears focus. The focus tests invoke the page buttons without moving pointer focus to the controls. Both views render the final batch order after one store publication. Mutation records show that transient key `4` never reaches either DOM. Unmounting detaches the list and drops its subscription. Remounting reads the current list, and model disposal returns both subscriber and live signal counts to zero. [Keyed-list tests](tests/keyed-list.spec.js)

The Node smoke test checks 20,480 signed counter updates and 190 list steps across 10 model lifetimes. It checks ordered keys, key allocation, empty and inactive snapshots, independent channels, and live signal counts. A separate lifecycle grows the snapshot to 1,027 keys, reverses and removes keys, and checks reuse and disposal. [Wasm smoke test](tests/wasm-smoke.mjs)

The nested widget tests record DOM mutations separately from render calls, row subscriptions and Wasm signals. They also check two independent instances and focus retention. The to-do tests run the same keyboard, filtering, reload and lifetime checks against the direct DOM and React views. [Nested tests](tests/nested.spec.js), [To-do tests](tests/todo.spec.js)

The serial Chromium benchmark compares the old and new exports at 100, 1,000, and 5,000 rows. It times the Wasm update, snapshot transfer, and renderer commit for each action. [Benchmark commands and results](bench/README.md)

The to-do profile measures warm interactions in both renderers at 50 and 500 tasks and runs a separate 5,000-task stress case. [To-do profile commands and results](bench/todo.md)

## To-do app ownership

Rizzo owns the task list, UTF-8 titles, completion, monotonic IDs, filter and counts. The C host marshals actions and reads a changed row or an ordered snapshot from Wasm. JavaScript encodes and decodes UTF-8, caches the derived snapshots that feed the two views, and stores versioned JSON in `localStorage`. On reload it restores the saved rows, next ID and filter through Rizzo actions. Unsubmitted input stays in the view.

Each visible row has a keyed subscription. Editing or toggling a row with unchanged filter membership keeps the other row nodes and subscriptions in place. A filter unmounts rows outside its selection and releases their view subscriptions. Rizzo retains the tasks so switching filters can show them again. Disposing the app also releases the Wasm model's root signal.

## What runs where

The build calls the repository's `rizzoc` CLI, which emits C and performs its usual native link. Emscripten compiles the emitted C and the existing runtime headers together with the web host. The browser loads `.wasm` and starts both Rizzo signals. The counter channel accepts a signed integer delta. The list channel accepts integer edit codes `1` for insert, `2` for reverse, and `3` for remove first. Rizzo owns the list, the next key, and the edit rules. [Rizzo program](model.rizz)

The C host visits each node of the runtime's boxed list once and copies its key into a reusable buffer. `web_list_snapshot()` returns a signed 32-bit key count, zero for an empty or inactive list, or `-1` for a size overflow or allocation failure. After a positive count, `web_list_snapshot_data()` returns an aligned wasm32 byte address for that many signed 64-bit keys in model order. The address and contents are valid until the next snapshot call or model disposal. The pointer getter returns zero when there is no snapshot data. The host owns the buffer and frees it on disposal.

JavaScript reads the current Wasm heap after the copy because the buffer allocation can grow the heap. It converts the keys to decimal strings and freezes the array in a cached snapshot shared by both subscribers. JavaScript maps button actions to edit codes, groups inputs into batches, and renders the snapshot. Row labels and uncontrolled input text live in the browser. Unmounting discards that input text. [Web host](host.c), [JavaScript store](src/model.js)

Wasm AddressSanitizer exposed a closure allocation error on wasm32. The function header is 12 bytes and its boxed argument array starts at byte 16. The web host rounds runtime allocation sizes up to cover this padding. A general runtime fix would size closures from the argument array offset. [Closure allocation](../src/runtime/core.h#L317)

| | React bridge | Direct DOM view |
| --- | --- | --- |
| Subscription | `useSyncExternalStore` reads a cached immutable snapshot. React subscribes and unsubscribes with the component. | The mount function creates the nodes, reads the same snapshot, and subscribes. Its cleanup unsubscribes and removes the nodes. |
| Rendering | React schedules the update and reconciles list rows with their Rizzo keys. | The store notification updates the counter and reconciles list rows synchronously with a map from key to node. The renderer restores focus to a retained input if the move drops it. |
| Ownership | The app owns the Rizzo graph independently of the React root. | The app owns the Rizzo graph independently of the DOM mount. |

JavaScript invokes the host once per input, in order. Each call runs a Rizzo tick. After the last tick, the store reads and publishes one snapshot. Each renderer commits on its own schedule. React reads the external store synchronously for consistency. An external-store change during a Transition can cause React to retry it as a blocking update. [React `useSyncExternalStore` documentation](https://react.dev/reference/react/useSyncExternalStore)

On disposal, the app unmounts both consumers and the C host drops both owned output signals. The Wasm module and its runtime initialization are reused for fresh signals. The live signal count measures linked signals. Wasm linear memory capacity and retention of other allocation types require separate measurements.

The browser host uses the compiler's current generated C names and box layout. Snapshot export and JavaScript conversion take linear time in the number of rows. The web build reserves a 1 MiB Wasm stack for the generated recursive list reverse.

# Rizzo in the browser

This experiment runs one Rizzo signal graph in WebAssembly and displays its output in a React component and a direct DOM view. Both views use the same input buttons and snapshot. The Rizzo program accumulates button deltas with `scan`, doubles the total with `map`, and uses `map2` to join the two branches into one output signal.

## Run locally

Use the repository's OCaml and opam setup, a native C compiler, Node 24, and Emscripten 4.0.10. Make `opam` and `emcc` available on `PATH`. `EMCC` can point to an absolute path for `emcc`. `RIZZOC` can point to a compatible prebuilt compiler from this checkout.

From the repository root, run:

```sh
npm --prefix web ci
npm --prefix web run dev
```

Open the loopback URL printed by Vite. Try **Add 1 then 2**, unmount either view, and send another input. Remount the view to read the latest snapshot. **Dispose model** removes both views and releases the Rizzo graph. **Start model** creates a fresh graph.

Open `/?renderer=dom` to run the direct DOM view without downloading React.

To build the production bundle and test it in Chromium:

```sh
cd web
npx playwright install chromium
npm test
```

Set `PLAYWRIGHT_CHROMIUM_EXECUTABLE` to use an existing compatible Chromium binary. Run `npm run preview` in `web/` to serve the built bundle locally.

## Verification

The Chromium tests check that the server delivers a valid Wasm module. One `Add 1` followed by `Add 1 then 2` gives each view the pairs `(1, 2)` and `(4, 8)`, with one publication per interaction. The tests observe each view's DOM, verify the current snapshot on remount, and check that disposal leaves zero subscribers and zero live signals. A separate test checks that the direct view works without requesting React. The Node smoke test runs the same Wasm ABI through 20,480 signed updates across ten model lifetimes and checks the live signal count on each tick and disposal. [Browser tests](tests/counter.spec.js), [Wasm smoke test](tests/wasm-smoke.mjs)

## What runs where

The build calls the repository's `rizzoc` CLI, which emits C and performs its usual native link. Emscripten compiles the emitted C and the existing runtime headers together with the web host. The browser loads `.wasm`, starts the Rizzo graph, and calls `rz_step` through the host with one integer per event. The host samples the output signal after runtime propagation. JavaScript controls input timing and DOM updates. Rizzo computes both numbers. [Web host](host.c)

Wasm AddressSanitizer exposed a closure allocation error on wasm32. The function header is 12 bytes and its boxed argument array starts at byte 16. The web host rounds runtime allocation sizes up to cover this padding. A general runtime fix would size closures from the argument array offset. [Closure allocation](../src/runtime/core.h#L317)

| | React bridge | Direct DOM view |
| --- | --- | --- |
| Subscription | `useSyncExternalStore` reads a cached immutable snapshot. React subscribes and unsubscribes with the component. | The mount function creates the nodes, reads the same snapshot, and subscribes. Its cleanup unsubscribes and removes the nodes. |
| Rendering | React schedules and commits the component update. | The store notification updates two existing text nodes synchronously. |
| Ownership | The app owns the Rizzo graph independently of the React root. | The app owns the Rizzo graph independently of the DOM mount. |

The host runs every input in a batch as a separate Rizzo tick, then publishes one snapshot. Both views receive the final pair, and Rizzo processes input events in order. Each renderer commits on its own schedule. React reads the external store synchronously for consistency. An external-store change during a Transition can cause React to retry it as a blocking update. [React `useSyncExternalStore` documentation](https://react.dev/reference/react/useSyncExternalStore)

On disposal, the app unmounts both consumers and the C host drops its owned reference to the output signal. The experiment checks the runtime's live signal count. The Wasm module and its runtime initialization are reused for a fresh graph. That count measures linked signals, and WebAssembly linear memory capacity is a separate measurement.

The browser host uses the compiler's current generated C names and box layout. This is a fixed view with one input channel. A general browser target would need a stable host ABI and adapters for browser timers and I/O. For a renderer experiment with changing structure, the next step is a keyed list with insertion, reordering, and removal. Measure whether DOM identity, focus, and subscriptions survive the same edits on both paths.

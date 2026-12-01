import { createElement, useSyncExternalStore } from "react";
import { createRoot } from "react-dom/client";

function ReactView({ model }) {
  const { total, doubled, listKeys } = useSyncExternalStore(model.subscribe, model.getSnapshot);

  return createElement(
    "section",
    { "data-testid": "react-view", "aria-labelledby": "react-view-title" },
    createElement("h2", { id: "react-view-title" }, "React"),
    createElement(
      "dl",
      { className: "readings" },
      createElement(
        "div",
        null,
        createElement("dt", null, "Total"),
        createElement("dd", { "data-testid": "total" }, String(total)),
      ),
      createElement(
        "div",
        null,
        createElement("dt", null, "Doubled"),
        createElement("dd", { "data-testid": "doubled" }, String(doubled)),
      ),
    ),
    createElement(
      "ul",
      { className: "keyed-list", "data-testid": "keyed-list" },
      listKeys.map((key) => createElement(
        "li",
        { key, "data-key": key },
        createElement("label", null, `Item ${key}`, createElement("input", { type: "text" })),
      )),
    ),
  );
}

export function mountReactView(host, model) {
  const root = createRoot(host);
  root.render(createElement(ReactView, { model }));
  return () => root.unmount();
}

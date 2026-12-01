export function mountDomView(host, model) {
  const view = document.createElement("section");
  view.dataset.testid = "dom-view";
  view.setAttribute("aria-labelledby", "dom-view-title");

  const title = document.createElement("h2");
  title.id = "dom-view-title";
  title.textContent = "DOM";

  const readings = document.createElement("dl");
  readings.className = "readings";
  const total = appendReading(readings, "Total", "total");
  const doubled = appendReading(readings, "Doubled", "doubled");

  const list = document.createElement("ul");
  list.className = "keyed-list";
  list.dataset.testid = "keyed-list";
  const rows = new Map();
  view.append(title, readings, list);

  function renderList(keys) {
    const activeElement = document.activeElement;
    const focusedInput = list.contains(activeElement) ? activeElement : null;
    const retainedKeys = new Set(keys);

    for (const [key, row] of rows) {
      if (!retainedKeys.has(key)) {
        row.remove();
        rows.delete(key);
      }
    }

    let nextRow = list.firstElementChild;
    for (const key of keys) {
      let row = rows.get(key);
      if (!row) {
        row = createRow(key);
        rows.set(key, row);
      }
      if (row !== nextRow) list.insertBefore(row, nextRow);
      nextRow = row.nextElementSibling;
    }

    if (focusedInput && document.activeElement !== focusedInput && list.contains(focusedInput)) {
      focusedInput.focus({ preventScroll: true });
    }
  }

  function render() {
    const snapshot = model.getSnapshot();
    total.data = String(snapshot.total);
    doubled.data = String(snapshot.doubled);
    renderList(snapshot.listKeys);
  }

  const unsubscribe = model.subscribe(render);
  render();
  host.append(view);

  return () => {
    unsubscribe();
    view.remove();
    rows.clear();
  };
}

function createRow(key) {
  const row = document.createElement("li");
  row.dataset.key = key;
  const label = document.createElement("label");
  const input = document.createElement("input");
  input.type = "text";
  label.append(`Item ${key}`, input);
  row.append(label);
  return row;
}

function appendReading(readings, label, testId) {
  const reading = document.createElement("div");
  const term = document.createElement("dt");
  term.textContent = label;
  const value = document.createElement("dd");
  value.dataset.testid = testId;
  const text = document.createTextNode("");
  value.append(text);
  reading.append(term, value);
  readings.append(reading);
  return text;
}

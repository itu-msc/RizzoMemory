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
  view.append(title, readings);

  function render() {
    const snapshot = model.getSnapshot();
    total.data = String(snapshot.total);
    doubled.data = String(snapshot.doubled);
  }

  const unsubscribe = model.subscribe(render);
  render();
  host.append(view);

  return () => {
    unsubscribe();
    view.remove();
  };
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

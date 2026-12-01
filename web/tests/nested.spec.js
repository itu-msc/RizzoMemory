import { expect, test as base } from "@playwright/test";

const test = base.extend({
  checkPageErrors: [
    async ({ page }, use) => {
      const errors = [];
      page.on("pageerror", (error) => errors.push(error.message));
      await use();
      expect(errors).toEqual([]);
    },
    { auto: true },
  ],
});

const rowIds = [1, 2, 3];

function instance(page, id) {
  return page.locator(`[data-instance="${id}"]`);
}

function rowInput(view, id) {
  return view.getByLabel(`Row ${id} value`, { exact: true });
}

function button(view, name) {
  return view.getByRole("button", { name, exact: true });
}

function stats(page) {
  return page.evaluate(() => window.nestedStats());
}

async function expectRows(view, values = ["1", "2", "3"]) {
  await expect(view.locator("[data-row]")).toHaveCount(rowIds.length);
  for (const [index, id] of rowIds.entries()) {
    const row = view.locator(`[data-row="${id}"]`);
    await expect(rowInput(row, id)).toHaveValue(values[index]);
  }
}

async function expectSummary(view, rows, remaining) {
  const summary = view.locator("[data-summary]");
  await expect(summary).toContainText(new RegExp(`\\b${rows}\\s+rows\\b`, "i"));
  await expect(summary).toContainText(new RegExp(`\\b${remaining}\\s+remaining\\b`, "i"));
}

function captureRows(view) {
  return view.evaluateHandle((element) => Array.from(element.querySelectorAll("[data-row]"), (row) => ({
    id: row.dataset.row,
    row,
    input: row.querySelector("input"),
  })));
}

async function expectSameRows(view, original, ids = rowIds) {
  const retained = await view.evaluate((element, { original, ids }) => ids.filter((id) => {
    const saved = original.find((row) => row.id === String(id));
    const current = element.querySelector(`[data-row="${id}"]`);
    return current === saved.row && current.querySelector("input") === saved.input;
  }), { original, ids });
  expect(retained, "rows retaining their original row and input nodes").toEqual(ids);
}

function observeMutations(page) {
  return page.evaluateHandle(() => {
    const records = [];
    const observer = new MutationObserver((mutations) => records.push(...mutations));
    for (const element of document.querySelectorAll("[data-instance]")) {
      observer.observe(element, { attributes: true, childList: true, characterData: true, subtree: true });
    }
    return { observer, records };
  });
}

function readMutations(observation) {
  return observation.evaluate(({ observer, records }) => {
    records.push(...observer.takeRecords());
    observer.disconnect();
    return records.map(({ target, type }) => {
      const element = target instanceof Element ? target : target.parentElement;
      return {
        type,
        instance: element?.closest("[data-instance]")?.dataset.instance ?? null,
        row: element?.closest("[data-row]")?.dataset.row ?? null,
        summary: Boolean(element?.closest("[data-summary]")),
      };
    });
  });
}

function expectRowRendered(before, after, id) {
  for (const [index, rowId] of rowIds.entries()) {
    const count = expect(after.rowRenders[index], `render count for row ${rowId}`);
    if (rowId === id) count.toBeGreaterThan(before.rowRenders[index]);
    else count.toBe(before.rowRenders[index]);
  }
}

test.beforeEach(async ({ page }) => {
  await page.goto("/nested.html");
  await expect(page.locator("[data-instance]")).toHaveCount(2);
  for (const id of [0, 1]) {
    const view = instance(page, id);
    await expectRows(view);
    await expectSummary(view, 3, 3);
  }
});

test("toggles and rerenders one row and its summary while preserving its siblings", async ({ page }) => {
  const left = instance(page, 0);
  const right = instance(page, 1);
  const focused = rowInput(left, 2);
  const leftRows = await captureRows(left);
  const rightRows = await captureRows(right);
  await focused.focus();
  await focused.press("Home");

  for (const [action, nextAction, remaining] of [
    ["Complete row 1", "Reactivate row 1", 2],
    ["Reactivate row 1", "Complete row 1", 3],
  ]) {
    const before = await stats(page);
    const observation = await observeMutations(page);
    await button(left, action).click();
    await expect(button(left, nextAction)).toBeVisible();
    await expectSummary(left, 3, remaining);

    const records = await readMutations(observation);
    expect(records).toContainEqual(expect.objectContaining({ instance: "0", row: "1" }));
    expect(records).toContainEqual(expect.objectContaining({ instance: "0", summary: true }));
    expect(records.filter((record) =>
      record.instance !== "0" || (record.row !== "1" && !record.summary),
    )).toEqual([]);

    const after = await stats(page);
    expectRowRendered(before.instances[0], after.instances[0], 1);
    expect(after.instances[0].parentRenders).toBeGreaterThan(before.instances[0].parentRenders);
    expect(after.instances[1]).toEqual(before.instances[1]);
    await expectSameRows(left, leftRows, [2, 3]);
    await expectSameRows(right, rightRows);
    await expect(focused).toBeFocused();
    await expectRows(left);
    await expectRows(right);
    await expectSummary(right, 3, 3);
    await expect(button(right, "Complete row 1")).toBeVisible();
  }

  // Typing checks the caret even if the input type does not expose selectionStart.
  await page.keyboard.insertText("9");
  await expect(focused).toHaveValue("92");
});

test("commits signed integer values on Enter and change without rerendering other rows", async ({ page }) => {
  const views = [instance(page, 0), instance(page, 1)];
  const originalRows = await Promise.all(views.map(captureRows));
  const values = [["1", "2", "3"], ["1", "2", "3"]];

  for (const [actor, id, draft, value, commit] of [
    [0, 1, "-12", "-12", (input) => input.press("Enter")],
    [1, 3, "+34", /^\+?34$/, (input) => input.blur()],
  ]) {
    const other = 1 - actor;
    const before = await stats(page);
    const input = rowInput(views[actor], id);
    await input.fill(draft);
    expect(await stats(page)).toEqual(before);

    const observation = await observeMutations(page);
    await commit(input);
    await expect.poll(async () => (await stats(page)).instances[actor].rowRenders[id - 1])
      .toBeGreaterThan(before.instances[actor].rowRenders[id - 1]);
    const after = await stats(page);
    expectRowRendered(before.instances[actor], after.instances[actor], id);
    expect(after.instances[actor].parentRenders).toBe(before.instances[actor].parentRenders);
    expect(after.instances[other]).toEqual(before.instances[other]);

    // MutationObserver cannot see assignments to input.value. Check the property and render count.
    values[actor][id - 1] = value;
    await expectRows(views[actor], values[actor]);
    const records = await readMutations(observation);
    expect(records.filter((record) =>
      record.instance !== String(actor) || record.row !== String(id),
    )).toEqual([]);
    await expectSameRows(views[actor], originalRows[actor], rowIds.filter((rowId) => rowId !== id));
    await expectSameRows(views[other], originalRows[other]);
    await expectRows(views[other], values[other]);
    await expectSummary(views[other], 3, 3);
  }
});

test("repeatedly drops row subscriptions and live signals and remounts fresh rows", async ({ page }) => {
  const left = instance(page, 0);
  const right = instance(page, 1);
  const rightRows = await captureRows(right);
  const baseline = await stats(page);
  const mountedSubscriptions = baseline.instances.map(({ subscriptions }) => subscriptions);
  expect(mountedSubscriptions).toEqual([4, 4]);
  expect(baseline.liveSignals).toBeGreaterThan(0);
  let hiddenSignalCount;

  for (let cycle = 0; cycle < 3; cycle++) {
    const input = rowInput(left, 1);
    await input.fill("-12");
    await input.press("Enter");
    await button(left, "Complete row 1").click();
    await expectSummary(left, 3, 2);
    const original = await captureRows(left);
    const beforeHide = await stats(page);

    await button(left, "Hide rows").click();
    await expect(left.locator("[data-row]")).toHaveCount(0);
    await expectSummary(left, 0, 0);
    await expect(button(left, "Show rows")).toBeVisible();
    expect(await original.evaluate((rows) => rows.map(({ row, input }) => [
      row.isConnected, input.isConnected,
    ]))).toEqual([[false, false], [false, false], [false, false]]);

    const hidden = await stats(page);
    expect(hidden.instances.map(({ subscriptions }) => subscriptions)).toEqual([1, 4]);
    expect(hidden.instances[0].parentRenders).toBeGreaterThan(beforeHide.instances[0].parentRenders);
    expect(hidden.instances[0].rowRenders).toEqual(beforeHide.instances[0].rowRenders);
    expect(hidden.instances[1]).toEqual(baseline.instances[1]);
    expect(hidden.liveSignals).toBeGreaterThan(0);
    expect(hidden.liveSignals).toBeLessThan(baseline.liveSignals);
    hiddenSignalCount ??= hidden.liveSignals;
    expect(hidden.liveSignals).toBe(hiddenSignalCount);

    await button(left, "Show rows").click();
    await expectRows(left);
    await expectSummary(left, 3, 3);
    await expect(button(left, "Complete row 1")).toBeVisible();
    const restored = await stats(page);
    expect(restored.liveSignals).toBe(baseline.liveSignals);
    expect(restored.instances.map(({ subscriptions }) => subscriptions)).toEqual(mountedSubscriptions);
    expect(restored.instances[0].parentRenders).toBeGreaterThan(hidden.instances[0].parentRenders);
    expect(restored.instances[1]).toEqual(baseline.instances[1]);
    await expectRows(right);
    await expectSameRows(right, rightRows);
  }
});

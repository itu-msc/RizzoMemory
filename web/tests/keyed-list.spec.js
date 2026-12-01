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

function button(page, name) {
  return page.getByRole("button", { name, exact: true });
}

function keyedList(view) {
  return view.locator('ul[data-testid="keyed-list"]');
}

async function expectKeys(list, keys) {
  await expect.poll(() => list.locator(":scope > *").evaluateAll((rows) =>
    rows.map((row) => row.tagName === "LI" ? row.dataset.key : null),
  )).toEqual(keys.map(String));
}

function captureRows(list) {
  return list.evaluateHandle((element) => new Map(
    Array.from(element.children, (row) => [row.dataset.key, {
      row,
      input: row.querySelector("input"),
    }]),
  ));
}

async function expectSameRows(list, savedRows, keys) {
  const retained = await list.evaluate((element, { savedRows, keys }) =>
    keys.filter((key) => {
      const { row, input } = savedRows.get(key);
      const current = Array.from(element.children).find((child) => child.dataset.key === key);
      return current === row && input instanceof HTMLInputElement &&
        current.querySelector("input") === input;
    }), { savedRows, keys: keys.map(String) });
  expect(retained, "keys with the original row and input").toEqual(keys.map(String));
}

async function clickWithoutMovingFocus(page, name) {
  const action = button(page, name);
  await expect(action).toBeEnabled();
  await action.evaluate((element) => element.click());
}

async function exerciseKeyedRows(page, view) {
  const list = keyedList(view);
  const second = view.getByRole("textbox", { name: "Item 2", exact: true });
  const third = view.getByRole("textbox", { name: "Item 3", exact: true });

  await expectKeys(list, [1, 2, 3]);
  const initialRows = await captureRows(list);
  await second.fill("");
  await second.pressSequentially("Text kept with item 2");

  await clickWithoutMovingFocus(page, "Insert item");
  await expectKeys(list, [4, 1, 2, 3]);
  await expectSameRows(list, initialRows, [1, 2, 3]);
  await expect(second).toBeFocused();
  await expect(second).toHaveValue("Text kept with item 2");
  const rowsAfterInsert = await captureRows(list);
  const reorder = await observeChildList(list);

  await clickWithoutMovingFocus(page, "Reverse list");
  await expectKeys(list, [3, 2, 1, 4]);
  await expectSameRows(list, rowsAfterInsert, [3, 2, 1, 4]);
  expect(await readAddedKeys(reorder), "the focused row moved").toContain("2");
  await expect(second).toBeFocused();
  await expect(second).toHaveValue("Text kept with item 2");

  await third.focus();
  await expect(third).toBeFocused();
  await clickWithoutMovingFocus(page, "Remove first item");
  await expectKeys(list, [2, 1, 4]);
  await expectSameRows(list, rowsAfterInsert, [2, 1, 4]);
  await expect(second).toHaveValue("Text kept with item 2");
  expect(await rowsAfterInsert.evaluate((rows) => {
    const { row, input } = rows.get("3");
    return [row.isConnected, input.isConnected, document.activeElement === document.body];
  })).toEqual([false, false, true]);
}

for (const [renderer, viewId] of [["React", "react-view"], ["DOM", "dom-view"]]) {
  test(`${renderer} preserves row identity, input text, and focus across keyed updates`, async ({ page }) => {
    await page.goto("/");
    await exerciseKeyedRows(page, page.getByTestId(viewId));
  });
}

function observeChildList(list) {
  return list.evaluateHandle((element) => {
    const records = [];
    const observer = new MutationObserver((mutations) => records.push(...mutations));
    observer.observe(element, { childList: true });
    return { observer, records };
  });
}

function readAddedKeys(observation) {
  return observation.evaluate(({ observer, records }) => {
    records.push(...observer.takeRecords());
    observer.disconnect();
    return records.flatMap((record) => Array.from(record.addedNodes)
      .filter((node) => node instanceof HTMLLIElement)
      .map((row) => row.dataset.key));
  });
}

test("publishes the keyed batch once without adding the transient row", async ({ page }) => {
  const lists = [
    keyedList(page.getByTestId("react-view")),
    keyedList(page.getByTestId("dom-view")),
  ];
  const publications = page.getByTestId("publications");

  await page.goto("/");
  for (const list of lists) await expectKeys(list, [1, 2, 3]);
  await expect(publications).toHaveText("0");
  const observations = await Promise.all(lists.map(observeChildList));

  await button(page, "Insert, remove, then reverse").click();
  for (const list of lists) await expectKeys(list, [3, 2, 1]);
  await expect(publications).toHaveText("1");

  for (const [index, observation] of observations.entries()) {
    const addedKeys = await readAddedKeys(observation);
    const renderer = index === 0 ? "React" : "DOM";
    expect(addedKeys.length, `${renderer} observed row moves`).toBeGreaterThan(0);
    expect(addedKeys, `${renderer} added keys`).not.toContain("4");
  }

  await button(page, "Insert item").click();
  for (const list of lists) await expectKeys(list, [5, 3, 2, 1]);
  await expect(publications).toHaveText("2");
});

test("unmounts both keyed trees and remounts each with the latest list", async ({ page }) => {
  const subscribers = page.getByTestId("subscribers");
  const react = page.getByTestId("react-view");
  const dom = page.getByTestId("dom-view");

  await page.goto("/");
  await expect(subscribers).toHaveText("2");

  for (const [renderer, view, mountedView, keys] of [
    ["React", react, dom, [4, 1, 2, 3]],
    ["DOM", dom, react, [5, 4, 1, 2, 3]],
  ]) {
    const list = keyedList(view);
    const oldList = await list.elementHandle();
    await button(page, `Unmount ${renderer}`).click();
    await expect(view).toHaveCount(0);
    await expect(subscribers).toHaveText("1");
    expect(await oldList.evaluate((element) => element.isConnected)).toBe(false);
    const detachedContent = await oldList.evaluate((element) => element.innerHTML);

    await button(page, "Insert item").click();
    await expectKeys(keyedList(mountedView), keys);
    await expect(view).toHaveCount(0);
    expect(await oldList.evaluate((element) => element.innerHTML)).toBe(detachedContent);

    await button(page, `Mount ${renderer}`).click();
    await expectKeys(list, keys);
    await expect(subscribers).toHaveText("2");
    expect(await oldList.evaluate((element) => element.isConnected)).toBe(false);
  }
});

test("disposes the keyed model and restarts the list and key sequence", async ({ page }) => {
  const react = page.getByTestId("react-view");
  const dom = page.getByTestId("dom-view");
  const liveSignals = page.getByTestId("live-signals");
  const subscribers = page.getByTestId("subscribers");
  const publications = page.getByTestId("publications");
  const insert = button(page, "Insert item");

  await page.goto("/");
  await expect(liveSignals).toHaveText(/^[1-9]\d*$/);
  await expect(subscribers).toHaveText("2");
  await insert.click();
  await expectKeys(keyedList(react), [4, 1, 2, 3]);
  await expectKeys(keyedList(dom), [4, 1, 2, 3]);
  await expect(publications).toHaveText("1");

  await button(page, "Dispose model").click();
  await expect(react).toHaveCount(0);
  await expect(dom).toHaveCount(0);
  await expect(insert).toBeDisabled();
  await expect(liveSignals).toHaveText("0");
  await expect(subscribers).toHaveText("0");

  await button(page, "Start model").click();
  await expectKeys(keyedList(react), [1, 2, 3]);
  await expectKeys(keyedList(dom), [1, 2, 3]);
  await expect(liveSignals).toHaveText(/^[1-9]\d*$/);
  await expect(subscribers).toHaveText("2");
  await expect(publications).toHaveText("0");

  await insert.click();
  await expectKeys(keyedList(react), [4, 1, 2, 3]);
  await expectKeys(keyedList(dom), [4, 1, 2, 3]);
  await expect(publications).toHaveText("1");
});

test("updates keyed rows at the DOM-only URL without requesting React", async ({ page }) => {
  const reactRequests = [];
  page.on("request", (request) => {
    if (/\/react-view-.*\.js$/.test(new URL(request.url()).pathname)) {
      reactRequests.push(request.url());
    }
  });

  await page.goto("/?renderer=dom");
  await expect(page.getByTestId("subscribers")).toHaveText("1");
  await exerciseKeyedRows(page, page.getByTestId("dom-view"));
  await expect(page.getByTestId("react-view")).toHaveCount(0);
  await expect(page.getByTestId("subscribers")).toHaveText("1");
  expect(reactRequests).toEqual([]);
});

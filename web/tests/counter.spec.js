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

async function expectValues(view, total, doubled) {
  await expect(view.getByTestId("total")).toHaveText(String(total));
  await expect(view.getByTestId("doubled")).toHaveText(String(doubled));
}

function observeValues(view) {
  return view.evaluateHandle((element) => {
    const readValues = () => [
      element.querySelector('[data-testid="total"]')?.textContent.trim(),
      element.querySelector('[data-testid="doubled"]')?.textContent.trim(),
    ];
    const values = [readValues()];
    const observer = new MutationObserver(() => {
      const next = readValues();
      const previous = values.at(-1);
      if (next[0] !== previous[0] || next[1] !== previous[1]) {
        values.push(next);
      }
    });
    observer.observe(element, {
      childList: true,
      characterData: true,
      subtree: true,
    });
    return { observer, values };
  });
}

test("serves a wasm module that Chromium can compile", async ({ page, baseURL }) => {
  const [wasm] = await Promise.all([
    page.waitForResponse((response) => {
      const url = new URL(response.url());
      return url.origin === baseURL && url.pathname.endsWith(".wasm")
        && response.request().resourceType() === "fetch";
    }),
    page.goto("/"),
  ]);

  expect(wasm.ok()).toBe(true);
  expect(wasm.headers()["content-type"]).toMatch(/^application\/wasm\b/i);
  const bytes = (await wasm.body()).toString("base64");
  const compiled = await page.evaluate(async (encoded) => {
    const bytes = Uint8Array.from(atob(encoded), (byte) => byte.charCodeAt(0));
    return (await WebAssembly.compile(bytes)) instanceof WebAssembly.Module;
  }, bytes);
  expect(compiled).toBe(true);
});

test("publishes a batch once and each view renders the final pair", async ({ page }) => {
  const react = page.getByTestId("react-view");
  const dom = page.getByTestId("dom-view");
  const publications = page.getByTestId("publications");

  await page.goto("/");
  await expectValues(react, 0, 0);
  await expectValues(dom, 0, 0);
  await expect(publications).toHaveText("0");

  await page.getByRole("button", { name: "Add 1", exact: true }).click();
  await expectValues(react, 1, 2);
  await expectValues(dom, 1, 2);
  await expect(publications).toHaveText("1");

  const observations = await Promise.all([observeValues(react), observeValues(dom)]);
  await page.getByRole("button", { name: "Add 1 then 2", exact: true }).click();
  await expectValues(react, 4, 8);
  await expectValues(dom, 4, 8);
  await expect(publications).toHaveText("2");

  const viewNames = ["React", "DOM"];
  for (const [index, observation] of observations.entries()) {
    const values = await observation.evaluate(({ observer, values }) => {
      observer.disconnect();
      return values;
    });
    expect(values, `${viewNames[index]} value pairs`).toEqual([["1", "2"], ["4", "8"]]);
  }
});

test("runs the direct view without loading the React bundle", async ({ page }) => {
  const reactRequests = [];
  page.on("request", (request) => {
    if (/\/react-view-.*\.js$/.test(new URL(request.url()).pathname)) {
      reactRequests.push(request.url());
    }
  });

  await page.goto("/?renderer=dom");
  await expect(page.getByTestId("react-view")).toHaveCount(0);
  await expect(page.getByTestId("subscribers")).toHaveText("1");
  await page.getByRole("button", { name: "Add 1 then 2", exact: true }).click();
  await expectValues(page.getByTestId("dom-view"), 3, 6);
  await expect(page.getByTestId("publications")).toHaveText("1");
  expect(reactRequests).toEqual([]);
});

test("unsubscribes each view and renders current values on remount", async ({ page }) => {
  const react = page.getByTestId("react-view");
  const dom = page.getByTestId("dom-view");
  const subscribers = page.getByTestId("subscribers");
  const publications = page.getByTestId("publications");

  await page.goto("/");
  await expect(subscribers).toHaveText("2");

  await page.getByRole("button", { name: "Unmount React", exact: true }).click();
  await expect(react).toHaveCount(0);
  await expect(subscribers).toHaveText("1");
  await expect(publications).toHaveText("0");
  await page.getByRole("button", { name: "Add 1", exact: true }).click();
  await expectValues(dom, 1, 2);
  await expect(react).toHaveCount(0);

  await page.getByRole("button", { name: "Mount React", exact: true }).click();
  await expectValues(react, 1, 2);
  await expect(subscribers).toHaveText("2");
  await expect(publications).toHaveText("1");

  await page.getByRole("button", { name: "Unmount DOM", exact: true }).click();
  await expect(dom).toHaveCount(0);
  await expect(subscribers).toHaveText("1");
  await expect(publications).toHaveText("1");
  await page.getByRole("button", { name: "Add 1 then 2", exact: true }).click();
  await expectValues(react, 4, 8);
  await expect(dom).toHaveCount(0);

  await page.getByRole("button", { name: "Mount DOM", exact: true }).click();
  await expectValues(dom, 4, 8);
  await expect(subscribers).toHaveText("2");
  await expect(publications).toHaveText("2");
});

test("disposes live signals and restarts the model at zero", async ({ page }) => {
  const react = page.getByTestId("react-view");
  const dom = page.getByTestId("dom-view");
  const liveSignals = page.getByTestId("live-signals");
  const subscribers = page.getByTestId("subscribers");
  const publications = page.getByTestId("publications");
  const addOne = page.getByRole("button", { name: "Add 1", exact: true });

  await page.goto("/");
  await expect(liveSignals).toHaveText(/^[1-9]\d*$/);
  await addOne.click();
  await expectValues(react, 1, 2);
  await expectValues(dom, 1, 2);
  await expect(publications).toHaveText("1");

  await page.getByRole("button", { name: "Dispose model", exact: true }).click();
  await expect(react).toHaveCount(0);
  await expect(dom).toHaveCount(0);
  await expect(addOne).toBeDisabled();
  await expect(liveSignals).toHaveText("0");
  await expect(subscribers).toHaveText("0");
  await expect(publications).toHaveText("1");

  await page.getByRole("button", { name: "Start model", exact: true }).click();
  await expectValues(react, 0, 0);
  await expectValues(dom, 0, 0);
  await expect(liveSignals).toHaveText(/^[1-9]\d*$/);
  await expect(subscribers).toHaveText("2");
  await expect(publications).toHaveText("0");

  await addOne.click();
  await expectValues(react, 1, 2);
  await expectValues(dom, 1, 2);
  await expect(publications).toHaveText("1");
});

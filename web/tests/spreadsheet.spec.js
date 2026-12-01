import { expect, test } from "@playwright/test";
import { createOracle, makeTrace, REPLAY_BATCH_COUNTS, REPLAY_SEED, SIZES, WIDTH } from "../src/spreadsheet/workbook.js";

const pageSize = 12;

const cell = (page, column, row = 1) => page.locator(`[data-cell="${column}${row}"]`);
const control = (page, label) => page.getByLabel(label, { exact: true });

async function openWorkbook(page, engine, rows) {
  const path = `/spreadsheet.html?engine=${engine}&rows=${rows}`;
  if (engine === "wasm") {
    const [wasm, response] = await Promise.all([
      page.waitForResponse(response => new URL(response.url()).pathname.endsWith(".wasm")
        && response.request().resourceType() === "fetch"),
      page.goto(path),
    ]);
    expect(response.ok()).toBe(true);
    expect(wasm.ok()).toBe(true);
    expect(wasm.headers()["content-type"]).toMatch(/^application\/wasm\b/i);
  } else {
    expect((await page.goto(path)).ok()).toBe(true);
  }
  await expect(control(page, "Engine")).toBeEnabled();
  await expect(control(page, "Engine")).toHaveValue(engine);
  await expect(control(page, "Workbook size")).toHaveValue(String(rows));
  await expect(cell(page, "J")).toHaveText("-1");
}

async function edit(input, value) {
  await input.fill(String(value));
  await input.press("Enter");
}

for (const engine of ["js", "wasm"]) {
  for (const rows of SIZES) {
    test(`spreadsheet ${engine}, ${rows} rows, commits edits and keeps the workbook across pages`, async ({ page }) => {
      const pageErrors = [];
      page.on("pageerror", error => pageErrors.push(error.message));
      await openWorkbook(page, engine, rows);
      expect(await page.evaluate(() => typeof window.spreadsheetBenchmark)).toBe("undefined");

      const a = control(page, "Row 1 A");
      const b = control(page, "Row 1 B");
      const source = control(page, "Row 1 source");
      const attach = control(page, "Row 1 child");
      const join = cell(page, "J");
      const selected = cell(page, "S");
      const child = cell(page, "C");
      const sameSecondRow = await cell(page, "J", 2).elementHandle();
      await expect(selected).toHaveText("3");
      await expect(child).toHaveText("Detached");
      await expect(attach).not.toBeChecked();

      await a.press("ControlOrMeta+a");
      await a.pressSequentially("8");
      await expect(join).toHaveText("-1");
      await a.press("Enter");
      await expect(cell(page, "L")).toHaveText("17");
      await expect(cell(page, "R")).toHaveText("22");
      await expect(join).toHaveText("39");
      await expect(selected).toHaveText("59");
      await expect(a).toBeFocused();
      expect(await cell(page, "J", 2).evaluate((rendered, before) => rendered === before, sameSecondRow)).toBe(true);

      await attach.check();
      await expect(child).toHaveText("119");
      await edit(b, -6);
      await expect(selected).toHaveText("59");
      await expect(child).toHaveText("119");
      await source.selectOption({ label: "B" });
      await expect(selected).toHaveText("-70");
      await expect(child).toHaveText("-139");
      await edit(a, 10);
      await expect(join).toHaveText("49");
      await expect(selected).toHaveText("-70");
      await expect(child).toHaveText("-139");

      await attach.uncheck();
      await expect(child).toHaveText("Detached");
      await edit(b, 5);
      await expect(selected).toHaveText("51");
      await expect(child).toHaveText("Detached");
      await attach.check();
      await expect(child).toHaveText("103");

      await edit(control(page, "Global input"), 37);
      await expect(cell(page, "D")).toHaveText("37");
      await expect(cell(page, "D", pageSize)).toHaveText("48");
      await expect(join).toHaveText("49");
      const previous = page.getByRole("button", { name: "Previous rows", exact: true });
      const next = page.getByRole("button", { name: "Next rows", exact: true });
      await expect(previous).toBeDisabled();
      await next.click();
      await expect(cell(page, "D")).toHaveCount(0);
      await expect(cell(page, "D", pageSize + 1)).toHaveText("49");
      await expect(cell(page, "D", pageSize * 2)).toHaveText("60");
      await edit(control(page, `Row ${pageSize + 1} A`), 80);
      await expect(cell(page, "J", pageSize + 1)).toHaveText("399");
      await edit(control(page, "Global input"), -7);
      await expect(cell(page, "D", pageSize + 1)).toHaveText("5");
      await previous.click();
      await expect(cell(page, "D")).toHaveText("-7");
      await expect(join).toHaveText("49");
      await expect(a).toHaveValue("10");
      await expect(b).toHaveValue("5");
      await expect(child).toHaveText("103");
      await expect(previous).toBeDisabled();
      expect(pageErrors).toEqual([]);
    });

    test(`spreadsheet ${engine}, ${rows} rows, replays a trace and resets workbook lifetimes`, async ({ page }) => {
      const pageErrors = [];
      page.on("pageerror", error => pageErrors.push(error.message));
      await openWorkbook(page, engine, rows);

      const a = control(page, "Row 1 A");
      const attach = control(page, "Row 1 child");
      const editEngine = control(page, "Engine");
      const replay = page.getByRole("button", { name: "Replay trace", exact: true });
      const oracle = createOracle(rows);
      for (const batch of makeTrace(rows, "dense", REPLAY_BATCH_COUNTS.dense, REPLAY_SEED)) oracle.apply(batch);
      const expected = oracle.collect(0, pageSize);
      const dense = expected[6];

      await edit(a, 10);
      await attach.check();
      await expect(cell(page, "C")).toHaveText("147");
      await control(page, "Scenario").selectOption("dense");
      await replay.click();
      await expect(a).toHaveValue("0");
      await expect(attach).not.toBeChecked();
      await expect(cell(page, "D")).toHaveText(String(dense));
      await expect(cell(page, "D", pageSize)).toHaveText(String(expected[(pageSize - 1) * WIDTH + 6]));
      await edit(control(page, "Global input"), 0);
      await expect(cell(page, "D")).toHaveText("0");
      await replay.click();
      await expect(cell(page, "D")).toHaveText(String(dense));

      await editEngine.selectOption(engine === "wasm" ? "js" : "wasm");
      await expect(cell(page, "D")).toHaveText("0");
      await edit(a, 21);
      await attach.check();
      await expect(cell(page, "C")).toHaveText("301");
      await editEngine.selectOption(engine);
      await expect(a).toHaveValue("0");
      await expect(attach).not.toBeChecked();
      await expect(cell(page, "J")).toHaveText("-1");
      await edit(a, 2);
      await expect(cell(page, "J")).toHaveText("9");
      await control(page, "Workbook size").selectOption(String(rows === SIZES[0] ? SIZES[1] : SIZES[0]));
      await expect(cell(page, "J")).toHaveText("-1");
      expect(pageErrors).toEqual([]);
    });
  }
}

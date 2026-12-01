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

const storageKey = "rizzo-todos-v1";
const filters = ["All", "Active", "Completed"];

function button(view, name) {
  return view.getByRole("button", { name, exact: true });
}

function checkbox(view, title) {
  return view.getByRole("checkbox", { name: title, exact: true });
}

function rows(page) {
  return page.locator("[data-todo-row]");
}

function row(page, title) {
  return rows(page).filter({ has: checkbox(page, title) });
}

function newTask(page) {
  return page.getByRole("textbox", { name: "New task", exact: true });
}

async function addTask(page, title) {
  const input = newTask(page);
  await input.fill(title);
  await input.press("Enter");
  await expect(input).toHaveValue("");
}

function expectRemaining(page, count) {
  return expect(page.locator("[data-remaining]")).toHaveText(`${count} remaining`);
}

async function expectVisibleTasks(page, titles) {
  await expect(rows(page)).toHaveCount(titles.length);
  for (const [index, title] of titles.entries()) {
    await expect(checkbox(rows(page).nth(index), title)).toBeVisible();
  }
}

async function expectFilter(page, selected) {
  const group = page.getByRole("group", { name: "Filter tasks", exact: true });
  for (const name of filters) {
    await expect(button(group, name)).toHaveAttribute("aria-pressed", String(name === selected));
  }
}

function selectFilter(page, name) {
  return button(page.getByRole("group", { name: "Filter tasks", exact: true }), name).click();
}

function stats(page) {
  return page.evaluate(() => window.todoStats());
}

for (const [renderer, path] of [["DOM", "/todo.html"], ["React", "/todo.html?renderer=react"]]) {
  test.describe(renderer, () => {
    test.beforeEach(async ({ page }) => {
      await page.goto(path);
      await expect(newTask(page)).toBeVisible();
    });

    test("adds, edits, filters, and deletes tasks", async ({ page }) => {
      const empty = page.locator("[data-empty]");
      await expect(empty).toBeVisible();
      await expect(empty).toHaveText("No tasks yet.");
      await expectVisibleTasks(page, []);
      await expectRemaining(page, 0);
      await expectFilter(page, "All");

      const original = "Plan café 東京";
      const updated = "Réserver café ☕";
      const second = "Sort samples";
      await addTask(page, ` ${original} `);
      await expect(newTask(page)).toBeFocused();
      await addTask(page, second);
      await expectVisibleTasks(page, [second, original]);
      await expect(row(page, original).locator(".todo-task span")).toHaveCSS("text-decoration-line", "none");
      await expect(empty).toBeHidden();
      await expectRemaining(page, 2);

      const editor = page.getByRole("textbox", { name: "Edit task title", exact: true });
      await button(row(page, original), "Edit").click();
      await expect(editor).toBeFocused();
      await expect(editor).toHaveValue(original);
      await editor.fill(updated);
      await editor.press("Enter");
      await expect(editor).toHaveCount(0);
      await expectVisibleTasks(page, [second, updated]);

      await button(row(page, updated), "Edit").click();
      await editor.fill("Discard with Escape");
      await editor.press("Escape");
      await expect(editor).toHaveCount(0);
      await expect(button(row(page, updated), "Edit")).toBeFocused();
      await expect(checkbox(page, updated)).toBeVisible();

      await button(row(page, updated), "Edit").click();
      await editor.fill("Discard with Cancel");
      await button(row(page, updated), "Cancel").click();
      await expect(editor).toHaveCount(0);
      await expect(checkbox(page, updated)).toBeVisible();

      await checkbox(page, updated).check();
      await expect(checkbox(page, updated)).toBeChecked();
      await expect(row(page, updated).locator(".todo-task span")).toHaveCSS("text-decoration-line", "line-through");
      await expectRemaining(page, 1);

      await selectFilter(page, "Active");
      await expectFilter(page, "Active");
      await expectVisibleTasks(page, [second]);
      await expectRemaining(page, 1);
      await checkbox(page, second).click();
      await expectVisibleTasks(page, []);
      await expect(empty).toBeVisible();
      await expect(empty).toHaveText("No active tasks.");
      await expectRemaining(page, 0);

      await selectFilter(page, "Completed");
      await expectFilter(page, "Completed");
      await expectVisibleTasks(page, [second, updated]);
      await expect(checkbox(page, second)).toBeChecked();
      await checkbox(page, updated).click();
      await expectVisibleTasks(page, [second]);
      await expectRemaining(page, 1);
      await button(row(page, second), "Delete").click();
      await expectVisibleTasks(page, []);
      await expect(empty).toBeVisible();
      await expect(empty).toHaveText("No completed tasks.");
      await expectRemaining(page, 1);

      await selectFilter(page, "All");
      await expectFilter(page, "All");
      await expectVisibleTasks(page, [updated]);
      await expect(checkbox(page, updated)).not.toBeChecked();
      await button(row(page, updated), "Delete").click();
      await expectVisibleTasks(page, []);
      await expect(empty).toBeVisible();
      await expect(empty).toHaveText("No tasks yet.");
      await expectRemaining(page, 0);
    });

    test("restores titles, completion, filter, and the next ID after reload", async ({ page }) => {
      const active = "Inventaire 🧪";
      const completed = "確認済み";
      const removed = "Temporary sample";
      const added = "New sample";

      await addTask(page, active);
      await addTask(page, completed);
      await addTask(page, removed);
      await expect(row(page, active)).toHaveAttribute("data-todo-row", "1");
      await expect(row(page, completed)).toHaveAttribute("data-todo-row", "2");
      await expect(row(page, removed)).toHaveAttribute("data-todo-row", "3");
      await checkbox(page, completed).check();
      await button(row(page, removed), "Delete").click();
      await selectFilter(page, "Completed");
      await expectVisibleTasks(page, [completed]);

      await page.reload();
      await expectFilter(page, "Completed");
      await expectVisibleTasks(page, [completed]);
      await expect(checkbox(page, completed)).toBeChecked();
      await expectRemaining(page, 1);

      await selectFilter(page, "All");
      await expectVisibleTasks(page, [completed, active]);
      await expect(checkbox(page, active)).not.toBeChecked();
      await expect(row(page, active)).toHaveAttribute("data-todo-row", "1");
      await expect(row(page, completed)).toHaveAttribute("data-todo-row", "2");
      await addTask(page, added);
      await expectVisibleTasks(page, [added, completed, active]);
      await expect(row(page, added)).toHaveAttribute("data-todo-row", "4");
      await expectRemaining(page, 2);
    });

    test("keeps the editor focused across pointer updates until its row is filtered out", async ({ page }) => {
      await addTask(page, "Editing task");
      await addTask(page, "Toggle task");
      await addTask(page, "Idle task");

      const editingRow = row(page, "Editing task");
      const idleRow = row(page, "Idle task");
      const toggleRow = row(page, "Toggle task");
      await button(editingRow, "Edit").click();
      const editor = editingRow.getByRole("textbox", { name: "Edit task title", exact: true });
      await editor.fill("abc draft");
      await editor.press("Home");
      await editor.press("ArrowRight");
      const nodes = [editingRow, idleRow, editor];
      const originals = await Promise.all(nodes.map((node) => node.evaluateHandle((element) => element)));

      await toggleRow.getByText("Toggle task", { exact: true }).click();
      await expect(checkbox(toggleRow, "Toggle task")).toBeChecked();
      await expectRemaining(page, 2);
      await expect(editor).toBeFocused();
      await page.keyboard.insertText("X");
      await expect(editor).toHaveValue("aXbc draft");

      await selectFilter(page, "Active");
      await expectVisibleTasks(page, ["Idle task", "Editing task"]);
      for (const [index, node] of nodes.entries()) {
        expect(await node.evaluate((element, original) => element === original, originals[index])).toBe(true);
      }
      await expect(editor).toBeFocused();
      await page.keyboard.insertText("Y");
      await expect(editor).toHaveValue("aXYbc draft");

      await selectFilter(page, "Completed");
      await expect(editor).toHaveCount(0);
      await expectVisibleTasks(page, ["Toggle task"]);
      await expect(button(page, "Completed")).toBeFocused();
    });

    test("keeps a distant desktop row accessible and usable after scrolling", async ({ page }) => {
      await page.setViewportSize({ width: 1000, height: 600 });
      const title = "This long task title wraps across several lines on desktop. ".repeat(4).trim();
      const taskCount = 90;
      const savedRows = Array.from({ length: taskCount }, (_, index) => {
        const id = taskCount - index;
        return { id, title: id === 1 ? title : `Sample task ${id}`, completed: false };
      });
      await page.evaluate(({ key, save }) => localStorage.setItem(key, JSON.stringify(save)), {
        key: storageKey,
        save: { version: 1, nextId: taskCount + 1, filter: 0, rows: savedRows },
      });
      await page.reload();

      const rowSelector = '[data-todo-row="1"]';
      const distantRow = page.locator(rowSelector);
      await expect(rows(page)).toHaveCount(taskCount);
      await expect(distantRow).not.toBeInViewport();

      const cdp = await page.context().newCDPSession(page);
      const { root } = await cdp.send("DOM.getDocument");
      const { nodeId } = await cdp.send("DOM.querySelector", {
        nodeId: root.nodeId,
        selector: `${rowSelector} input[type="checkbox"]`,
      });
      const { node: { backendNodeId } } = await cdp.send("DOM.describeNode", { nodeId });
      const { nodes: [axNode] } = await cdp.send("Accessibility.getPartialAXTree", {
        backendNodeId,
        fetchRelatives: false,
      });
      expect(axNode).toMatchObject({
        backendDOMNodeId: backendNodeId,
        ignored: false,
        role: { value: "checkbox" },
        name: { value: title },
      });
      await cdp.detach();

      const precedingControl = button(row(page, "Sample task 2"), "Delete");
      await precedingControl.focus();
      await expect(precedingControl).toBeFocused();
      await page.keyboard.press("Tab");
      await expect(checkbox(distantRow, title)).toBeFocused();
      await expect(checkbox(distantRow, title)).toBeInViewport();

      await button(distantRow, "Edit").click();
      const editor = distantRow.getByRole("textbox", { name: "Edit task title", exact: true });
      await expect(editor).toBeFocused();
      await expect(editor).toHaveValue(title);
      await editor.fill("Draft after scrolling");
      await editor.blur();
      await page.evaluate(() => window.scrollTo(0, 0));
      await expect(distantRow).not.toBeInViewport();
      await distantRow.scrollIntoViewIfNeeded();
      await expect(editor).toBeInViewport();
      await expect(editor).toHaveValue("Draft after scrolling");

      const titleLines = await distantRow.locator(".todo-task span").evaluate((element) => {
        const range = element.ownerDocument.createRange();
        range.selectNodeContents(element);
        return range.getClientRects().length;
      });
      expect(titleLines).toBeGreaterThan(1);
    });

    test("releases hidden row subscriptions and disposes the model on pagehide", async ({ page }) => {
      await addTask(page, "First task");
      await addTask(page, "Second task");
      await addTask(page, "Third task");
      await checkbox(page, "Second task").check();
      await expectRemaining(page, 2);
      await expect.poll(() => stats(page)).toMatchObject({ summarySubscriptions: 1, rowSubscriptions: 3 });
      const { liveSignals } = await stats(page);
      expect(liveSignals).toBeGreaterThan(0);

      const visibleByFilter = [
        ["Active", ["Third task", "First task"]],
        ["Completed", ["Second task"]],
        ["All", ["Third task", "Second task", "First task"]],
      ];
      for (let cycle = 0; cycle < 3; cycle++) {
        for (const [name, visible] of visibleByFilter) {
          await selectFilter(page, name);
          await expectVisibleTasks(page, visible);
          await expect.poll(() => stats(page)).toEqual({
            summarySubscriptions: 1,
            rowSubscriptions: visible.length,
            liveSignals,
          });
        }
      }

      await page.evaluate(() => window.dispatchEvent(new PageTransitionEvent("pagehide", { persisted: false })));
      await expect(newTask(page)).toHaveCount(0);
      await expect.poll(() => stats(page)).toEqual({ summarySubscriptions: 0, rowSubscriptions: 0, liveSignals: 0 });
    });

    test("recovers from corrupt local storage on the next save", async ({ page }) => {
      await page.evaluate((key) => localStorage.setItem(key, "{invalid JSON"), storageKey);
      await page.reload();
      const warning = page.getByText("Saved to-dos are invalid.", { exact: true });
      await expect(warning).toBeVisible();
      await expectVisibleTasks(page, []);
      await expectFilter(page, "All");
      await expectRemaining(page, 0);

      const recovered = "Recovered task";
      await addTask(page, recovered);
      await expect(warning).toBeHidden();
      await expect(row(page, recovered)).toHaveAttribute("data-todo-row", "1");
      await page.reload();
      await expectVisibleTasks(page, [recovered]);
      await expect(warning).toBeHidden();
      await expectRemaining(page, 1);
    });
  });
}

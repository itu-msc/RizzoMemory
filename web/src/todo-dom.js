const filterNames = ["All", "Active", "Completed"];
const emptyMessages = ["No tasks yet.", "No active tasks.", "No completed tasks."];

export function mountTodoDom(root, model) {
  const document = root.ownerDocument;
  const template = document.createElement("template");
  template.innerHTML = `
    <h1>To-do</h1>
    <form class="todo-add">
      <label class="todo-field">New task <input type="text" maxlength="240" required></label>
      <button type="submit">Add task</button>
    </form>
    <div class="todo-toolbar">
      <div class="todo-filters" role="group" aria-label="Filter tasks"></div>
      <p class="todo-summary" data-remaining role="status" aria-live="polite" aria-atomic="true"></p>
    </div>
    <p class="todo-warning" role="status" hidden></p>
    <ul class="todo-list" role="list" aria-label="Tasks"></ul>
    <p class="todo-empty" data-empty hidden></p>
  `;

  const content = template.content;
  const elements = [...content.children];
  const addForm = content.querySelector(".todo-add");
  const addInput = addForm.querySelector("input");
  const filters = content.querySelector(".todo-filters");
  const remaining = content.querySelector("[data-remaining]");
  const warning = content.querySelector(".todo-warning");
  const list = content.querySelector(".todo-list");
  const empty = content.querySelector("[data-empty]");
  const events = new AbortController();
  const rows = new Map();
  let previous;

  const rowTemplate = document.createElement("template");
  rowTemplate.innerHTML = `
    <li class="todo-row">
      <label class="todo-task"><input type="checkbox"><span></span></label>
      <div class="todo-actions">
        <button type="button">Edit</button>
        <button type="button" class="todo-delete">Delete</button>
      </div>
    </li>
  `;

  const editTemplate = document.createElement("template");
  editTemplate.innerHTML = `
    <form class="todo-edit">
      <label class="todo-field">Edit task title <input type="text" maxlength="240" required></label>
      <div class="todo-actions">
        <button type="submit">Save</button>
        <button type="button">Cancel</button>
      </div>
    </form>
  `;

  const filterButtons = filterNames.map((name, filter) => {
    const button = document.createElement("button");
    button.type = "button";
    button.textContent = name;
    button.addEventListener("click", () => model.dispatch("filter", filter), { signal: events.signal });
    filters.append(button);
    return button;
  });

  bindTitleForm(addForm, addInput, events.signal, (title) => {
    if (model.dispatch("add", undefined, title)) {
      addInput.value = "";
      if (addForm.contains(document.activeElement)) addInput.focus();
    }
  });

  function hasFocusedEditor() {
    const active = document.activeElement;
    return list.contains(active) && active.matches(".todo-edit input");
  }

  // Pointer actions can update the list while an edit is in progress.
  function preserveEditorFocus(event) {
    if (event.button === 0 && hasFocusedEditor()) event.preventDefault();
  }

  filters.addEventListener("mousedown", preserveEditorFocus, { signal: events.signal });
  list.addEventListener("mousedown", (event) => {
    if (event.target.closest(".todo-task, .todo-delete")) preserveEditorFocus(event);
  }, { signal: events.signal });
  list.addEventListener("click", (event) => {
    if (!hasFocusedEditor()) return;
    const checkbox = event.target.closest(".todo-task")?.control;
    if (checkbox && event.target !== checkbox) {
      // Activate the checkbox without moving focus out of the editor.
      event.preventDefault();
      checkbox.click();
    }
  }, { signal: events.signal });

  function reconcileRows(summary) {
    const { visibleIds, filter } = summary;
    const active = document.activeElement;
    const retainedIds = new Set(visibleIds);
    let removedFocusIndex = -1;

    for (const [id, row] of rows) {
      if (retainedIds.has(id)) continue;
      if (row.element.contains(active)) removedFocusIndex = previous.visibleIds.indexOf(id);
      row.dispose();
      rows.delete(id);
    }

    let next = list.firstElementChild;
    for (const id of visibleIds) {
      let row = rows.get(id);
      if (!row) {
        row = mountRow(rowTemplate, editTemplate, model, id);
        rows.set(id, row);
      }
      if (row.element !== next) list.insertBefore(row.element, next);
      next = row.element.nextElementSibling;
    }

    if (removedFocusIndex !== -1) {
      const neighbor = rows.get(visibleIds[Math.min(removedFocusIndex, visibleIds.length - 1)]);
      const fallback = previous.filter !== filter ? filterButtons[filter] : neighbor?.checkbox ?? addInput;
      fallback.focus();
    }
  }

  function renderSummary() {
    const summary = model.getSummary();
    const { visibleIds, filter, storageWarning } = summary;

    if (previous?.filter !== filter) {
      for (const [index, button] of filterButtons.entries()) {
        if (index === filter || index === previous?.filter || !previous) {
          button.setAttribute("aria-pressed", String(index === filter));
        }
      }
    }
    if (previous?.remaining !== summary.remaining) remaining.textContent = `${summary.remaining} remaining`;
    if (previous?.storageWarning !== storageWarning) {
      warning.textContent = storageWarning;
      warning.hidden = !storageWarning;
    }

    const emptyMessage = visibleIds.length ? "" : emptyMessages[summary.total === 0 ? 0 : filter];
    if (empty.textContent !== emptyMessage) {
      empty.textContent = emptyMessage;
      empty.hidden = !emptyMessage;
    }

    const previousIds = previous?.visibleIds;
    if (visibleIds !== previousIds && (
      visibleIds.length !== previousIds?.length || visibleIds.some((id, index) => id !== previousIds[index])
    )) {
      reconcileRows(summary);
    }
    previous = summary;
  }

  root.replaceChildren(content);
  const unsubscribe = model.subscribeSummary(renderSummary);
  renderSummary();

  return () => {
    unsubscribe();
    events.abort();
    for (const row of rows.values()) row.dispose();
    rows.clear();
    for (const element of elements) element.remove();
  };
}

function bindTitleForm(form, input, signal, commit) {
  input.addEventListener("input", () => input.setCustomValidity(""), { signal });
  form.addEventListener("submit", (event) => {
    event.preventDefault();
    const title = input.value.trim();
    if (!title) {
      input.setCustomValidity("Enter a task title.");
      input.reportValidity();
      return;
    }
    commit(title);
  }, { signal });
}

function mountRow(rowTemplate, editTemplate, model, id) {
  const element = rowTemplate.content.firstElementChild.cloneNode(true);
  element.dataset.todoRow = String(id);
  const checkbox = element.querySelector("input");
  const title = element.querySelector("span");
  const [editButton, deleteButton] = element.querySelectorAll("button");
  const events = new AbortController();
  let previous;
  let editor;

  function disposeEditor() {
    if (!editor) return;
    editor.events.abort();
    editor.form.remove();
    editor = undefined;
  }

  function finishEditing() {
    const restoreFocus = editor.form.contains(element.ownerDocument.activeElement);
    disposeEditor();
    if (restoreFocus) editButton.focus();
  }

  function startEditing() {
    if (editor) {
      editor.input.focus();
      return;
    }

    const form = editTemplate.content.firstElementChild.cloneNode(true);
    const input = form.querySelector("input");
    const cancel = form.querySelector('button[type="button"]');
    const events = new AbortController();
    editor = { form, input, events };
    input.value = previous.title;
    bindTitleForm(form, input, events.signal, (draft) => {
      const changed = model.dispatch("edit", id, draft);
      if (editor && (changed || model.getRow(id)?.title === draft)) finishEditing();
    });
    cancel.addEventListener("click", finishEditing, { signal: events.signal });
    form.addEventListener("keydown", (event) => {
      if (event.key !== "Escape" || event.isComposing) return;
      event.preventDefault();
      finishEditing();
    }, { signal: events.signal });
    element.append(form);
    input.focus();
    input.select();
  }

  checkbox.addEventListener("change", () => model.dispatch("toggle", id), { signal: events.signal });
  editButton.addEventListener("click", startEditing, { signal: events.signal });
  deleteButton.addEventListener("click", () => model.dispatch("delete", id), { signal: events.signal });

  function render() {
    const row = model.getRow(id);
    if (!row) return;
    if (previous?.title !== row.title) title.textContent = row.title;
    if (previous?.completed !== row.completed) {
      checkbox.checked = row.completed;
      element.toggleAttribute("data-completed", row.completed);
    }
    previous = row;
  }

  const unsubscribe = model.subscribeRow(id, render);
  render();

  return {
    element,
    checkbox,
    dispose() {
      unsubscribe();
      events.abort();
      disposeEditor();
      element.remove();
    },
  };
}

import {
  Fragment,
  PureComponent,
  createElement as h,
  memo,
  useCallback,
  useLayoutEffect,
  useRef,
  useState,
  useSyncExternalStore,
} from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";

const filterNames = ["All", "Active", "Completed"];
const emptyMessages = ["No tasks yet.", "No active tasks.", "No completed tasks."];

function readTitle(event, input) {
  event.preventDefault();
  const title = input.value.trim();
  if (!title) {
    input.setCustomValidity("Enter a task title.");
    input.reportValidity();
  }
  return title;
}

function clearTitleValidity(event) {
  event.currentTarget.setCustomValidity("");
}

function hasFocusedEditor(list) {
  const active = list.ownerDocument.activeElement;
  return list.contains(active) && active.matches(".todo-edit input");
}

function preserveEditorFocus(event, list) {
  if (event.button === 0 && hasFocusedEditor(list)) event.preventDefault();
}

const TodoRow = memo(function TodoRow({ model, id }) {
  const subscribe = useCallback((listener) => model.subscribeRow(id, listener), [model, id]);
  const getSnapshot = useCallback(() => model.getRow(id), [model, id]);
  const row = useSyncExternalStore(subscribe, getSnapshot);
  const [editorTitle, setEditorTitle] = useState(null);
  const editorInput = useRef(null);
  const editButton = useRef(null);

  useLayoutEffect(() => {
    const input = editorInput.current;
    if (input) {
      input.focus();
      input.select();
    }
  }, [editorTitle]);

  if (!row) return null;

  function startEditing() {
    if (editorInput.current) editorInput.current.focus();
    else setEditorTitle(row.title);
  }

  function finishEditing() {
    const form = editorInput.current.form;
    if (form.contains(form.ownerDocument.activeElement)) editButton.current.focus();
    setEditorTitle(null);
  }

  function saveTitle(event) {
    const draft = readTitle(event, editorInput.current);
    if (draft && (model.dispatch("edit", id, draft) || model.getRow(id)?.title === draft)) {
      finishEditing();
    }
  }

  function cancelOnEscape(event) {
    if (event.key !== "Escape" || event.nativeEvent.isComposing) return;
    event.preventDefault();
    finishEditing();
  }

  return h("li", { className: "todo-row", "data-todo-row": id, "data-completed": row.completed ? "" : undefined },
    h("label", { className: "todo-task" },
      h("input", { type: "checkbox", checked: row.completed, onChange: () => model.dispatch("toggle", id) }),
      h("span", null, row.title),
    ),
    h("div", { className: "todo-actions" },
      h("button", { type: "button", ref: editButton, onClick: startEditing }, "Edit"),
      h("button", { type: "button", className: "todo-delete", onClick: () => model.dispatch("delete", id) }, "Delete"),
    ),
    editorTitle !== null && h("form", { className: "todo-edit", onSubmit: saveTitle, onKeyDown: cancelOnEscape },
      h("label", { className: "todo-field" }, "Edit task title ",
        h("input", {
          type: "text", maxLength: 240, required: true, ref: editorInput,
          defaultValue: editorTitle, onInput: clearTitleValidity,
        }),
      ),
      h("div", { className: "todo-actions" },
        h("button", { type: "submit" }, "Save"),
        h("button", { type: "button", onClick: finishEditing }, "Cancel"),
      ),
    ),
  );
});

const TodoRows = memo(function TodoRows({ model, visibleIds }) {
  return visibleIds.map((id) => h(TodoRow, { key: id, model, id }));
});

class TodoList extends PureComponent {
  // Capture focus before React removes a row and drops its focused element.
  getSnapshotBeforeUpdate(previous) {
    const { visibleIds, list } = this.props;
    if (visibleIds === previous.visibleIds) return -1;

    const active = list.current.ownerDocument.activeElement;
    if (!list.current.contains(active)) return -1;
    const id = Number(active.closest("[data-todo-row]")?.dataset.todoRow);
    return visibleIds.includes(id) ? -1 : previous.visibleIds.indexOf(id);
  }

  componentDidUpdate(previous, _state, removedFocusIndex) {
    if (removedFocusIndex === -1) return;

    const { filter, visibleIds, list, filters, addInput } = this.props;
    if (previous.filter !== filter) {
      filters.current.children[filter].focus();
      return;
    }

    const index = Math.min(removedFocusIndex, visibleIds.length - 1);
    const neighbor = list.current.children[index]?.querySelector('.todo-task input');
    (neighbor ?? addInput.current).focus();
  }

  render() {
    const { list, model, visibleIds } = this.props;
    return h("ul", {
      className: "todo-list", role: "list", "aria-label": "Tasks", ref: list,
      onMouseDown(event) {
        if (event.target.closest(".todo-task, .todo-delete")) preserveEditorFocus(event, event.currentTarget);
      },
      onClick(event) {
        if (!hasFocusedEditor(event.currentTarget)) return;
        const checkbox = event.target.closest(".todo-task")?.control;
        if (checkbox && event.target !== checkbox) {
          // Use the checkbox directly so the label's default action cannot move focus.
          event.preventDefault();
          checkbox.click();
        }
      },
    }, h(TodoRows, { model, visibleIds }));
  }
}

function TodoApp({ model }) {
  const { visibleIds, filter, remaining, total, storageWarning } = useSyncExternalStore(
    model.subscribeSummary, model.getSummary,
  );
  const addInput = useRef(null);
  const filters = useRef(null);
  const list = useRef(null);
  const emptyMessage = visibleIds.length ? "" : emptyMessages[total === 0 ? 0 : filter];

  function addTask(event) {
    const input = addInput.current;
    const title = readTitle(event, input);
    if (title && model.dispatch("add", undefined, title)) {
      input.value = "";
      if (event.currentTarget.contains(input.ownerDocument.activeElement)) input.focus();
    }
  }

  return h(Fragment, null,
    h("h1", null, "To-do"),
    h("form", { className: "todo-add", onSubmit: addTask },
      h("label", { className: "todo-field" }, "New task ",
        h("input", { type: "text", maxLength: 240, required: true, ref: addInput, onInput: clearTitleValidity }),
      ),
      h("button", { type: "submit" }, "Add task"),
    ),
    h("div", { className: "todo-toolbar" },
      h("div", {
        className: "todo-filters", role: "group", "aria-label": "Filter tasks", ref: filters,
        onMouseDown: (event) => preserveEditorFocus(event, list.current),
      }, filterNames.map((name, index) => h("button", {
        key: name, type: "button", "aria-pressed": index === filter, onClick: () => model.dispatch("filter", index),
      }, name))),
      h("p", {
        className: "todo-summary", "data-remaining": "", role: "status", "aria-live": "polite", "aria-atomic": "true",
      }, `${remaining} remaining`),
    ),
    h("p", { className: "todo-warning", role: "status", hidden: !storageWarning }, storageWarning),
    h(TodoList, { model, visibleIds, filter, list, filters, addInput }),
    h("p", { className: "todo-empty", "data-empty": "", hidden: !emptyMessage }, emptyMessage),
  );
}

export function mountTodoReact(root, model) {
  const reactRoot = createRoot(root);
  flushSync(() => reactRoot.render(h(TodoApp, { model })));
  return () => reactRoot.unmount();
}

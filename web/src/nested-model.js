const rowKeys = [1, 2, 3];

function createChannel(readSnapshot) {
  const subscribers = new Set();
  let snapshot = readSnapshot();

  return {
    getSnapshot: () => snapshot,
    getSubscriberCount: () => subscribers.size,
    subscribe(render) {
      subscribers.add(render);
      return () => subscribers.delete(render);
    },
    publish() {
      const next = readSnapshot();
      if (next.every((value, index) => value === snapshot[index])) return;

      const previous = snapshot;
      snapshot = next;
      for (const render of subscribers) render(next, previous);
    },
  };
}

export function createNestedModel(wasm, instance) {
  wasm._nested_start(instance);
  try {
    const parent = createChannel(() => [
      Boolean(wasm._nested_parent(instance, 0)),
      wasm._nested_parent(instance, 1),
      wasm._nested_parent(instance, 2),
    ]);
    const rows = rowKeys.map((key) => ({
      key,
      channel: createChannel(() => [
        Number(wasm._nested_row(instance, key, 0)),
        Boolean(wasm._nested_row(instance, key, 1)),
      ]),
    }));

    function publishRow(channel) {
      channel.publish();
      parent.publish();
    }

    return {
      parent,
      rows,
      getSubscriberCount() {
        return rows.reduce((count, row) => count + row.channel.getSubscriberCount(),
          parent.getSubscriberCount());
      },
      toggleChildren() {
        wasm._nested_toggle_children(instance);
        if (wasm._nested_parent(instance, 0)) {
          for (const { channel } of rows) channel.publish();
        }
        parent.publish();
      },
      edit(key, value) {
        const { channel } = rows[key - 1];
        if (channel.getSnapshot()[0] === value) return;
        wasm._nested_edit(instance, key, value);
        publishRow(channel);
      },
      toggle(key) {
        wasm._nested_toggle(instance, key);
        publishRow(rows[key - 1].channel);
      },
      dispose() {
        wasm._nested_dispose(instance);
      },
    };
  } catch (error) {
    wasm._nested_dispose(instance);
    throw error;
  }
}

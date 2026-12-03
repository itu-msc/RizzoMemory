#!/usr/bin/env python3
"""Generate the reactive hosts and expected stdout from finite abstract traces.

The oracle uses ordinary Python values and per-input transitions. It does not
run Rizzo or inspect the generated C implementation.
"""
from pathlib import Path
import json

FIXTURES = Path(__file__).resolve().parent / "fixtures"


class History:
    names = ("active", "history", "scaled", "score", "latest")
    lists = (False, True, True, False, False)
    channels = ("a", "b", "choice", "adjustment", "idle")

    def __init__(self):
        self.inputs = [2, 10]
        self.choice = 0
        self.adjustment = 0
        self.history = [2]

    def values(self):
        active = self.inputs[self.choice]
        return (active, self.history, [2 * n for n in self.history],
                sum(self.history) + self.adjustment, 2 * (active + 1))

    def tick(self, channel, value):
        if channel in ("a", "b"):
            self.inputs[self.channels.index(channel)] = value
        elif channel == "choice":
            self.choice = value
        elif channel == "adjustment":
            self.adjustment = value
        changed = channel == "choice" or channel == self.channels[self.choice]
        if changed:
            self.history = [self.inputs[self.choice], *self.history]
        return (changed, changed, changed, changed or channel == "adjustment", changed)


class Switch:
    names = ("same", "merged", "sampled", "watched", "switched", "stateful",
             "total", "same_merge")
    lists = (False,) * 8
    channels = ("x", "y", "old", "fresh", "change", "idle")

    def __init__(self):
        self.y = 5
        self.replaced = False
        self.heads = [3, 0, 105, 0, 3, 3, 3, 0]

    def values(self):
        return self.heads

    def tick(self, channel, value):
        changed = [False] * len(self.names)

        def emit(index, result):
            self.heads[index] = result
            changed[index] = True

        if channel == "x":
            emit(0, 3 * value)
            emit(1, 100 + value)
            emit(2, 100 * value + self.y)
            if value != 0:
                emit(3, 3 * value)
            emit(7, 300 + 12 * value)
        elif channel == "y":
            self.y = value
            emit(1, 200 + value)
        elif channel == "old" and not self.replaced:
            emit(4, value)
            emit(5, value)
        elif channel == "change" and not self.replaced:
            self.replaced = True
            emit(4, 100 + value)
            emit(5, self.heads[5] + value)
        elif channel == "fresh" and self.replaced:
            emit(4, value)
            emit(5, value)
        if changed[4]:
            emit(6, self.heads[6] + self.heads[4])
        return changed


def attach(slot, group):
    return ("attach", slot, group, 0)


def detach(slot):
    return ("detach", slot, 0, 0)


def tick(group, channel, value):
    return ("tick", group, channel, value)


def hold(slot):
    return ("hold", slot, 0, 0)


def release(slot):
    return ("release", slot, 0, 0)


HISTORY_ACTIONS = [
    attach(0, 0), attach(1, 0),
    tick(0, "b", 8), tick(0, "a", 4), hold(0),
    tick(0, "a", 4), tick(0, "adjustment", -3),
    tick(0, "choice", 1), tick(0, "a", -6), tick(0, "b", 0),
    tick(0, "idle", 99), tick(0, "choice", 0),
    tick(1, "a", 11), hold(1), detach(0), detach(1),
    tick(0, "b", 21), attach(0, 1), attach(1, 0),
    tick(1, "choice", 1), tick(0, "a", 2),
    tick(1, "b", -7), tick(0, "adjustment", 12),
    release(0), tick(1, "a", 18), tick(0, "choice", 1),
    release(1), hold(0), detach(0), attach(0, 0),
    tick(0, "b", 9), tick(0, "choice", 1),
    tick(0, "b", 9), tick(1, "idle", 0),
]

SWITCH_ACTIONS = [
    attach(0, 0), attach(1, 1),
    tick(0, "idle", 99), tick(0, "fresh", 7),
    tick(0, "y", 8), tick(0, "x", 2), tick(0, "x", 2),
    tick(0, "x", 0), tick(1, "x", -1),
    tick(0, "old", -5), tick(0, "change", 11),
    tick(0, "old", 20), tick(0, "fresh", 6),
    tick(0, "change", 50), tick(0, "fresh", 6),
    tick(1, "old", 4), tick(1, "change", -3), tick(1, "fresh", -9),
    detach(0), tick(0, "fresh", 20), attach(0, 1),
    tick(1, "old", 17), tick(1, "fresh", 8), tick(1, "change", 2),
    tick(1, "x", 5), detach(1), tick(1, "fresh", 0),
    attach(1, 0), tick(0, "change", -4), tick(0, "old", 7),
    tick(0, "fresh", -8), tick(1, "idle", 2),
]


def render(value):
    if isinstance(value, list):
        return "[" + ",".join(map(str, value)) + "]"
    return str(value)


def oracle(model, actions):
    slots = [None, None]
    held = [None, None]
    for mode, which, arg, value in actions:
        updates = [None, None]
        if mode == "attach":
            assert slots[which] is None
            slots[which] = (arg, model())
            line = f"attach {which} group={arg}"
        elif mode == "detach":
            assert slots[which] is not None
            slots[which] = None
            line = f"detach {which}"
        elif mode == "hold":
            assert slots[which] is not None and held[which] is None
            held[which] = list(slots[which][1].values()[1])
            line = f"hold {which}"
        elif mode == "release":
            assert held[which] is not None
            held[which] = None
            line = f"release {which}"
        else:
            assert mode == "tick"
            line = f"tick {which} {arg}={value}"
            for i, slot in enumerate(slots):
                if slot is not None:
                    group, state = slot
                    updates[i] = (state.tick(arg, value) if group == which
                                  else [False] * len(model.names))
        for i, slot in enumerate(slots):
            if slot is not None:
                fields = []
                for j, (name, val) in enumerate(zip(model.names, slot[1].values())):
                    flag = f"/{int(updates[i][j])}" if mode == "tick" else ""
                    fields.append(f"{name}={render(val)}{flag}")
                line += f" | m{i} " + " ".join(fields)
            if held[i] is not None:
                line += f" | held{i}={render(held[i])}"
        yield line


HOST = r'''/* Generated by reactive-generate.py. */
#include "corpus.h"
#include <stdarg.h>
#include <string.h>

enum { CHANNELS = @CHANNELS@, OUTPUTS = @OUTPUTS@, SLOTS = 2, GROUPS = 2 };
enum action_kind { ATTACH, DETACH, TICK, HOLD, RELEASE };
static const char *const channel_names[] = {@CHANNEL_NAMES@};
static const char *const output_names[] = {@OUTPUT_NAMES@};
static const bool is_list[] = {@LIST_FLAGS@};
static const struct action {
    enum action_kind kind;
    unsigned which, arg;
    int64_t value;
    const char *expected;
} actions[] = {
@ACTIONS@
};

struct slot {
    rz_box_t root, saved;
    bool live, held;
};

static void verify(bool condition, const char *label)
{
    if (!condition) {
        fprintf(stderr, "reactive fixture: %s\n", label);
        exit(EXIT_FAILURE);
    }
}

static void append(char *line, size_t capacity, const char *format, ...)
{
    size_t offset = strlen(line);
    va_list args;
    va_start(args, format);
    int n = vsnprintf(line + offset, capacity - offset, format, args);
    va_end(args);
    verify(n >= 0 && (size_t)n < capacity - offset, "trace line capacity");
}

static int64_t integer(rz_box_t value)
{
    verify(value.kind == RZ_BOX_INT, "integer value");
    return rz_unbox_int(value);
}

static rz_signal_t *output(rz_box_t root, unsigned index)
{
    for (unsigned i = 0; i < index; ++i)
        root = rz_object_get_field(rz_unbox_ptr(root), 1);
    if (index + 1 < OUTPUTS)
        root = rz_object_get_field(rz_unbox_ptr(root), 0);
    verify(root.kind == RZ_BOX_PTR &&
           rz_object_get_type(rz_unbox_ptr(root)) == RZ_SIGNAL, "signal output");
    return (rz_signal_t *)rz_unbox_ptr(root);
}

static void render_list(char *line, size_t capacity, rz_box_t value)
{
    append(line, capacity, "[");
    for (unsigned n = 0;; ++n) {
        verify(n < 64 && value.kind == RZ_BOX_PTR, "list value");
        rz_object_t *node = rz_unbox_ptr(value);
        if (rz_object_tag(node) == RZ_TAG_LIST_NIL)
            break;
        verify(rz_object_tag(node) == RZ_TAG_LIST_CONS, "list constructor");
        append(line, capacity, "%s%" PRId64, n ? "," : "",
               integer(rz_object_get_field(node, 0)));
        value = rz_object_get_field(node, 1);
    }
    append(line, capacity, "]");
}

int main(void)
{
    corpus_begin();
    struct slot slots[SLOTS] = {0};
    rz_channel_t channels[GROUPS][CHANNELS];
    for (unsigned g = 0; g < GROUPS; ++g)
        for (unsigned c = 0; c < CHANNELS; ++c)
            channels[g][c] = rz_channel_alloc();

    for (size_t i = 0; i < sizeof(actions) / sizeof(actions[0]); ++i) {
        const struct action *a = &actions[i];
        struct slot *s = &slots[a->which];
        char line[4096] = "";
        switch (a->kind) {
        case ATTACH: {
            verify(!s->live, "attach vacant slot");
            rz_box_t args[CHANNELS - 1];
            for (unsigned c = 0; c < CHANNELS - 1; ++c)
                args[c] = rz_make_channel(channels[a->arg][c]);
            s->root = rz_call(rizz_@MODEL@, CHANNELS - 1, args);
            s->live = true;
            append(line, sizeof(line), "attach %u group=%u", a->which, a->arg);
            break;
        }
        case DETACH:
            verify(s->live, "detach live slot");
            rz_refcount_dec_box(s->root);
            s->live = false;
            append(line, sizeof(line), "detach %u", a->which);
            break;
        case TICK:
            rz_step(channels[a->which][a->arg], rz_make_int(a->value));
            append(line, sizeof(line), "tick %u %s=%" PRId64, a->which,
                   channel_names[a->arg], a->value);
            break;
        case HOLD:
            verify(s->live && !s->held && is_list[1], "hold history");
            s->saved = output(s->root, 1)->head;
            rz_refcount_inc_box(s->saved);
            s->held = true;
            append(line, sizeof(line), "hold %u", a->which);
            break;
        case RELEASE:
            verify(s->held, "release snapshot");
            rz_refcount_dec_box(s->saved);
            s->held = false;
            append(line, sizeof(line), "release %u", a->which);
            break;
        }
        for (unsigned m = 0; m < SLOTS; ++m) {
            if (slots[m].live) {
                append(line, sizeof(line), " | m%u", m);
                for (unsigned j = 0; j < OUTPUTS; ++j) {
                    rz_signal_t *sig = output(slots[m].root, j);
                    append(line, sizeof(line), " %s=", output_names[j]);
                    if (is_list[j])
                        render_list(line, sizeof(line), sig->head);
                    else
                        append(line, sizeof(line), "%" PRId64, integer(sig->head));
                    if (a->kind == TICK)
                        append(line, sizeof(line), "/%d", rz_signal_updated(sig));
                }
            }
            if (slots[m].held) {
                append(line, sizeof(line), " | held%u=", m);
                render_list(line, sizeof(line), slots[m].saved);
            }
        }
        if (strcmp(line, a->expected) != 0) {
            fprintf(stderr, "action %zu:\nexpected: %s\nactual:   %s\n",
                    i, a->expected, line);
            return EXIT_FAILURE;
        }
        puts(line);
        if (i == 1)
            corpus_snapshot("setup");
    }
    corpus_snapshot("events");
    for (unsigned m = 0; m < SLOTS; ++m) {
        if (slots[m].held)
            rz_refcount_dec_box(slots[m].saved);
        if (slots[m].live)
            rz_refcount_dec_box(slots[m].root);
    }
    corpus_end();
    return 0;
}
'''


def generate(name, model, actions):
    expected = list(oracle(model, actions))
    rows = []
    for (mode, which, arg, value), line in zip(actions, expected):
        if mode == "tick":
            arg = model.channels.index(arg)
        rows.append(f"    {{{mode.upper()}, {which}, {arg}, {value}, {json.dumps(line)}}},")
    substitutions = {
        "MODEL": name.replace("-", "_"),
        "CHANNELS": str(len(model.channels)),
        "OUTPUTS": str(len(model.names)),
        "CHANNEL_NAMES": ", ".join(map(json.dumps, model.channels)),
        "OUTPUT_NAMES": ", ".join(map(json.dumps, model.names)),
        "LIST_FLAGS": ", ".join("true" if is_list else "false" for is_list in model.lists),
        "ACTIONS": "\n".join(rows),
    }
    host = HOST
    for key, value in substitutions.items():
        host = host.replace(f"@{key}@", value)
    (FIXTURES / f"{name}.c").write_text(host, encoding="utf-8")
    (FIXTURES / f"{name}.expected").write_text("\n".join(expected) + "\n", encoding="utf-8")


if __name__ == "__main__":
    generate("reactive-history", History, HISTORY_ACTIONS)
    generate("reactive-switch", Switch, SWITCH_ACTIONS)

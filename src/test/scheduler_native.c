#include <errno.h>
#include <inttypes.h>

/* Use the generated program and the native host in one translation unit. */
#define main scheduler_generated_main
#include "scheduler_model.c"
#undef main
#include "scheduler-config.h"

enum input { X, Y, OLD, NEW, SWITCH, INPUT_COUNT };
enum output { SAMPLED, DIAMOND, SELECTED, WATCHED, SWITCHED, SWITCHED_BOTH, STATE, OUTPUT_COUNT };

static const char *output_name[OUTPUT_COUNT] = {
    "sampled", "diamond", "selected", "watched", "switched", "switched_both", "state",
};

static const char *scenario;
static uint32_t step_number;

static void check(const char *label, int64_t actual, int64_t expected)
{
    if (actual != expected) {
        fprintf(stderr, "%s step %" PRIu32 " %s: got %" PRId64 ", expected %" PRId64 "\n",
                scenario, step_number, label, actual, expected);
        exit(EXIT_FAILURE);
    }
}

static rz_signal_t *as_signal(rz_box_t box)
{
    check("signal box kind", box.kind, RZ_BOX_PTR);
    check("signal object type", rz_object_get_type(rz_unbox_ptr(box)), RZ_SIGNAL);
    return (rz_signal_t *)rz_unbox_ptr(box);
}

static void check_signal(const char *label, rz_signal_t *signal, int64_t head, bool updated, bool trace)
{
    check("integer head kind", signal->head.kind, RZ_BOX_INT);
    int64_t actual_head = rz_unbox_int(signal->head);
    bool actual_updated = rz_signal_updated(signal);
    check(label, actual_head, head);
    check(label, actual_updated, updated);
    if (trace)
        printf(" %s=%" PRId64 "/%d", label, actual_head, actual_updated);
}

static void step(rz_channel_t channel, int64_t value)
{
    ++step_number;
    printf("%s %" PRIu32 " channel=%" PRId64 " input=%" PRId64, scenario, step_number, channel, value);
    rz_step(channel, rz_make_int(value));
}

static void check_empty_heap(void)
{
    check("heap size", rz_heap_size, 0);
    check("empty heap links", rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head, true);
#ifdef RZ_HEAP_STATS
    check("live index edges", rz_heap_stats.live_edges, 0);
#endif
}

struct model {
    rz_channel_t channels[INPUT_COUNT];
    rz_object_t *root;
    int64_t expected[OUTPUT_COUNT];
    bool updated[OUTPUT_COUNT];
    bool switched;
    bool switched_both;
};

static void check_model(const struct model *model, bool trace)
{
    if (model->root == NULL)
        return;
    rz_box_t rest = rz_make_ptr(model->root);
    for (int i = 0; i < OUTPUT_COUNT; ++i) {
        /* Rizzo lowers a tuple with more than two elements to nested pairs. */
        rz_box_t signal = rest;
        if (i < OUTPUT_COUNT - 1) {
            signal = rz_object_get_field(rz_unbox_ptr(rest), 0);
            rest = rz_object_get_field(rz_unbox_ptr(rest), 1);
        }
        check_signal(output_name[i], as_signal(signal), model->expected[i], model->updated[i], trace);
    }
}

static void create_model(struct model *model, bool new_channels)
{
    rz_box_t args[INPUT_COUNT];
    for (int i = 0; i < INPUT_COUNT; ++i) {
        if (new_channels)
            model->channels[i] = rz_channel_alloc();
        args[i] = rz_make_channel(model->channels[i]);
    }
    model->root = rz_unbox_ptr(rz_call(rizz_scheduler_model, INPUT_COUNT, args));
    memset(model->updated, 0, sizeof(model->updated));
    memset(model->expected, 0, sizeof(model->expected));
    model->expected[SAMPLED] = 100;
    model->expected[DIAMOND] = 1;
    model->switched = false;
    model->switched_both = false;
    check_model(model, false);
}

static void drop_model(struct model *model)
{
    rz_refcount_dec(model->root);
    model->root = NULL;
}

static void update(struct model *model, enum output output, int64_t value)
{
    model->expected[output] = value;
    model->updated[output] = true;
}

/* Predict the event semantics for each input before stepping the runtime. */
static void expect_model_input(struct model *model, enum input input, int64_t value)
{
    switch (input) {
    case X:
        update(model, SAMPLED, 10000 * value + 100 + value);
        update(model, DIAMOND, 3 * value + 1);
        update(model, SELECTED, 3100 + 1001 * value);
        if (value != 0)
            update(model, WATCHED, 7);
        update(model, STATE, model->expected[STATE] + value);
        break;
    case Y:
        update(model, SELECTED, 2200 + value);
        break;
    case OLD:
        update(model, SELECTED, 1000 + value);
        if (!model->switched)
            update(model, SWITCHED, value);
        if (!model->switched_both) {
            model->switched_both = value > 0;
            update(model, SWITCHED_BOTH, model->switched_both ? 2000 + value : value);
        }
        break;
    case NEW:
        if (model->switched)
            update(model, SWITCHED, 1000 + value);
        if (model->switched_both)
            update(model, SWITCHED_BOTH, 2000 + value);
        break;
    case SWITCH:
        if (!model->switched) {
            model->switched = true;
            update(model, SWITCHED, 1000 + value);
        }
        break;
    case INPUT_COUNT:
        break;
    }
}

static void step_models(struct model *models, size_t count, size_t target, enum input input,
                        rz_channel_t channel, int64_t value)
{
    for (size_t i = 0; i < count; ++i)
        memset(models[i].updated, 0, sizeof(models[i].updated));
    if (models[target].root != NULL)
        expect_model_input(&models[target], input, value);
    step(channel, value);
    printf(" model=%zu", target);
    for (size_t i = 0; i < count; ++i)
        check_model(&models[i], i == target);
    putchar('\n');
}

static void test_per_input(void)
{
    scenario = "per-input";
    struct model models[2] = {0};
    create_model(&models[0], true);
    create_model(&models[1], true);
    rz_channel_t idle = rz_channel_alloc();
    const struct { size_t target; enum input input; int64_t value; } inputs[] = {
        {0, INPUT_COUNT, 99}, {0, NEW, 9}, {0, Y, 20}, {0, X, 1}, {0, X, 1},
        {1, X, 2}, {0, X, 0}, {0, Y, 21}, {0, INPUT_COUNT, 99},
        {0, OLD, -3}, {0, SWITCH, 4}, {0, OLD, 3}, {0, NEW, 5}, {0, OLD, 6},
        {0, SWITCH, 22}, {1, Y, 23}, {0, NEW, 7}, {0, INPUT_COUNT, 99},
    };
    for (size_t i = 0; i < sizeof(inputs) / sizeof(inputs[0]); ++i) {
        size_t target = inputs[i].target;
        enum input input = inputs[i].input;
        rz_channel_t channel = input == INPUT_COUNT ? idle : models[target].channels[input];
        step_models(models, 2, target, input, channel, inputs[i].value);
    }
    drop_model(&models[0]);
    step_models(models, 2, 0, X, models[0].channels[X], 1);
    create_model(&models[0], true);
    step_models(models, 2, 0, X, models[0].channels[X], 4);
    drop_model(&models[1]);
    drop_model(&models[0]);
    check_empty_heap();
}

static rz_box_t channel_tail(rz_channel_t channel)
{
    rz_box_t temporary = rz_builtin_make_channel_signal(channel, RZ_UNIT);
    rz_box_t tail = as_signal(temporary)->tail;
    rz_refcount_inc_box(tail);
    rz_refcount_dec_box(temporary);
    return tail;
}

static rz_box_t on_wait(rz_channel_t channel, int64_t head, rz_fun *continuation)
{
    rz_box_t thunk = rz_lift_c_fun(continuation, 3, (rz_box_t[]){rz_make_channel(channel)}, 1);
    rz_box_t delayed = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, thunk));
    rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delayed, rz_builtin_make_wait_later(channel)));
    return rz_make_ptr_sig(rz_signal_ctor(rz_make_int(head), tail));
}

static rz_box_t on_reordered_waits(rz_channel_t left, rz_channel_t right, int64_t head);

static rz_box_t reorder_waits(size_t argc, rz_box_t *args)
{
    check("reorder argument count", argc, 4);
    rz_object_t *selection = rz_unbox_ptr(args[3]);
    int tag = rz_object_tag(selection);
    check("only one branch is ready", tag == RZ_TAG_SYNC_LEFT || tag == RZ_TAG_SYNC_RIGHT, true);
    int64_t value = rz_unbox_int(rz_object_get_field(selection, 0));
    rz_refcount_dec(selection);
    return on_reordered_waits(rz_unbox_int(args[1]), rz_unbox_int(args[0]),
                              tag == RZ_TAG_SYNC_LEFT ? value : -value);
}

static rz_box_t on_reordered_waits(rz_channel_t left, rz_channel_t right, int64_t head)
{
    rz_box_t thunk = rz_lift_c_fun(reorder_waits, 4, (rz_box_t[]){rz_make_channel(left), rz_make_channel(right)}, 2);
    rz_box_t delayed = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, thunk));
    rz_box_t sync = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_SYNC, 2,
        rz_builtin_make_wait_later(left), rz_builtin_make_wait_later(right)));
    rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delayed, sync));
    return rz_make_ptr_sig(rz_signal_ctor(rz_make_int(head), tail));
}

static void test_reordered_waits(void)
{
    scenario = "reordered-waits";
    rz_channel_t left = rz_channel_alloc();
    rz_channel_t right = rz_channel_alloc();
    rz_box_t signal = on_reordered_waits(left, right, 0);
#if defined(RZ_HEAP_STATS) && RZ_HEAP_SCHEDULER == 3
    uint64_t before_stable = rz_heap_stats.delta_stable_hits;
    uint64_t before_links = rz_heap_stats.delta_refresh_edge_links;
    uint64_t before_unlinks = rz_heap_stats.delta_refresh_edge_unlinks;
#endif
    step(left, 3);
    check_signal("first left", as_signal(signal), 3, true, true);
    putchar('\n');
    step(left, 5);
    check_signal("now right", as_signal(signal), -5, true, true);
    putchar('\n');
    step(right, 5);
    check_signal("equal head is fresh", as_signal(signal), -5, true, true);
    putchar('\n');
#if defined(RZ_HEAP_STATS) && RZ_HEAP_SCHEDULER == 3
    check("reordered descriptors are stable", rz_heap_stats.delta_stable_hits - before_stable, 3);
    check("reordered descriptors add no edges", rz_heap_stats.delta_refresh_edge_links - before_links, 0);
    check("reordered descriptors remove no edges", rz_heap_stats.delta_refresh_edge_unlinks - before_unlinks, 0);
#endif
    rz_refcount_dec_box(signal);
    check_empty_heap();
}

static rz_box_t reused_candidate;
static rz_box_t freed_candidate;

static rz_box_t replace_candidates(size_t argc, rz_box_t *args)
{
    check("replacement argument count", argc, 3);
    rz_channel_t channel = rz_unbox_int(args[0]);
    rz_object_t *original = rz_unbox_ptr(reused_candidate);
    rz_object_t *detached = rz_reset_object(original);
    check("unique candidate detach", detached == original, true);
    rz_refcount_dec_box(freed_candidate);
    freed_candidate = rz_make_ptr(NULL);
    rz_object_t *reused = rz_reuse_signal(detached, rz_make_int(80), channel_tail(channel));
    check("reuse preserves address", reused == original, true);
    reused_candidate = rz_make_ptr_sig(reused);
    return rz_make_ptr_sig(rz_signal_ctor(args[2], RZ_NEVER));
}

static void test_lifecycle(void)
{
    scenario = "lifecycle";
    rz_channel_t old = rz_channel_alloc();
    rz_channel_t next = rz_channel_alloc();
    rz_box_t source = rz_builtin_make_channel_signal(old, rz_make_int(50));
    rz_object_t *detached = rz_reset_object(rz_unbox_ptr(source));
    check("unique detach", detached == rz_unbox_ptr(source), true);

    step(old, 1);
    putchar('\n');
    rz_box_t rebound = rz_make_ptr_sig(rz_reuse_signal(detached, rz_make_int(60), channel_tail(next)));
    step(old, 2);
    check_signal("rebound", as_signal(rebound), 60, false, true);
    putchar('\n');
    step(next, 3);
    check_signal("rebound", as_signal(rebound), 3, true, true);
    putchar('\n');
    rz_refcount_dec_box(rebound);
    check_empty_heap();

    /* The continuation removes two later nodes which both match this input.
       It then inserts the reused node before the current cursor. */
    rz_box_t trigger = on_wait(next, 70, replace_candidates);
    reused_candidate = rz_builtin_make_channel_signal(next, rz_make_int(71));
    freed_candidate = rz_builtin_make_channel_signal(next, rz_make_int(72));
    rz_box_t survivor = rz_builtin_make_channel_signal(next, rz_make_int(73));

    step(next, 4);
    check_signal("trigger", as_signal(trigger), 4, true, true);
    check_signal("reused", as_signal(reused_candidate), 80, false, true);
    check_signal("survivor", as_signal(survivor), 4, true, true);
    putchar('\n');
    step(next, 5);
    check_signal("trigger", as_signal(trigger), 4, false, true);
    check_signal("reused", as_signal(reused_candidate), 5, true, true);
    check_signal("survivor", as_signal(survivor), 5, true, true);
    putchar('\n');
    rz_refcount_dec_box(survivor);
    rz_refcount_dec_box(reused_candidate);
    reused_candidate = rz_make_ptr(NULL);
    rz_refcount_dec_box(trigger);
    check_empty_heap();
}

enum { DENSE_COUNT = 160 };
static rz_box_t retained[DENSE_COUNT];

static rz_box_t insert_before_cursor(size_t argc, rz_box_t *args)
{
    check("insertion argument count", argc, 3);
    rz_channel_t channel = rz_unbox_int(args[0]);
    for (int i = 0; i < DENSE_COUNT; ++i)
        retained[i] = rz_builtin_make_channel_signal(channel, rz_make_int(300 + i));
    return rz_make_ptr_sig(rz_signal_ctor(args[2], RZ_NEVER));
}

#if defined(RZ_HEAP_STATS) && RZ_HEAP_SCAN_BUDGET > 0
struct dense_budget_expectation {
    uint64_t seed_before, notify_before, fallback_before;
    bool seed, notify;
};

static struct dense_budget_expectation dense_budget_before(rz_channel_t channel, unsigned dependents)
{
    /* Count this small fixture's actual bucket (including collisions), rather
       than hard-code a sweep threshold or rely on matching the hash layout. */
    size_t waits = 0;
    if (rz_heap_wait_capacity != 0) {
#if RZ_HEAP_CHANNEL_HEADS
        rz_heap_wait_head_t *head = *rz_heap_find_wait_head(channel);
        rz_heap_edge_t *edge = head == NULL ? NULL : head->edges;
#else
        rz_heap_edge_t *edge = rz_heap_wait_buckets[rz_heap_wait_slot(channel, rz_heap_wait_capacity)];
#endif
        for (; edge != NULL; edge = edge->next_target)
            ++waits;
    }
    size_t budget = (rz_heap_size * RZ_HEAP_SCAN_BUDGET + 99) / 100;
    return (struct dense_budget_expectation){
        rz_heap_stats.budget_seed_scans, rz_heap_stats.budget_notify_scans, rz_heap_stats.fallbacks,
        waits > budget, waits <= budget && waits + dependents > budget,
    };
}

static void dense_budget_after(struct dense_budget_expectation expect)
{
    check("budget seed phase", rz_heap_stats.budget_seed_scans - expect.seed_before, expect.seed);
    check("budget notify phase", rz_heap_stats.budget_notify_scans - expect.notify_before, expect.notify);
    check("budget fallback", rz_heap_stats.fallbacks - expect.fallback_before, expect.seed || expect.notify);
    check("budget keeping index", rz_heap_index_available, true);
}
#endif

static void test_dense(void)
{
    scenario = "dense";
    rz_channel_t channel = rz_channel_alloc();
    rz_channel_t unrelated = rz_channel_alloc();
    rz_box_t anchor = rz_builtin_make_channel_signal(unrelated, rz_make_int(40));
    rz_box_t trigger = on_wait(channel, 60, insert_before_cursor);
    rz_box_t peer = rz_builtin_make_channel_signal(channel, rz_make_int(80));
    rz_box_t followers[DENSE_COUNT];
    for (int i = 0; i < DENSE_COUNT; ++i) {
        rz_refcount_inc_box(trigger);
        rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, trigger));
        followers[i] = rz_make_ptr_sig(rz_signal_ctor(rz_make_int(-1), tail));
    }
#ifdef RZ_HEAP_STATS
    uint64_t before_relabels = rz_heap_stats.relabels;
#if RZ_HEAP_SCAN_BUDGET > 0
    struct dense_budget_expectation expect = dense_budget_before(channel, DENSE_COUNT);
#else
    uint64_t before_fallbacks = rz_heap_stats.fallbacks;
#endif
#endif

    /* Repeated insertions before the active cursor squeeze its order labels.
       The original trigger also adds a dense batch of dependent candidates. */
    step(channel, 10);
    check_signal("trigger", as_signal(trigger), 10, true, true);
    check_signal("peer", as_signal(peer), 10, true, true);
    for (int i = 0; i < DENSE_COUNT; ++i) {
        check_signal("newly inserted", as_signal(retained[i]), 300 + i, false, false);
        check_signal("follower", as_signal(followers[i]), 10, true, false);
    }
    putchar('\n');
#ifdef RZ_HEAP_STATS
    check("cursor insertion relabeled the index", rz_heap_stats.relabels > before_relabels,
          RZ_HEAP_SCHEDULER >= 1 && RZ_HEAP_SCHEDULER <= 3);
#if RZ_HEAP_SCAN_BUDGET > 0
    dense_budget_after(expect);
    expect = dense_budget_before(unrelated, 0);
#else
    check("adaptive fallback during fan-out", rz_heap_stats.fallbacks - before_fallbacks, RZ_HEAP_SCHEDULER == 2);
    before_fallbacks = rz_heap_stats.fallbacks;
#endif
#endif

    step(unrelated, 11);
    check_signal("anchor", as_signal(anchor), 11, true, true);
    check_signal("trigger", as_signal(trigger), 10, false, true);
    check_signal("peer", as_signal(peer), 10, false, true);
    for (int i = 0; i < DENSE_COUNT; ++i) {
        check_signal("retained on unrelated input", as_signal(retained[i]), 300 + i, false, false);
        check_signal("follower on unrelated input", as_signal(followers[i]), 10, false, false);
    }
    putchar('\n');
#ifdef RZ_HEAP_STATS
#if RZ_HEAP_SCAN_BUDGET > 0
    dense_budget_after(expect);
    expect = dense_budget_before(channel, 0);
#else
    check("no adaptive fallback on disjoint input", rz_heap_stats.fallbacks - before_fallbacks, 0);
#endif
#endif

    /* The retained signals now form a dense batch of direct channel waiters. */
    step(channel, 12);
    check_signal("anchor", as_signal(anchor), 11, false, true);
    check_signal("peer", as_signal(peer), 12, true, true);
    for (int i = 0; i < DENSE_COUNT; ++i) {
        check_signal("retained", as_signal(retained[i]), 12, true, false);
        check_signal("follower after trigger stopped", as_signal(followers[i]), 10, false, false);
        rz_refcount_dec_box(retained[i]);
        retained[i] = rz_make_ptr(NULL);
        rz_refcount_dec_box(followers[i]);
    }
    putchar('\n');
#ifdef RZ_HEAP_STATS
#if RZ_HEAP_SCAN_BUDGET > 0
    dense_budget_after(expect);
#else
    check("adaptive fallback during channel seeding", rz_heap_stats.fallbacks - before_fallbacks, RZ_HEAP_SCHEDULER == 2);
#endif
#endif
    rz_refcount_dec_box(peer);
    rz_refcount_dec_box(trigger);
    rz_refcount_dec_box(anchor);
    check_empty_heap();
}

static void test_constructor_reuse(void)
{
    scenario = "constructor-reuse";
    rz_channel_t channel = rz_channel_alloc();
    rz_box_t fields = rz_call(rizz_scheduler_fields, 1, (rz_box_t[]){RZ_UNIT});
#if !defined(__RZ_DEBUG_INFO) && !defined(TEST_REUSE_DISABLED)
    uintptr_t original = (uintptr_t)rz_unbox_ptr(fields);
#endif
    rz_box_t reused = rz_call(rizz_scheduler_reuse, 2, (rz_box_t[]){fields, rz_make_channel(channel)});
#if !defined(__RZ_DEBUG_INFO) && !defined(TEST_REUSE_DISABLED)
    check("constructor reused as a signal", (uintptr_t)rz_unbox_ptr(reused) == original, true);
#endif
    check_signal("reused constructor", as_signal(reused), 15, false, false);
    step(channel, 16);
    check_signal("reused constructor", as_signal(reused), 16, true, true);
    putchar('\n');
    rz_refcount_dec_box(reused);
    check_empty_heap();
}

static void test_effectful_shared_later(void)
{
    scenario = "shared effectful Later";
    step_number = 0;
    rz_channel_t channel = rz_channel_alloc();
    rz_box_t arg = rz_make_channel(channel);
    rz_object_t *pair = rz_unbox_ptr(rz_call(rizz_scheduler_memo_model, 1, &arg));
    rz_signal_t *left = as_signal(rz_object_get_field(pair, 0));
    rz_signal_t *right = as_signal(rz_object_get_field(pair, 1));
    check("distinct owners", left != right, true);
    check("shared Later", rz_unbox_ptr(left->tail) == rz_unbox_ptr(right->tail), true);
    rz_random_state = 1;
    step(channel, 0);
    int64_t a = rz_unbox_int(left->head), b = rz_unbox_int(right->head);
    check("first random draw", a == 269761 || b == 269761, true);
    check("second random draw", a == 853505 || b == 853505, true);
    check("left updated", rz_signal_updated(left), true);
    check("right updated", rz_signal_updated(right), true);
    printf(" left=%" PRId64 " right=%" PRId64 "\n", a, b);
    rz_refcount_dec(pair);
    check_empty_heap();
}

static void test_later_equality(void)
{
    scenario = "Later equality";
    step_number = 0;
    rz_box_t arg = rz_make_channel(rz_channel_alloc());
    rz_object_t *pair = rz_unbox_ptr(rz_call(rizz_scheduler_later_equality, 1, &arg));
    check("Later equality", rz_object_tag(rz_unbox_ptr(rz_object_get_field(pair, 0))), RZ_TAG_BOOL_FALSE);
    check("signal equality", rz_object_tag(rz_unbox_ptr(rz_object_get_field(pair, 1))), RZ_TAG_BOOL_FALSE);
    rz_refcount_dec(pair);
    check_empty_heap();
    puts("Later and signal closure equality preserved");
}

static uint32_t next_random(uint32_t *state)
{
    *state ^= *state << 13;
    *state ^= *state >> 17;
    *state ^= *state << 5;
    return *state;
}

static void test_churn(uint32_t seed, uint32_t steps)
{
    scenario = "churn";
    step_number = 0;
    enum { MODEL_COUNT = 12 };
    struct model models[MODEL_COUNT] = {0};
    for (size_t i = 0; i < MODEL_COUNT; ++i)
        create_model(&models[i], true);
    rz_channel_t idle = rz_channel_alloc();
    uint32_t state = seed;
    printf("churn seed=%" PRIu32 " steps=%" PRIu32 "\n", seed, steps);
    for (uint32_t i = 0; i < steps; ++i) {
        size_t target = next_random(&state) % MODEL_COUNT;
        struct model *model = &models[target];
        uint32_t operation = next_random(&state) % 16;
        enum input input = next_random(&state) % (INPUT_COUNT + 1);
        rz_channel_t channel = input == INPUT_COUNT ? idle : model->channels[input];
        if (operation <= 2) {
            drop_model(model);
            if (operation != 0) {
                create_model(model, operation == 2);
                /* An event on a channel from the disposed model must stay silent. */
                if (operation == 2)
                    input = INPUT_COUNT;
            }
        }
        int64_t value = (int64_t)(next_random(&state) % 33) - 16;
        step_models(models, MODEL_COUNT, target, input, channel, value);
    }
    for (size_t i = 0; i < MODEL_COUNT; ++i)
        drop_model(&models[i]);
    check_empty_heap();
}

static uint32_t parse_positive(const char *arg)
{
    char *end;
    errno = 0;
    uintmax_t value = strtoumax(arg, &end, 10);
    if (arg[0] < '0' || arg[0] > '9' || *end != '\0' || errno || value == 0 || value > UINT32_MAX) {
        fprintf(stderr, "Invalid positive uint32: %s\n", arg);
        exit(EXIT_FAILURE);
    }
    return (uint32_t)value;
}

static rz_box_t call_nested_step(size_t argc, rz_box_t *args)
{
    check("nested step argument count", argc, 3);
    rz_step(rz_unbox_int(args[0]), args[2]);
    return rz_make_ptr_sig(rz_signal_ctor(RZ_UNIT, RZ_NEVER));
}

int main(int argc, char **argv)
{
    if (print_scheduler_configuration(argc, argv)) return EXIT_SUCCESS;
    bool nested = argc == 2 && strcmp(argv[1], "--nested") == 0;
    if (!nested && argc != 1 && argc != 3) {
        fprintf(stderr, "Usage: %s [seed steps | --nested]\n", argv[0]);
        return EXIT_FAILURE;
    }
    uint32_t seed = argc == 3 ? parse_positive(argv[1]) : 0;
    uint32_t steps = argc == 3 ? parse_positive(argv[2]) : 0;
    int status = scheduler_generated_main();
    if (status != 0)
        return status;
    if (nested) {
        scenario = "nested";
        rz_channel_t channel = rz_channel_alloc();
        rz_box_t source = on_wait(channel, 60, call_nested_step);
        rz_step(channel, rz_make_int(1));
        rz_refcount_dec_box(source);
        return EXIT_SUCCESS;
    }
    test_per_input();
    test_lifecycle();
    test_dense();
    test_reordered_waits();
    if (steps != 0)
        test_churn(seed, steps);
    test_constructor_reuse();
    test_effectful_shared_later();
    test_later_equality();
    rz_heap_init();
    free(rz_global_output_signals);
    rz_global_output_signals = NULL;
    free(rz_global_port_output_signals);
    rz_global_port_output_signals = NULL;
    return EXIT_SUCCESS;
}

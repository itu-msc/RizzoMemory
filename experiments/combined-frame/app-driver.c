// Uses the earlier counted host and its independent oracle for six controls.
#define DP_DRIVER_MAIN original_driver_main
#include "../destination-passing/driver.c"

static uint64_t *samples;
static unsigned sample_count;
#define APP_EVENT_FIELDS(X) \
    X(scan_visits) X(candidate_visits) X(wait_edge_visits) X(dependent_edge_visits) \
    X(enqueue_attempts) X(enqueues) X(block_visits) X(tree_steps) X(order_steps) \
    X(budget_seed_scans) X(budget_notify_scans) X(budget_forced_scans) X(discarded_candidates) X(fallbacks)
#ifdef DP_PROFILE
struct app_event {
    uint64_t advances;
#define APP_DECLARE(field) uint64_t field;
    APP_EVENT_FIELDS(APP_DECLARE)
#undef APP_DECLARE
};
static struct app_event *event_counts;
#endif
static void app_begin(const char *kind, unsigned active, unsigned idle, unsigned events)
{
    printf("{\"kind\":\"%s\",\"active\":%u,\"idle\":%u,\"event_count\":%u", kind, active, idle, events);
    printf(",\"configuration\":{\"scheduler\":%d,\"destination\":%d,\"defer_blocks\":%d,"
           "\"stable_tail\":%d,\"channel_heads\":%d}", RZ_HEAP_SCHEDULER, RZ_HEAP_DESTINATION,
           RZ_HEAP_DEFER_BLOCKS, RZ_HEAP_STABLE_TAIL, RZ_HEAP_CHANNEL_HEADS);
    printf(",\"scan_budget\":%d", RZ_HEAP_SCAN_BUDGET);
#ifdef DP_PROFILE
    event_counts = calloc(events, sizeof(*event_counts));
    require(event_counts != NULL, "event counters");
#else
    samples = calloc(events, sizeof(*samples));
    require(samples != NULL, "event samples");
#endif
    snapshot("setup");
}
static void app_step(rz_channel_t channel, rz_box_t value)
{
#ifdef DP_PROFILE
    struct app_event *event = &event_counts[sample_count++];
    event->advances = dp.advances;
#define APP_BEFORE(field) event->field = rz_heap_stats.field;
    APP_EVENT_FIELDS(APP_BEFORE)
#undef APP_BEFORE
#else
    uint64_t start = now_ns();
#endif
    rz_step(channel, value);
#ifdef DP_PROFILE
    event->advances = dp.advances - event->advances;
#define APP_AFTER(field) event->field = rz_heap_stats.field - event->field;
    APP_EVENT_FIELDS(APP_AFTER)
#undef APP_AFTER
#else
    samples[sample_count++] = now_ns() - start;
#endif
}
static void app_end(void)
{
    require(rz_heap_size == 0, "application empty heap");
    rz_heap_init();
#ifdef DP_PROFILE
    dp_free(rz_global_output_signals);
    dp_free(rz_global_port_output_signals);
#else
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
#endif
    snapshot("teardown");
    uint64_t elapsed = 0;
#ifdef DP_PROFILE
    printf(",\"event_counts\":[");
    for (unsigned i = 0; i < sample_count; ++i) {
        struct app_event *event = &event_counts[i];
        printf("%s{\"advances\":%" PRIu64, i ? "," : "", event->advances);
#define APP_PRINT(field) printf(",\"" #field "\":%" PRIu64, event->field);
        APP_EVENT_FIELDS(APP_PRINT)
#undef APP_PRINT
        printf("}");
    }
    printf("]");
    free(event_counts);
#else
    printf(",\"event_ns\":[");
    for (unsigned i = 0; i < sample_count; i++) {
        printf("%s%" PRIu64, i ? "," : "", samples[i]);
        elapsed += samples[i];
    }
    printf("]");
    free(samples);
#endif
    printf(",\"digest\":\"%016" PRIx64 "\",\"step_ns\":%" PRIu64 "}\n", digest, elapsed);
}
static void check_values(rz_signal_t *sig, const int64_t *values, unsigned n, int factor, bool changed)
{
    check_update(sig, changed);
    rz_object_t *node = rz_unbox_ptr(sig->head);
    for (unsigned i = 0; i < n; i++) {
        require(rz_object_tag(node) == RZ_TAG_LIST_CONS, "history cons");
        int64_t x = rz_unbox_int(rz_object_get_field(node, 0));
        require(x == factor * values[i], "history value");
        mix((uint64_t)x);
        node = rz_unbox_ptr(rz_object_get_field(node, 1));
    }
    require(rz_object_tag(node) == RZ_TAG_LIST_NIL, "history length");
    mix(n);
}
struct panel { rz_box_t root; int64_t a, b, history[8]; unsigned n; };
struct group { rz_channel_t channel[3]; int selector; };
static int64_t selected_value(int selector, int64_t a, int64_t b)
{ return selector ? b * 11 - 4 : a * 7 + 3; }
static void dashboard(unsigned rows, unsigned groups, unsigned events)
{
    require(groups && rows >= groups, "groups and rows");
    rz_init_rizzo();
    struct panel *panels = calloc(rows, sizeof(*panels));
    struct group *buckets = calloc(groups, sizeof(*buckets));
    require(panels && buckets, "dashboard oracle");
    rz_channel_t global_channel = rz_channel_alloc(), miss = rz_channel_alloc();
    rz_box_t global = rz_call(rizz_sheet_global, 1, (rz_box_t[]){rz_make_channel(global_channel)});
    for (unsigned g = 0; g < groups; g++)
        for (unsigned c = 0; c < 3; c++) buckets[g].channel[c] = rz_channel_alloc();
    for (unsigned i = 0; i < rows; i++) {
        struct panel *p = &panels[i];
        struct group *g = &buckets[i % groups];
        p->a = i % 31; p->b = -(int64_t)(i % 17);
        p->history[0] = selected_value(0, p->a, p->b); p->n = 1;
        rz_refcount_inc_box(global);
        p->root = rz_call(rizz_dashboard_panel, 5, (rz_box_t[]){
            rz_make_channel(g->channel[0]), rz_make_channel(g->channel[1]), rz_make_channel(g->channel[2]),
            global, rz_make_int(i)});
    }
    app_begin("dashboard", rows, groups, events);
    int64_t global_value = 0;
    for (unsigned i = 0; i < events; i++) {
        unsigned g = (i * 13 + i / 8) % groups;
        unsigned kind = i % 8;
        unsigned input = kind == 0 || kind == 3 ? 0 : kind == 1 || kind == 5 ? 1 : 2;
        bool dense = kind == 4, absent = kind == 7;
        int64_t value = (int64_t)(i % 101) - 50;
        if (dense) global_value = value;
        else if (!absent && input == 2) value = buckets[g].selector = 1 - buckets[g].selector;
        app_step(dense ? global_channel : absent ? miss : buckets[g].channel[input], rz_make_int(value));
        check_int(signal(global), global_value, dense);
        for (unsigned row = 0; row < rows; row++) {
            struct panel *p = &panels[row];
            unsigned group = row % groups;
            bool local = !dense && !absent && group == g;
            int selector = buckets[group].selector;
            bool change = local && (input == 2 || input == (unsigned)selector);
            if (local && input == 0) p->a = value;
            if (local && input == 1) p->b = value;
            int64_t selected = selected_value(selector, p->a, p->b);
            if (change) {
                if (p->n < 8) p->n++;
                memmove(p->history + 1, p->history, (p->n - 1) * sizeof(*p->history));
                p->history[0] = selected;
            }
            check_int(output(p->root, 0, 6), p->a, local && input == 0);
            check_int(output(p->root, 1, 6), p->b, local && input == 1);
            check_int(output(p->root, 2, 6), selected, change);
            check_values(output(p->root, 3, 6), p->history, p->n, 1, change);
            check_values(output(p->root, 4, 6), p->history, p->n, 2, change);
            int64_t score = global_value;
            for (unsigned j = 0; j < p->n; j++) score += p->history[j];
            check_int(output(p->root, 5, 6), score, change || dense);
        }
        mix(rz_heap_size);
    }
    snapshot("events");
    for (unsigned i = 0; i < rows; i++) rz_refcount_dec_box(panels[i].root);
    rz_refcount_dec_box(global);
    free(panels); free(buckets);
    app_end();
}

struct todo_record { int complete, title, alive; };
static const char *titles[] = {"Review design", "Prepare report", "Update model", "Ship draft"};
static void todo_event(rz_channel_t channel, int op, int key, int complete, int title)
{
    const char *str = titles[title];
    rz_box_t text = rz_make_string_len(str, strlen(str));
    rz_box_t event = rz_call(rizz_todo_event, 4, (rz_box_t[]){
        rz_make_int(op), rz_make_int(key), rz_make_int(complete), text});
    rz_refcount_dec_box(text);
    app_step(channel, event);
}
static int64_t field_int(rz_object_t *obj, int index)
{ return rz_unbox_int(rz_object_get_field(obj, index)); }
static void check_todo(rz_signal_t *root, const struct todo_record *oracle, int next, int filter)
{
    rz_object_t *state = rz_unbox_ptr(root->head);
    int total = 0, remaining = 0;
    for (int id = 1; id < next; id++) if (oracle[id].alive) {
        total++; remaining += !oracle[id].complete;
    }
    require(field_int(state, 0) == next && field_int(state, 1) == filter, "todo state next/filter");
    require(field_int(state, 2) == remaining && field_int(state, 3) == total, "todo state totals");
    mix(next); mix(filter); mix(total); mix(remaining);
    rz_object_t *blocks = rz_unbox_ptr(rz_object_get_field(state, 5));
    int expected = next - 1;
    while (rz_object_tag(blocks) == RZ_TAG_LIST_CONS) {
        rz_object_t *block = rz_unbox_ptr(rz_object_get_field(blocks, 0));
        rz_object_t *rows = rz_unbox_ptr(rz_object_get_field(block, 1));
        int count = 0;
        while (rz_object_tag(rows) == RZ_TAG_LIST_CONS) {
            while (expected > 0 && !oracle[expected].alive) expected--;
            rz_object_t *row = rz_unbox_ptr(rz_object_get_field(rows, 0));
            require(expected > 0 && field_int(row, 0) == expected, "todo row order");
            require(field_int(row, 1) == oracle[expected].complete, "todo complete");
            const char *title = rz_string_data(rz_object_get_field(row, 2));
            require(!strcmp(title, titles[oracle[expected].title]), "todo title");
            mix(expected); mix(oracle[expected].complete); mix(oracle[expected].title);
            expected--; count++;
            rows = rz_unbox_ptr(rz_object_get_field(rows, 1));
        }
        require(rz_object_tag(rows) == RZ_TAG_LIST_NIL && field_int(block, 0) == count, "todo block");
        blocks = rz_unbox_ptr(rz_object_get_field(blocks, 1));
    }
    while (expected > 0 && !oracle[expected].alive) expected--;
    require(expected == 0 && rz_object_tag(blocks) == RZ_TAG_LIST_NIL, "todo complete snapshot");
}
static void todo(unsigned initial, unsigned ignored, unsigned events)
{
    (void)ignored;
    rz_init_rizzo();
    rz_channel_t channel = rz_channel_alloc();
    rz_box_t root = rz_call(rizz_todo_model, 1, (rz_box_t[]){rz_make_channel(channel)});
    struct todo_record *oracle = calloc(initial + events + 2, sizeof(*oracle));
    require(oracle != NULL, "todo oracle");
    int next = 1, filter = 0;
    // Populate the model before the measured region; no timed samples yet.
    for (unsigned i = 0; i < initial; i++) {
        int title = i % 4;
        rz_box_t text = rz_make_string_len(titles[title], strlen(titles[title]));
        rz_box_t event = rz_call(rizz_todo_event, 4, (rz_box_t[]){rz_make_int(1), rz_make_int(0), rz_make_int(0), text});
        rz_refcount_dec_box(text); rz_step(channel, event);
        oracle[next++] = (struct todo_record){0, title, 1};
    }
    check_todo(signal(root), oracle, next, filter);
    app_begin("todo", initial, 0, events);
    for (unsigned i = 0; i < events; i++) {
        int op = (int)(i % 6) + 1;
        if (op == 6) op = 3;
        int id = 1 + (i * 13u) % (next - 1), title = (i + 1) % 4;
        if (op == 1) oracle[next++] = (struct todo_record){0, title, 1};
        else if (op == 5) id = filter = (filter + 1) % 3;
        else if (oracle[id].alive) {
            if (op == 2) oracle[id].title = title;
            if (op == 3) oracle[id].complete = !oracle[id].complete;
            if (op == 4) oracle[id].alive = 0;
        }
        todo_event(channel, op, id, 0, title);
        check_todo(signal(root), oracle, next, filter);
        require(rz_signal_updated(signal(root)), "todo update flag");
        mix(rz_heap_size);
    }
    snapshot("events");
    rz_refcount_dec_box(root); free(oracle); app_end();
}

static void web_frp(unsigned unused1, unsigned unused2, unsigned events)
{
    (void)unused1; (void)unused2;
    rz_init_rizzo();
    rz_channel_t count_channel = rz_channel_alloc(), list_channel = rz_channel_alloc();
    rz_box_t total = rz_call(rizz_web_model, 1, (rz_box_t[]){rz_make_channel(count_channel)});
    rz_box_t list = rz_call(rizz_web_list_model, 1, (rz_box_t[]){rz_make_channel(list_channel)});
    int64_t *keys = calloc(events + 3, sizeof(*keys));
    require(keys != NULL, "web list oracle");
    keys[0] = 1; keys[1] = 2; keys[2] = 3;
    unsigned n = 3; int64_t next = 4, sum = 0;
    app_begin("web-frp", 1, 0, events);
    for (unsigned i = 0; i < events; i++) {
        bool count = i % 4 == 0;
        int64_t value = (int64_t)(i % 37) - 18;
        if (count) sum += value;
        else {
            value = 1 + (i / 4) % 4;
            if (value == 1) { memmove(keys + 1, keys, n * sizeof(*keys)); keys[0] = next++; n++; }
            if (value == 2) for (unsigned j = 0; j < n / 2; j++) {
                int64_t x = keys[j]; keys[j] = keys[n-1-j]; keys[n-1-j] = x;
            }
            if (value == 3 && n) { n--; memmove(keys, keys + 1, n * sizeof(*keys)); }
        }
        app_step(count ? count_channel : list_channel, rz_make_int(value));
        check_update(signal(total), count);
        rz_object_t *pair = rz_unbox_ptr(signal(total)->head);
        require(field_int(pair, 0) == sum && field_int(pair, 1) == 2 * sum, "FRP total");
        mix(sum);
        check_values(signal(list), keys, n, 1, !count);
        mix(rz_heap_size);
    }
    snapshot("events");
    rz_refcount_dec_box(total); rz_refcount_dec_box(list); free(keys); app_end();
}

int main(int argc, char **argv)
{
    require(argc == 5, "app driver arguments");
    unsigned active = atoi(argv[2]), idle = atoi(argv[3]), events = atoi(argv[4]);
    if (!strcmp(argv[1], "dashboard")) dashboard(active, idle, events);
    else if (!strcmp(argv[1], "todo")) todo(active, idle, events);
    else if (!strcmp(argv[1], "web-frp")) web_frp(active, idle, events);
    else return original_driver_main(argc, argv);
    return 0;
}

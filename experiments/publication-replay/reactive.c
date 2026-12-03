#define _POSIX_C_SOURCE 200809L
#include <time.h>
#include <assert.h>
#define main generated_main
#include "model.c"
#undef main

enum workload { MK, MAP, HEAVY, MIXED };
enum input { X, Y, OLD, NEW, SWITCH, IDLE };
enum output { SAMPLED, DIAMOND, SELECTED, WATCHED, SWITCHED, SWITCHED_BOTH, STATE, OUTPUT_COUNT };

struct model {
    rz_box_t root;
    int64_t expected[OUTPUT_COUNT];
    bool updated[OUTPUT_COUNT];
    bool switched, switched_both;
};
static uint64_t digest = UINT64_C(14695981039346656037);
static void mix(uint64_t value) { digest = (digest ^ value) * UINT64_C(1099511628211); }

static void require(bool ok, const char *label)
{
    if (!ok) { fprintf(stderr, "verification failed: %s\n", label); exit(1); }
}
static rz_signal_t *signal(rz_box_t box)
{
    require(box.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(box)) == RZ_SIGNAL, "signal type");
    return (rz_signal_t *)rz_unbox_ptr(box);
}
static rz_signal_t *output(rz_box_t root, unsigned index, unsigned n)
{
    for (unsigned i = 0; i < index; ++i) root = rz_object_get_field(rz_unbox_ptr(root), 1);
    if (index + 1 < n) root = rz_object_get_field(rz_unbox_ptr(root), 0);
    return signal(root);
}
static void check_update(rz_signal_t *sig, bool update)
{
    require(rz_signal_updated(sig) == update, "updated mask");
    mix(update);
}
static void check_int(rz_signal_t *sig, int64_t value, bool update)
{
    check_update(sig, update);
    require(sig->head.kind == RZ_BOX_INT && rz_unbox_int(sig->head) == value, "integer head");
    mix((uint64_t)value);
}
static void check_list(rz_signal_t *sig, int64_t start, int64_t factor, bool update)
{
    check_update(sig, update);
    rz_box_t list = sig->head;
    for (int64_t i = 0; i < 8; ++i) {
        require(list.kind == RZ_BOX_PTR, "list pointer");
        rz_object_t *node = rz_unbox_ptr(list);
        require(rz_object_tag(node) == RZ_TAG_LIST_CONS && node->header.num_fields == 2, "list cons");
        rz_box_t head = rz_object_get_field(node, 0);
        require(head.kind == RZ_BOX_INT && rz_unbox_int(head) == factor * (start + i), "list head");
        mix((uint64_t)rz_unbox_int(head));
        list = rz_object_get_field(node, 1);
    }
    require(list.kind == RZ_BOX_PTR && rz_object_tag(rz_unbox_ptr(list)) == RZ_TAG_LIST_NIL, "list nil");
}
static void update(struct model *m, enum output out, int64_t value)
{
    m->expected[out] = value;
    m->updated[out] = true;
}
/* Same independent semantic oracle as src/test/scheduler_native.c. */
static void expect_mixed(struct model *m, enum input input, int64_t value)
{
    switch (input) {
    case X:
        update(m, SAMPLED, 10000 * value + 100 + value);
        update(m, DIAMOND, 3 * value + 1);
        update(m, SELECTED, 3100 + 1001 * value);
        if (value != 0) update(m, WATCHED, 7);
        update(m, STATE, m->expected[STATE] + value);
        break;
    case Y: update(m, SELECTED, 2200 + value); break;
    case OLD:
        update(m, SELECTED, 1000 + value);
        if (!m->switched) update(m, SWITCHED, value);
        if (!m->switched_both) {
            m->switched_both = value > 0;
            update(m, SWITCHED_BOTH, m->switched_both ? 2000 + value : value);
        }
        break;
    case NEW:
        if (m->switched) update(m, SWITCHED, 1000 + value);
        if (m->switched_both) update(m, SWITCHED_BOTH, 2000 + value);
        break;
    case SWITCH:
        if (!m->switched) {
            m->switched = true;
            update(m, SWITCHED, 1000 + value);
        }
        break;
    default: break;
    }
}
static void check_model(struct model *m, enum workload kind)
{
    int64_t v = m->expected[0];
    bool updated = m->updated[0];
    switch (kind) {
    case MK: check_int(signal(m->root), v, updated); break;
    case MAP:
        check_int(output(m->root, 0, 2), v, updated);
        check_int(output(m->root, 1, 2), 3 * v + 1, updated);
        break;
    case HEAVY:
        check_int(output(m->root, 0, 4), v, updated);
        check_list(output(m->root, 1, 4), v, 1, updated);
        check_list(output(m->root, 2, 4), v, 2, updated);
        check_int(output(m->root, 3, 4), 16 * v + 56, updated);
        break;
    case MIXED:
        for (unsigned i = 0; i < OUTPUT_COUNT; ++i)
            check_int(output(m->root, i, OUTPUT_COUNT), m->expected[i], m->updated[i]);
        break;
    }
}
static uint64_t now_ns(void)
{
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}
static void snapshot(const char *name)
{
    printf(",\"%s\":{\"signals\":%zu", name, rz_heap_size);
#ifdef DP_PROFILE
    printf(",\"profile\":");
    dp_print();
#ifdef RZ_HEAP_STATS
    printf(",\"destination_attempts\":%" PRIu64 ",\"destination_hits\":%" PRIu64,
           rz_heap_stats.destination_attempts, rz_heap_stats.destination_hits);
    printf(",\"scheduler\":{\"block_moves\":%" PRIu64 ",\"block_splits\":%" PRIu64
           ",\"block_merges\":%" PRIu64 ",\"delta_nodes\":%" PRIu64 ",\"stable_tail_nodes\":%" PRIu64
           ",\"stable_tail_skips\":%" PRIu64 ",\"index_bytes\":%" PRIu64 "}",
           rz_heap_stats.block_moves, rz_heap_stats.block_splits, rz_heap_stats.block_merges,
           rz_heap_stats.delta_nodes, rz_heap_stats.stable_tail_nodes, rz_heap_stats.stable_tail_skips,
           rz_heap_stats.index_bytes);
#endif
#endif
    printf("}");
}
#ifndef DP_DRIVER_MAIN
#define DP_DRIVER_MAIN main
#endif
int DP_DRIVER_MAIN(int argc, char **argv)
{
    require(argc == 5, "usage: driver kind active idle events");
    enum workload kind;
    if (!strcmp(argv[1], "mk")) kind = MK;
    else if (!strcmp(argv[1], "map")) kind = MAP;
    else if (!strcmp(argv[1], "heavy")) kind = HEAVY;
    else if (!strcmp(argv[1], "mixed")) kind = MIXED;
    else return 2;
    unsigned active = atoi(argv[2]), idle = atoi(argv[3]), events = atoi(argv[4]), n = active + idle;
    require(active && events, "nonempty case");
    rz_init_rizzo();
    rz_channel_t channels[IDLE + 1];
    for (unsigned i = 0; i <= IDLE; ++i) channels[i] = rz_channel_alloc();
    rz_channel_t dormant = rz_channel_alloc();
    struct model *models = calloc(n, sizeof(*models));
    require(models != NULL, "models allocation");
    for (unsigned i = 0; i < n; ++i) {
        struct model *m = &models[i];
        rz_box_t args[IDLE];
        for (unsigned j = 0; j < IDLE; ++j) args[j] = rz_make_channel(channels[j]);
        if (kind == MIXED) {
            require(idle == 0, "mixed workload does not support idle models");
            m->root = rz_call(rizz_scheduler_model, IDLE, args);
            m->expected[SAMPLED] = 100;
            m->expected[DIAMOND] = 1;
        } else {
            args[0] = rz_make_channel(i < active ? channels[X] : dormant);
            rz_fun *f = kind == MK ? rizz_dp_mk : kind == MAP ? rizz_dp_map : rizz_dp_heavy;
            m->root = rz_call(f, 1, args);
        }
        check_model(m, kind);
    }
    printf("{\"kind\":\"%s\",\"active\":%u,\"idle\":%u,\"event_count\":%u", argv[1], active, idle, events);
    printf(",\"configuration\":{\"scheduler\":%d,\"destination\":%d,\"defer_blocks\":%d,"
           "\"stable_tail\":%d,\"channel_heads\":%d}", RZ_HEAP_SCHEDULER, RZ_HEAP_DESTINATION,
           RZ_HEAP_DEFER_BLOCKS, RZ_HEAP_STABLE_TAIL, RZ_HEAP_CHANNEL_HEADS);
    snapshot("setup");
    const struct { enum input input; int value; } sequence[] = {
        {IDLE,99},{NEW,9},{Y,20},{X,1},{X,1},{X,0},{Y,21},{IDLE,99},
        {OLD,-3},{SWITCH,4},{OLD,3},{NEW,5},{OLD,6},{SWITCH,22},{Y,23},{NEW,7},{IDLE,99}
    };
    uint64_t elapsed_ns = 0;
#if !defined(DP_PROFILE) && !defined(REPLAY_VERIFY_ONLY)
    uint64_t *event_ns = calloc(events, sizeof(*event_ns));
    require(event_ns != NULL, "timing samples");
#endif
    for (unsigned i = 0; i < events; ++i) {
        enum input input = (i % 8 == 7) ? IDLE : X;
        int64_t value = (int64_t)i % 43;
        if (kind == MIXED) {
            unsigned k = i % (sizeof(sequence) / sizeof(sequence[0]));
            input = sequence[k].input;
            value = sequence[k].value;
        }
        for (unsigned j = 0; j < n; ++j) {
            struct model *m = &models[j];
            memset(m->updated, 0, sizeof(m->updated));
            if (kind == MIXED) expect_mixed(m, input, value);
            else if (input == X && j < active) update(m, 0, value);
        }
        uint64_t start = 0;
#if !defined(DP_PROFILE) && !defined(REPLAY_VERIFY_ONLY)
        start = now_ns();
#endif
        rz_step(channels[input], rz_make_int(value));
#if !defined(DP_PROFILE) && !defined(REPLAY_VERIFY_ONLY)
        event_ns[i] = now_ns() - start;
        elapsed_ns += event_ns[i];
#endif
        (void)start;
        for (unsigned j = 0; j < n; ++j) check_model(&models[j], kind);
        mix(rz_heap_size);
    }
    snapshot("events");
    for (unsigned i = 0; i < n; ++i) rz_refcount_dec_box(models[i].root);
    require(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head, "empty heap");
    rz_heap_init();
    free(models);
#ifdef DP_PROFILE
    dp_free(rz_global_output_signals);
    dp_free(rz_global_port_output_signals);
#else
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
#endif
    snapshot("teardown");
#if !defined(DP_PROFILE) && !defined(REPLAY_VERIFY_ONLY)
    printf(",\"event_ns\":[");
    for (unsigned i = 0; i < events; ++i)
        printf("%s%" PRIu64, i ? "," : "", event_ns[i]);
    printf("]");
    free(event_ns);
#endif
    printf(",\"digest\":\"%016" PRIx64 "\"", digest);
#ifndef REPLAY_VERIFY_ONLY
    printf(",\"step_ns\":%" PRIu64, elapsed_ns);
#endif
    printf("}\n");
    return 0;
}

#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

#include "rizzo.h"

#ifdef RZ_BENCH_COMPILED_MODEL
#define main stable_generated_main
#include "stable_model.c"
#undef main
#endif

#include <assert.h>
#include <errno.h>
#include <time.h>

enum workload_kind { FIXED, CLUSTERED, SCATTERED, DENSE, MIXED, REWIRE, GAP, GROW_SHRINK,
                     FEW_CHANNELS, MANY_CHANNELS, STABLE, STABLE_SCATTERED };
static const char *const workload_names[] = {
    "fixed", "clustered", "scattered", "dense", "mixed", "rewire", "gap", "grow-shrink",
    "few-channels", "many-channels", "stable", "stable-scattered",
};

struct event {
    rz_channel_t channel;
    int64_t value;
};

struct workload {
    enum workload_kind kind;
    size_t idle_count, active_count, batch;
    rz_channel_t primary, secondary, dormant, absent;
    rz_box_t *idle, *active, *survivors;
    size_t survivor_first, survivor_end, survivor_capacity;
};

static struct workload work;

static bool is_churn(void)
{
    return work.kind == GAP || work.kind == GROW_SHRINK;
}

static bool is_channel_case(void)
{
    return work.kind == FEW_CHANNELS || work.kind == MANY_CHANNELS;
}

static bool is_stable_case(void)
{
    return work.kind == STABLE || work.kind == STABLE_SCATTERED;
}

static rz_signal_t *signal(rz_box_t box)
{
    return (rz_signal_t *)rz_unbox_ptr(box);
}

#ifdef RZ_HEAP_STATS
static struct observation {
    size_t id;
    int64_t head;
} *trace;
static size_t trace_size, trace_capacity;
static uint64_t digest = UINT64_C(0xcbf29ce484222325);
static uint64_t outputs;

static void observe(size_t id, int64_t head)
{
    assert(trace_size < trace_capacity);
    trace[trace_size++] = (struct observation){id, head};
}

static void digest_word(uint64_t word)
{
    for (unsigned byte = 0; byte < 8; ++byte) {
        digest ^= word & 0xff;
        digest *= UINT64_C(0x100000001b3);
        word >>= 8;
    }
}
#else
#define observe(id, head) ((void)0)
#endif

static rz_box_t output_step(size_t argc, rz_box_t *args);

static rz_box_t make_output(size_t id, int64_t head, rz_box_t clock)
{
    rz_box_t fn = rz_lift_c_fun(output_step, 3, (rz_box_t[]){rz_make_int(id)}, 1);
    rz_box_t delayed = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, fn));
    rz_box_t tail = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delayed, clock));
    return rz_make_ptr_sig(rz_signal_ctor(rz_make_int(head), tail));
}

static rz_box_t wait_output(size_t id, int64_t head, rz_channel_t channel)
{
    return make_output(id, head, rz_builtin_make_wait_later(channel));
}

static rz_box_t follow_output(size_t id, int64_t head, rz_box_t source)
{
    rz_refcount_inc_box(source);
    return make_output(id, head, rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, source)));
}

static int64_t initial_survivor_head(size_t id)
{
    return -2 - (int64_t)id;
}

/* The continuation creates real signal objects before the current cursor. */
static void churn(int64_t change)
{
    if (change > 0) {
        assert((size_t)change <= work.survivor_capacity - work.survivor_end);
        size_t end = work.survivor_end + (size_t)change;
        while (work.survivor_end < end) {
            size_t index = work.survivor_end++;
            size_t id = work.active_count + index;
            work.survivors[index] = wait_output(id, initial_survivor_head(id), work.secondary);
        }
    } else {
        assert((size_t)-change <= work.survivor_end - work.survivor_first);
        size_t end = work.survivor_first + (size_t)-change;
        while (work.survivor_first < end)
            rz_refcount_dec_box(work.survivors[work.survivor_first++]);
    }
}

static rz_box_t output_step(size_t argc, rz_box_t *args)
{
    (void)argc;
    size_t id = (size_t)rz_unbox_int(args[0]);
    if (args[2].kind == RZ_BOX_PTR) {
        int64_t head = rz_unbox_int(signal(args[2])->head);
        observe(id, head);
        rz_box_t next = follow_output(id, head, args[2]);
        rz_refcount_dec_box(args[2]);
        return next;
    }

    int64_t head = rz_unbox_int(args[2]);
    observe(id, head);
    if (id >= work.active_count)
        return wait_output(id, head, work.secondary);
    if (is_churn() && id == 0)
        churn(head);
    rz_channel_t next = work.primary;
    if (work.kind == REWIRE && head % 2 != 0)
        next = work.secondary;
    return wait_output(id, head, next);
}

static void *allocate(size_t count, size_t item_size)
{
    void *array = calloc(count == 0 ? 1 : count, item_size);
    if (array == NULL) {
        perror("calloc");
        exit(EXIT_FAILURE);
    }
    return array;
}

static void insert_idle_until(size_t *next_idle, size_t limit)
{
    while (*next_idle < limit) {
        rz_channel_t channel = work.dormant;
        if (work.kind == MANY_CHANNELS && *next_idle != 0)
            channel = rz_channel_alloc();
        work.idle[*next_idle] = rz_builtin_make_channel_signal(channel, rz_make_int(-1));
        ++*next_idle;
    }
}

static void setup(void)
{
    rz_init_rizzo();
    work.primary = rz_channel_alloc();
    work.secondary = rz_channel_alloc();
    work.dormant = rz_channel_alloc();
    /* Channel 200931 is absent and hashes to the same slot as channel 4
       (dormant) in the baseline's 65536-slot table for 32768 edges. */
    work.absent = is_stable_case() ? work.secondary : 200931;
    work.idle = allocate(work.idle_count, sizeof(*work.idle));
    work.active = allocate(work.active_count, sizeof(*work.active));
    work.survivors = allocate(work.survivor_capacity, sizeof(*work.survivors));

    size_t next_idle = 0;
    for (size_t i = 0; i < work.active_count; ++i) {
        size_t idle_before = work.idle_count / 2;
        if (work.kind == SCATTERED || work.kind == MIXED || work.kind == STABLE_SCATTERED)
            idle_before = work.idle_count * (i + 1) / (work.active_count + 1);
        insert_idle_until(&next_idle, idle_before);
#ifdef RZ_BENCH_COMPILED_MODEL
        if (is_stable_case()) {
            rz_box_t channel = rz_make_channel(work.primary);
            work.active[i] = rz_call(rizz_stable_model, 1, &channel);
#ifdef RZ_HEAP_STATS
            assert(work.active[i].kind == RZ_BOX_PTR);
            assert(rz_object_get_type(rz_unbox_ptr(work.active[i])) == RZ_SIGNAL);
            rz_signal_t *node = signal(work.active[i]);
            assert(node->head.kind == RZ_BOX_INT && rz_unbox_int(node->head) == 0);
            assert(!rz_signal_updated(node));
#endif
            continue;
        }
#endif
        if ((work.kind == FIXED && i != 0) || (work.kind == MIXED && i % 2 != 0))
            work.active[i] = follow_output(i, -1, work.active[i - 1]);
        else
            work.active[i] = wait_output(i, -1, work.primary);
    }
    insert_idle_until(&next_idle, work.idle_count);
#if defined(RZ_HEAP_STATS) && RZ_HEAP_SCHEDULER != 0
    if (is_channel_case()) {
        assert(rz_heap_stats.live_edges == work.idle_count + work.active_count);
#if defined(RZ_BENCH_CHANNEL_HEAD_STATS) && RZ_HEAP_CHANNEL_HEADS
        assert(rz_heap_stats.live_wait_heads == (work.kind == FEW_CHANNELS ? 2 : work.idle_count + 1));
#endif
    }
#endif
}

static struct event next_event(size_t number)
{
    int64_t value = (int64_t)number + 1;
    int64_t batch = (int64_t)work.batch;
    switch (work.kind) {
    case REWIRE:
        return (struct event){number % 2 == 0 ? work.primary : work.secondary, value};
    case FEW_CHANNELS:
    case MANY_CHANNELS:
        return (struct event){number % 2 == 0 ? work.primary : work.absent, value};
    case STABLE:
    case STABLE_SCATTERED:
        return (struct event){number % 8 == 7 ? work.absent : work.primary, value};
    case GAP:
        if (number % 24 == 23)
            return (struct event){work.secondary, value};
        if (number % 8 == 7)
            return (struct event){work.primary, -(batch / 2)};
        return (struct event){work.primary, batch};
    case GROW_SHRINK: {
        size_t position = number % 14;
        if (position == 8 || position == 13)
            return (struct event){work.secondary, value};
        return (struct event){work.primary, position < 8 ? batch : -2 * batch};
    }
    default:
        return (struct event){work.primary, value};
    }
}

#ifdef RZ_HEAP_STATS
static void check_output(size_t event_number, size_t id, int64_t head, rz_box_t box, bool updated)
{
    const rz_signal_t *node = signal(box);
    if (node->head.kind != RZ_BOX_INT || rz_unbox_int(node->head) != head ||
        rz_signal_updated(node) != updated) {
        fprintf(stderr, "Event %zu: signal %zu has head %" PRId64 " and updated %d,"
                " expected head %" PRId64 " and updated %d\n",
                event_number, id, rz_unbox_int(node->head), rz_signal_updated(node), head, updated);
        exit(EXIT_FAILURE);
    }
}

static void check_trace(size_t number, struct event event, size_t first_before, size_t end_before)
{
    if (is_stable_case()) {
        bool hit = event.channel == work.primary;
        int64_t head = hit ? event.value : event.value - 1;
        digest_word(number);
        digest_word((uint64_t)event.channel);
        digest_word((uint64_t)event.value);
        for (size_t i = 0; i < work.active_count; ++i) {
            rz_signal_t *node = signal(work.active[i]);
            check_output(number, i, head, work.active[i], hit);
            digest_word(i);
            digest_word((uint64_t)rz_unbox_int(node->head));
            digest_word(rz_signal_updated(node));
            outputs += rz_signal_updated(node);
        }
        assert(rz_heap_size == work.idle_count + work.active_count);
        return;
    }

    bool probe = is_churn() && event.channel == work.secondary;
    bool miss = is_channel_case() && event.channel == work.absent;
    size_t first = first_before;
    size_t end = end_before;
    if (is_churn() && !probe) {
        if (event.value > 0)
            end += (size_t)event.value;
        else
            first += (size_t)-event.value;
    }
    assert(work.survivor_first == first && work.survivor_end == end);
    size_t count = miss ? 0 : probe ? end - first : work.active_count;
    if (trace_size != count) {
        fprintf(stderr, "Event %zu: observed %zu updates, expected %zu\n", number, trace_size, count);
        exit(EXIT_FAILURE);
    }

    digest_word(number);
    digest_word((uint64_t)event.channel);
    digest_word((uint64_t)event.value);
    digest_word(count);
    for (size_t i = 0; i < count; ++i) {
        size_t index = first + i;
        size_t id = probe ? work.active_count + index : i;
        rz_box_t box = probe ? work.survivors[index] : work.active[i];
        if (trace[i].id != id || trace[i].head != event.value) {
            fprintf(stderr, "Event %zu, update %zu: observed signal %zu and value %" PRId64
                    ", expected signal %zu and value %" PRId64 "\n",
                    number, i, trace[i].id, trace[i].head, id, event.value);
            exit(EXIT_FAILURE);
        }
        check_output(number, trace[i].id, trace[i].head, box, true);
        digest_word(trace[i].id);
        digest_word((uint64_t)trace[i].head);
    }
    outputs += count;
    trace_size = 0;

    if (is_churn() && !probe && event.value > 0) {
        for (size_t i = end_before; i < end; ++i) {
            size_t id = work.active_count + i;
            check_output(number, id, initial_survivor_head(id), work.survivors[i], false);
        }
    }
    if (is_churn() && probe) {
        for (size_t i = 0; i < work.active_count; ++i) {
            assert(!rz_signal_updated(signal(work.active[i])));
        }
    }
    if (miss) {
        for (size_t i = 0; i < work.active_count; ++i)
            check_output(number, i, event.value - 1, work.active[i], false);
    }
    assert(rz_heap_size == work.idle_count + work.active_count + work.survivor_end - work.survivor_first);
}

static void print_stats(const char *phase)
{
    printf(",\"%s\":{", phase);
#define STAT(field) printf("\"" #field "\":%" PRIu64 ",", (uint64_t)rz_heap_stats.field)
    STAT(edge_links);
    STAT(edge_unlinks);
    STAT(enqueues);
    STAT(fallbacks);
    STAT(relabels);
#ifdef RZ_BENCH_RELABEL_VISITS
    STAT(relabel_visits);
#endif
#ifdef RZ_BENCH_EXTENDED_STATS
    STAT(epoch_reset_visits);
    STAT(index_clear_visits);
    STAT(queue_moves);
    STAT(wait_rehashes);
    STAT(wait_rehash_slots);
    STAT(wait_rehash_edges);
#endif
#ifdef RZ_BENCH_CHANNEL_HEAD_STATS
    STAT(live_wait_heads);
    STAT(wait_bucket_bytes);
    STAT(wait_head_bytes);
    STAT(wait_head_visits);
    STAT(wait_head_links);
    STAT(wait_head_unlinks);
    STAT(wait_rehash_heads);
#endif
#ifdef RZ_BENCH_STABLE_TAIL_STATS
#ifdef RZ_BENCH_DESTINATION_STATS
    STAT(destination_attempts);
    STAT(destination_hits);
#endif
    STAT(stable_tail_checks);
    STAT(stable_tail_skips);
    STAT(stable_tail_nodes);
#endif
    STAT(live_edges);
    STAT(index_bytes);
    STAT(scan_visits);
    STAT(candidate_visits);
    STAT(wait_edge_visits);
    STAT(dependent_edge_visits);
    STAT(enqueue_attempts);
    STAT(index_live_bytes);
    STAT(index_reserved_bytes);
    STAT(index_peak_bytes);
    STAT(index_peak_live_bytes);
    STAT(index_peak_reserved_bytes);
    STAT(delta_attempts);
    STAT(delta_refreshes);
    STAT(delta_nodes);
    STAT(delta_stable_hits);
    STAT(delta_spills);
    STAT(delta_mask_updates);
    STAT(delta_trigger_adds);
    STAT(delta_trigger_removes);
    STAT(delta_refresh_edge_links);
    STAT(delta_refresh_edge_unlinks);
    STAT(delta_refresh_trigger_adds);
    STAT(delta_refresh_trigger_removes);
    STAT(delta_scratch_bytes);
    STAT(delta_scratch_peak_bytes);
#if RZ_HEAP_SCHEDULER == 4
    STAT(block_visits);
    STAT(order_steps);
    STAT(tree_steps);
    STAT(block_splits);
    STAT(block_merges);
    STAT(block_redistributions);
    STAT(block_moves);
    STAT(block_activations);
    STAT(block_count);
    STAT(block_bytes);
    STAT(block_peak_bytes);
#endif
#undef STAT
    printf("\"signals\":%zu}", rz_heap_size);
}
#endif

static uint64_t now_ns(void)
{
    struct timespec time;
#ifdef RZ_BENCH_CPU_CLOCK
    const clockid_t clock = CLOCK_THREAD_CPUTIME_ID;
#else
    const clockid_t clock = CLOCK_MONOTONIC;
#endif
    if (clock_gettime(clock, &time) != 0) {
        perror("clock_gettime");
        exit(EXIT_FAILURE);
    }
    return (uint64_t)time.tv_sec * UINT64_C(1000000000) + (uint64_t)time.tv_nsec;
}

static void step(size_t number, uint64_t *elapsed)
{
    struct event event = next_event(number);
#ifdef RZ_HEAP_STATS
    (void)elapsed;
    size_t first_before = work.survivor_first;
    size_t end_before = work.survivor_end;
#else
    uint64_t start = elapsed == NULL ? 0 : now_ns();
#endif
    rz_step(event.channel, rz_make_int(event.value));
#ifdef RZ_HEAP_STATS
    check_trace(number, event, first_before, end_before);
#else
    if (elapsed != NULL)
        *elapsed = now_ns() - start;
#endif
}

#ifndef RZ_HEAP_STATS
static const char *event_kind(size_t number)
{
    struct event event = next_event(number);
    if (is_channel_case() || is_stable_case())
        return event.channel == work.absent ? "miss" : "hit";
    if (event.channel == work.secondary)
        return "probe";
    return event.value > 0 ? "grow" : "remove";
}
#endif

static void teardown(void)
{
    for (size_t i = work.survivor_end; i > work.survivor_first; --i)
        rz_refcount_dec_box(work.survivors[i - 1]);
    for (size_t i = work.active_count; i > 0; --i)
        rz_refcount_dec_box(work.active[i - 1]);
    for (size_t i = work.idle_count; i > 0; --i) {
        rz_box_t box = work.idle[i - 1];
        assert(signal(box)->head.kind == RZ_BOX_INT && rz_unbox_int(signal(box)->head) == -1);
        assert(!rz_signal_updated(signal(box)));
        rz_refcount_dec_box(box);
    }
    assert(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
#ifdef RZ_HEAP_STATS
    assert(rz_heap_stats.live_edges == 0);
#ifdef RZ_BENCH_CHANNEL_HEAD_STATS
    assert(rz_heap_stats.live_wait_heads == 0 && rz_heap_stats.wait_head_bytes == 0);
#endif
#endif
    free(work.survivors);
    free(work.active);
    free(work.idle);
    rz_free(rz_global_output_signals);
    rz_free(rz_global_port_output_signals);
}

static size_t parse_size(const char *text)
{
    char *end;
    errno = 0;
    unsigned long long value = strtoull(text, &end, 10);
    /* Keep derived products in range and reject accidental oversized runs. */
    if (*text < '0' || *text > '9' || *end != '\0' || errno || value > 10000000) {
        fprintf(stderr, "Invalid benchmark size: %s\n", text);
        exit(EXIT_FAILURE);
    }
    return (size_t)value;
}

int main(int argc, char **argv)
{
    size_t kind_count = sizeof(workload_names) / sizeof(*workload_names);
    size_t kind = 0;
    if (argc == 7) {
        while (kind < kind_count && strcmp(argv[1], workload_names[kind]) != 0)
            ++kind;
    }
    if (argc != 7 || kind == kind_count) {
        fprintf(stderr, "Usage: %s KIND IDLE ACTIVE BATCH WARMUP EVENTS\n", argv[0]);
        return EXIT_FAILURE;
    }

    work.kind = (enum workload_kind)kind;
#ifndef RZ_BENCH_COMPILED_MODEL
    if (is_stable_case()) {
        fputs("Stable workloads require the compiled Rizzo model\n", stderr);
        return EXIT_FAILURE;
    }
#endif
    work.idle_count = parse_size(argv[2]);
    work.active_count = parse_size(argv[3]);
    work.batch = parse_size(argv[4]);
    size_t warmup = parse_size(argv[5]);
    size_t events = parse_size(argv[6]);
    if (work.active_count == 0 || events == 0 ||
        (is_channel_case() && (work.idle_count != 32760 || work.active_count != 8)) ||
        (is_churn() && (work.active_count != 2 || work.batch < 2 || warmup != 0 ||
                       work.batch > 10000000 / events)) ||
        ((work.kind == SCATTERED || work.kind == MIXED || work.kind == STABLE_SCATTERED) &&
         work.idle_count > SIZE_MAX / work.active_count)) {
        fputs("Invalid active, batch, warm-up, or event count\n", stderr);
        return EXIT_FAILURE;
    }
    if (is_churn())
        work.survivor_capacity = events * work.batch;

#ifdef RZ_HEAP_STATS
    trace_capacity = work.active_count + work.survivor_capacity;
    trace = allocate(trace_capacity, sizeof(*trace));
    uint64_t *event_ns = NULL;
#else
    uint64_t *event_ns = allocate(events, sizeof(*event_ns));
    uint64_t start = now_ns();
#endif
    setup();
#ifdef RZ_HEAP_STATS
    fputs("{\"counted\":true", stdout);
    print_stats("after_setup");
#else
    uint64_t setup_ns = now_ns() - start;
#endif

    for (size_t i = 0; i < warmup; ++i)
        step(i, NULL);
#ifdef RZ_HEAP_STATS
    print_stats("after_warmup");
#endif

    size_t peak_signals = rz_heap_size;
    for (size_t i = 0; i < events; ++i) {
        step(warmup + i, event_ns == NULL ? NULL : &event_ns[i]);
        if (rz_heap_size > peak_signals)
            peak_signals = rz_heap_size;
    }
#ifdef RZ_HEAP_STATS
    print_stats("after_events");
    printf(",\"digest\":\"%016" PRIx64 "\",\"outputs\":%" PRIu64, digest, outputs);
    free(trace);
#else
    printf("{\"counted\":false,\"setup_ns\":%" PRIu64 ",\"event_ns\":[", setup_ns);
    for (size_t i = 0; i < events; ++i)
        printf("%s%" PRIu64, i == 0 ? "" : ",", event_ns[i]);
    putchar(']');
    if (is_churn() || is_channel_case() || is_stable_case()) {
        fputs(",\"event_kinds\":[", stdout);
        for (size_t i = 0; i < events; ++i)
            printf("%s\"%s\"", i == 0 ? "" : ",", event_kind(warmup + i));
        putchar(']');
    }
    free(event_ns);
#endif
    printf(",\"peak_signals_after_event\":%zu", peak_signals);
#ifndef RZ_HEAP_STATS
    start = now_ns();
#endif
    teardown();
#ifdef RZ_HEAP_STATS
    print_stats("after_teardown");
#else
    printf(",\"teardown_ns\":%" PRIu64, now_ns() - start);
#endif
    /* Reset the retained index capacity after taking the teardown snapshot. */
    rz_heap_init();
    puts("}");
    return EXIT_SUCCESS;
}

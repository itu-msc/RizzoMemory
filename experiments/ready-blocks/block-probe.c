#include <assert.h>
#include "allocation.h"

static unsigned block_allocations_until_failure;
static unsigned injected_failures;

static void *probe_alloc(size_t size, const char *file)
{
    if (strstr(file, "heap_blocks.h") && block_allocations_until_failure != 0
        && --block_allocations_until_failure == 0) {
        ++injected_failures;
        return NULL;
    }
    return malloc(size);
}

static void record_visit(void);

#undef rz_malloc
#define rz_malloc(size) probe_alloc(size, __FILE__)
#define RZ_HEAP_STATS 1
#define RZ_HEAP_VISIT() record_visit()
#include "rizzo.h"

enum { CAPACITY = 160, ACTIVE_CHANNEL = 1 };
enum mutation { NO_MUTATION, SPLIT_AND_RETIRE, FAIL_SPLIT, FAIL_LATE_SPLIT, SURVIVOR_SOURCE };

struct entry {
    rz_signal_t *signal;
    int64_t head;
    unsigned visits;
};

static struct entry entries[CAPACITY];
static int ticks[CAPACITY];
static size_t tick_count;
static enum mutation mutation;
static uint64_t event_number;
static uint64_t digest = UINT64_C(0xcbf29ce484222325);

static void record_visit(void)
{
    for (size_t id = 0; id < CAPACITY; ++id) {
        if (entries[id].signal == rz_heap_cursor) {
            ++entries[id].visits;
            return;
        }
    }
    assert(!"visited a transient or unregistered signal");
}

static rz_box_t make_signal(rz_box_t head, rz_box_t tail)
{
    return rz_make_ptr_sig(rz_signal_ctor(head, tail));
}

static rz_box_t apply_later(rz_fun *fn, int id, rz_channel_t channel, rz_box_t later)
{
    rz_box_t captures[] = { rz_make_int(id), rz_make_channel(channel) };
    rz_box_t closure = rz_lift_c_fun(fn, 4, captures, 2);
    rz_box_t delay = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, closure));
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delay, later));
}

static rz_box_t tick(size_t argc, rz_box_t *args);

static rz_box_t wait_tail(int id, rz_channel_t channel)
{
    return apply_later(tick, id, channel, rz_builtin_make_wait_later(channel));
}

static void register_signal(int id, rz_object_t *object, int64_t head)
{
    assert(id >= 0 && id < CAPACITY && entries[id].signal == NULL);
    entries[id] = (struct entry){ .signal = (rz_signal_t *)object, .head = head };
}

static void add_waiter(int id, rz_channel_t channel)
{
    int64_t head = -1000 - id;
    rz_object_t *object = rz_signal_ctor(rz_make_int(head), wait_tail(id, channel));
    register_signal(id, object, head);
}

static void retire(int id)
{
    assert(entries[id].signal != NULL);
    rz_refcount_dec((rz_object_t *)entries[id].signal);
    entries[id] = (struct entry){0};
}

static void recycle(int old_id, int new_id)
{
    rz_object_t *original = (rz_object_t *)entries[old_id].signal;
    assert(original != NULL);
    rz_object_t *detached = rz_reset_object(original);
    assert(detached == original);
    entries[old_id] = (struct entry){0};
    int64_t head = -1000 - new_id;
    rz_object_t *reused = rz_reuse_signal(detached, rz_make_int(head),
                                          wait_tail(new_id, ACTIVE_CHANNEL));
    assert(reused == original);
    register_signal(new_id, reused, head);
}

static void add_follower(int id, int source_id);

static void record_tick(int id)
{
    assert(tick_count < CAPACITY);
    ticks[tick_count++] = id;
}

static rz_box_t tick(size_t argc, rz_box_t *args)
{
    assert(argc == 4);
    int id = (int)rz_unbox_int(args[0]);
    rz_channel_t channel = rz_unbox_int(args[1]);
    record_tick(id);

    switch (mutation) {
    case SPLIT_AND_RETIRE: {
        mutation = NO_MUTATION;
#if RZ_HEAP_SCHEDULER == 4
        rz_signal_t *pending = entries[17].signal;
        rz_heap_block_t *original_block = pending->block;
#endif
        /* Grow the active gap, then remove a range whose waits were seeded. */
        for (int fresh = 96; fresh < 144; ++fresh)
            add_waiter(fresh, ACTIVE_CHANNEL);
#if RZ_HEAP_SCHEDULER == 4
#if RZ_HEAP_DEFER_BLOCKS
        assert(pending->block == original_block && pending->block_slot != 0);
        for (int fresh = 96; fresh < 144; ++fresh) {
            assert(entries[fresh].signal->block == NULL);
            assert(entries[fresh].signal->queue_pos == RZ_HEAP_UNINDEXED);
        }
#else
        assert(pending->block != original_block && pending->block_slot != 0);
#endif
        assert((pending->block->ready & (UINT32_C(1) << (pending->block_slot - 1))) != 0);
#endif
        recycle(17, 144);
        for (int retired = 74; retired >= 16; --retired)
            if (retired != 17)
                retire(retired);
        break;
    }
    case FAIL_SPLIT:
        mutation = NO_MUTATION;
#if RZ_HEAP_SCHEDULER == 4
        block_allocations_until_failure = 1;
#endif
        add_waiter(32, ACTIVE_CHANNEL);
        break;
    case FAIL_LATE_SPLIT:
        mutation = NO_MUTATION;
#if RZ_HEAP_SCHEDULER == 4
        block_allocations_until_failure = 2;
#endif
        for (int fresh = 32; fresh < 112; ++fresh)
            add_waiter(fresh, ACTIVE_CHANNEL);
        break;
    case SURVIVOR_SOURCE:
        mutation = NO_MUTATION;
        add_waiter(96, ACTIVE_CHANNEL);
        add_follower(97, 96);
        break;
    case NO_MUTATION:
        break;
    }

    return make_signal(args[3], wait_tail(id, channel));
}

static rz_box_t tick_dependency(size_t argc, rz_box_t *args)
{
    assert(argc == 4);
    record_tick((int)rz_unbox_int(args[0]));
    rz_box_t head = ((rz_signal_t *)rz_unbox_ptr(args[3]))->head;
    rz_refcount_inc_box(head);
    rz_refcount_dec_box(args[3]);
    return make_signal(head, RZ_NEVER);
}

static void add_follower(int id, int source_id)
{
    rz_box_t source = rz_make_ptr_sig((rz_object_t *)entries[source_id].signal);
    rz_refcount_inc_box(source);
    rz_box_t later = rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_TAIL, 1, source));
    int64_t head = -1000 - id;
    rz_object_t *object = rz_signal_ctor(rz_make_int(head),
                                         apply_later(tick_dependency, id, 0, later));
    register_signal(id, object, head);
}

#if RZ_HEAP_SCHEDULER == 4
static void check_block_order(void)
{
    rz_signal_t *node = rz_heap_head.next;
    rz_heap_block_t *block = rz_heap_block_root;
    if (block != NULL)
        while (block->left != NULL)
            block = block->left;
    if (rz_heap_index_available)
        for (; block != NULL; block = block->next) {
            assert(block->count > 0 && block->ready == 0);
            for (unsigned slot = 0; slot < block->count; ++slot) {
                assert(node != &rz_heap_tail && block->signals[slot] == node);
                assert(node->block == block && node->block_slot == slot + 1);
                assert(node->queue_pos == 0);
                node = node->next;
            }
        }
    else {
        assert(block == NULL);
        for (; node != &rz_heap_tail; node = node->next) {
            assert(node->block == NULL && node->block_slot == 0);
            // If the index failed during a callback, earlier deferred owners
            // can keep the marker until deletion. No index is consulted.
        }
    }
    assert(node == &rz_heap_tail);
}
#endif

static void run_event(const char *scenario, rz_channel_t channel, int64_t value,
                      const int *expected, size_t count, bool candidates_only)
{
    ++event_number;
    tick_count = 0;
    for (size_t id = 0; id < CAPACITY; ++id)
        entries[id].visits = 0;

    rz_step(channel, rz_make_int(value));

    if (tick_count != count || memcmp(ticks, expected, count * sizeof(*expected)) != 0) {
        fprintf(stderr, "%s event %" PRIu64 " expected", scenario, event_number);
        for (size_t i = 0; i < count; ++i)
            fprintf(stderr, " %d", expected[i]);
        fprintf(stderr, ", got");
        for (size_t i = 0; i < tick_count; ++i)
            fprintf(stderr, " %d", ticks[i]);
        fputc('\n', stderr);
        exit(EXIT_FAILURE);
    }

    bool updated[CAPACITY] = {false};
    for (size_t i = 0; i < count; ++i) {
        int id = expected[i];
        assert(!updated[id] && entries[id].signal != NULL);
        updated[id] = true;
        entries[id].head = value;
        digest = (digest ^ (uint64_t)ticks[i]) * UINT64_C(0x100000001b3);
    }
    digest = (digest ^ tick_count) * UINT64_C(0x100000001b3);

    for (size_t id = 0; id < CAPACITY; ++id) {
        struct entry *entry = &entries[id];
        if (entry->signal == NULL)
            continue;
        bool valid = entry->signal->head.kind == RZ_BOX_INT
            && rz_unbox_int(entry->signal->head) == entry->head
            && rz_signal_updated(entry->signal) == updated[id]
            && entry->visits <= 1;
#if RZ_HEAP_SCHEDULER == 4
        if (candidates_only)
            valid = valid && entry->visits == (unsigned)updated[id];
#else
        (void)candidates_only;
#endif
        if (!valid) {
            fprintf(stderr, "%s event %" PRIu64 " invalid state of signal %zu, visits=%u\n",
                    scenario, event_number, id, entry->visits);
            exit(EXIT_FAILURE);
        }
    }
    assert(rz_heap_cursor == &rz_heap_tail && !rz_heap_updating);
#if RZ_HEAP_SCHEDULER == 4
    check_block_order();
#endif
}

static void reset(void)
{
    for (int id = CAPACITY - 1; id >= 0; --id)
        if (entries[id].signal != NULL)
            retire(id);
    assert(rz_heap_size == 0 && rz_heap_stats.live_edges == 0);
    assert(rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
    rz_heap_init();
}

static void test_new_ready_bit(void)
{
    /* A and C wait on the input. A publishes B between the two ready slots. */
    add_waiter(0, ACTIVE_CHANNEL);
    add_follower(1, 0);
    add_waiter(2, ACTIVE_CHANNEL);
#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_stats.block_count == 1);
#endif
    run_event("A publishes B before C", ACTIVE_CHANNEL, 11, (int[]){0, 1, 2}, 3, true);
    run_event("B has stopped", ACTIVE_CHANNEL, 12, (int[]){0, 2}, 2, true);
    reset();
}

static void test_mutation_with_pending_signals(void)
{
    add_waiter(0, ACTIVE_CHANNEL);
    add_follower(1, 0);
    for (int id = 2; id < 96; ++id)
        add_waiter(id, ACTIVE_CHANNEL);

    int expected[CAPACITY];
    size_t count = 0;
    for (int id = 0; id < 96; ++id)
        if (id < 16 || id > 74)
            expected[count++] = id;

#if RZ_HEAP_SCHEDULER == 4
    uint64_t splits = rz_heap_stats.block_splits;
#if !RZ_HEAP_DEFER_BLOCKS
    uint64_t merges = rz_heap_stats.block_merges;
    uint64_t redistributions = rz_heap_stats.block_redistributions;
#endif
#endif
    mutation = SPLIT_AND_RETIRE;
    run_event("split, retire, and reuse pending nodes", ACTIVE_CHANNEL, 20, expected, count, true);
#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_stats.block_splits > splits);
#if !RZ_HEAP_DEFER_BLOCKS
    assert(rz_heap_stats.block_merges > merges);
    assert(rz_heap_stats.block_redistributions > redistributions);
#endif
    assert(rz_heap_stats.fallbacks == 0);
#endif

    count = 0;
    for (int id = 96; id <= 144; ++id)
        expected[count++] = id;
    expected[count++] = 0;
    for (int id = 2; id < 96; ++id)
        if (id < 16 || id > 74)
            expected[count++] = id;
    run_event("fresh and reused waits on next event", ACTIVE_CHANNEL, 21, expected, count, true);
    reset();
}

static void test_transient_results(void)
{
    int expected[96];
    for (int id = 0; id < 96; ++id) {
        add_waiter(id, ACTIVE_CHANNEL);
        expected[id] = id;
    }
#if RZ_HEAP_SCHEDULER == 4 && RZ_HEAP_DEFER_BLOCKS
    uint64_t moves = rz_heap_stats.block_moves;
    uint64_t splits = rz_heap_stats.block_splits;
#endif
    run_event("transient results", ACTIVE_CHANNEL, 29, expected, 96, true);
#if RZ_HEAP_SCHEDULER == 4 && RZ_HEAP_DEFER_BLOCKS
    assert(rz_heap_stats.block_moves == moves && rz_heap_stats.block_splits == splits);
#endif
    reset();
}

static void test_split_allocation_failure(void)
{
    add_waiter(1, ACTIVE_CHANNEL);
    add_follower(2, 1);
    for (int id = 3; id < 31; ++id)
        add_waiter(id, 2);
    add_waiter(31, ACTIVE_CHANNEL);
    /* If fallback restarts at the head, it can wrongly tick this follower. */
    rz_heap_cursor = entries[1].signal;
    add_follower(0, 1);
    rz_heap_cursor = &rz_heap_tail;

#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_stats.block_count == 1);
    unsigned failures = injected_failures;
#endif
    mutation = FAIL_SPLIT;
    run_event("split allocation failure", ACTIVE_CHANNEL, 30, (int[]){1, 2, 31}, 3, false);
#if RZ_HEAP_SCHEDULER == 4
    assert(injected_failures == failures + 1);
    assert(block_allocations_until_failure == 0);
    assert(rz_heap_stats.fallbacks == 1);
    assert(rz_heap_stats.candidate_visits == 1 && rz_heap_stats.scan_visits == 30);
#endif
    run_event("next event after allocation failure", ACTIVE_CHANNEL, 31,
              (int[]){32, 1, 31}, 3, false);
    reset();
}

static void test_survivor_source(void)
{
    add_waiter(0, ACTIVE_CHANNEL);
    add_waiter(1, ACTIVE_CHANNEL);
    mutation = SURVIVOR_SOURCE;
    run_event("create survivor and its dependent", ACTIVE_CHANNEL, 33, (int[]){0, 1}, 2, true);
    run_event("surviving source notifies its dependent", ACTIVE_CHANNEL, 34,
              (int[]){96, 97, 0, 1}, 4, true);
    reset();
}

static void test_late_split_allocation_failure(void)
{
    add_waiter(1, ACTIVE_CHANNEL);
    add_follower(2, 1);
    for (int id = 3; id < 31; ++id)
        add_waiter(id, 2);
    add_waiter(31, ACTIVE_CHANNEL);
    rz_heap_cursor = entries[1].signal;
    add_follower(0, 1);
    rz_heap_cursor = &rz_heap_tail;
#if RZ_HEAP_SCHEDULER == 4
    unsigned failures = injected_failures;
#endif
    mutation = FAIL_LATE_SPLIT;
    run_event("later split allocation failure", ACTIVE_CHANNEL, 35, (int[]){1, 2, 31}, 3, false);
#if RZ_HEAP_SCHEDULER == 4
    assert(injected_failures == failures + 1 && block_allocations_until_failure == 0);
    assert(!rz_heap_index_available && rz_heap_stats.block_count == 0);
#if RZ_HEAP_DEFER_BLOCKS
    // Failure occurred in the survivor pass, which must clear all markers.
    for (int fresh = 32; fresh < 112; ++fresh)
        assert(entries[fresh].signal->queue_pos == 0);
#endif
#endif
    int expected[82];
    for (int i = 0; i < 80; ++i)
        expected[i] = 32 + i;
    expected[80] = 1;
    expected[81] = 31;
    run_event("all survivors after partial block failure", ACTIVE_CHANNEL, 36, expected, 82, false);
    reset();
}

static uint32_t next_random(uint32_t *state)
{
    *state ^= *state << 13;
    *state ^= *state >> 17;
    *state ^= *state << 5;
    return *state;
}

static void check_list(const int *order, size_t length)
{
    rz_signal_t *previous = &rz_heap_head;
    for (size_t i = 0; i < length; ++i) {
        rz_signal_t *node = entries[order[i]].signal;
        assert(node != NULL && previous->next == node && node->prev == previous);
#if RZ_HEAP_SCHEDULER == 4
        assert(node->block != NULL && node->block_slot != 0);
        assert(node->block->signals[node->block_slot - 1] == node);
        assert(node->block->ready == 0);
#endif
        previous = node;
    }
    assert(previous->next == &rz_heap_tail && rz_heap_tail.prev == previous);
    assert(rz_heap_size == length);
#if RZ_HEAP_SCHEDULER == 4
    if (length > 1) {
        rz_signal_t *first = entries[order[0]].signal;
        assert(rz_heap_block_before(first, previous));
        assert(!rz_heap_block_before(previous, first));
    }
#endif
}

static void test_list_model(uint32_t seed)
{
    int order[CAPACITY];
    rz_channel_t channels[CAPACITY];
    size_t length = 0;
    uint32_t state = seed;
    for (unsigned step = 0; step < 1500; ++step) {
        size_t target = (step % 150) * 2;
        if (target > 150)
            target = 300 - target;

        /* Grow and shrink repeatedly. The vector models insertion before any
           cursor and predicts the exact ready order independently of blocks. */
        for (size_t edit = 0; edit < 5; ++edit) {
            if (length != 0 && (length >= target || next_random(&state) % 4 == 0)) {
                size_t pos = next_random(&state) % length;
                retire(order[pos]);
                --length;
                memmove(&order[pos], &order[pos + 1], (length - pos) * sizeof(*order));
            } else if (length < target) {
                size_t pos = next_random(&state) % (length + 1);
                int id = (int)(next_random(&state) % CAPACITY);
                while (entries[id].signal != NULL)
                    id = (id + 1) % CAPACITY;
                channels[id] = 1 + next_random(&state) % 5;
                rz_heap_cursor = pos == length ? &rz_heap_tail : entries[order[pos]].signal;
                add_waiter(id, channels[id]);
                rz_heap_cursor = &rz_heap_tail;
                memmove(&order[pos + 1], &order[pos], (length - pos) * sizeof(*order));
                order[pos] = id;
                ++length;
            }
        }

        rz_channel_t input = 1 + next_random(&state) % 6;
        int expected[CAPACITY];
        size_t count = 0;
        for (size_t i = 0; i < length; ++i)
            if (channels[order[i]] == input)
                expected[count++] = order[i];
        check_list(order, length);
        run_event("list model", input, step, expected, count, true);
        check_list(order, length);
    }
#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_stats.fallbacks == 0);
#endif
    reset();
}

int main(void)
{
    rz_init_rizzo();
    test_new_ready_bit();
    test_mutation_with_pending_signals();
    test_transient_results();
    test_split_allocation_failure();
    test_survivor_source();
    test_late_split_allocation_failure();
    test_list_model(UINT32_C(1));
    test_list_model(UINT32_C(2654435769));
    test_list_model(UINT32_C(3735928559));
    rz_free(rz_global_output_signals);
    rz_free(rz_global_port_output_signals);
    printf("Ready-block trace over %" PRIu64 " events: %016" PRIx64 "\n", event_number, digest);
    return 0;
}

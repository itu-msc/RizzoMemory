/* Independent oracle for real seed/notify/advance calls. No private interval API. */
#include <assert.h>
#include <stdio.h>
#include <string.h>
static void visit(void);
static unsigned interval_flushes, interval_range_repairs, interval_list_visits;
static void frontier_count(const char *name) {
    if (!strcmp(name, "activation_interval_flushes")) ++interval_flushes;
    if (!strcmp(name, "activation_interval_range_repairs")) ++interval_range_repairs;
    if (!strcmp(name, "activation_interval_list_visits")) ++interval_list_visits;
}
#define RZ_HEAP_FRONTIER_COUNT(field) frontier_count(#field)
#define RZ_HEAP_STATS 1
#define RZ_HEAP_VISIT() visit()
#include "rizzo.h"

enum { N = 1200, ACTIVE = 1, IDLE = 2 };
enum kind { DORMANT, WAIT, TAIL, BOTH, WATCH, SELF, OPTION_SOURCE };
static rz_signal_t *nodes[N];
static enum kind kinds[N];
static int source, count;
static int visited[N], effects[N], nv, ne;
static int64_t heads[N];
static bool changed[N], option_some;
static rz_box_t next_tail(int id);

static int identify(rz_signal_t *node)
{
    for (int i = 0; i < count; ++i)
        if (nodes[i] == node) return i;
    assert(!"unknown visited node");
    return -1;
}

static void visit(void)
{
    assert(nv < N);
    visited[nv++] = identify(rz_heap_cursor);
}

static rz_box_t dep(int id, int tag)
{
    assert(nodes[id]);
    rz_box_t ptr = rz_make_ptr_sig((rz_object_t *)nodes[id]);
    rz_refcount_inc_box(ptr);
    return rz_make_ptr(rz_ctor_var(tag, 1, ptr));
}

static rz_box_t sync_later(rz_box_t a, rz_box_t b)
{
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_SYNC, 2, a, b));
}

static rz_box_t tick(size_t argc, rz_box_t *args)
{
    assert(argc == 3);
    const int id = (int)rz_unbox_int(args[0]);
    assert(ne < N);
    effects[ne++] = id;
    int64_t value;
    if (kinds[id] == TAIL) {
        value = rz_unbox_int(((rz_signal_t *)rz_unbox_ptr(args[2]))->head);
        rz_refcount_dec_box(args[2]);
    } else if (kinds[id] == BOTH || kinds[id] == SELF) {
        rz_object_t *sel = rz_unbox_ptr(args[2]);
        /* BOTH receives both triggers, SELF receives only the channel. */
        assert(rz_object_tag(sel) == (kinds[id] == BOTH ? RZ_TAG_SYNC_BOTH : RZ_TAG_SYNC_LEFT));
        value = rz_unbox_int(rz_object_get_field(sel, 0));
        rz_refcount_dec(sel);
    } else {
        value = rz_unbox_int(args[2]);
    }
    rz_box_t head = rz_make_int(value);
    if (kinds[id] == OPTION_SOURCE) {
        head = option_some ? rz_make_ptr(rz_ctor_var(RZ_TAG_SOME, 1, head))
                           : rz_make_ptr(rz_ctor_var(0, 0));
    }
    return rz_make_ptr_sig(rz_signal_ctor(head, next_tail(id)));
}

static rz_box_t next_tail(int id)
{
    rz_box_t later;
    switch (kinds[id]) {
    case DORMANT: later = rz_builtin_make_wait_later(IDLE); break;
    case WAIT: case OPTION_SOURCE: later = rz_builtin_make_wait_later(ACTIVE); break;
    case TAIL: later = dep(source, RZ_TAG_LATER_TAIL); break;
    case WATCH: later = dep(source, RZ_TAG_LATER_WATCH); break;
    case BOTH: later = sync_later(rz_builtin_make_wait_later(ACTIVE), dep(source, RZ_TAG_LATER_TAIL)); break;
    case SELF: later = sync_later(rz_builtin_make_wait_later(ACTIVE), dep(id, RZ_TAG_LATER_WATCH)); break;
    default: assert(0); return RZ_NEVER;
    }
    rz_box_t closure = rz_lift_c_fun(tick, 3, (rz_box_t[]){rz_make_int(id)}, 1);
    rz_box_t delay = rz_make_ptr(rz_ctor_var(RZ_TAG_DELAY, 1, closure));
    return rz_make_ptr(rz_ctor_var(RZ_TAG_LATER_APP, 2, delay, later));
}

static void add(int id)
{
    heads[id] = -1-id;
    rz_box_t head = rz_make_int(heads[id]);
    if (kinds[id] == OPTION_SOURCE) head = rz_make_ptr(rz_ctor_var(0, 0));
    /* Build a self-WATCH only after the source has its first live owner. */
    rz_box_t tail = kinds[id] == SELF ? RZ_NEVER : next_tail(id);
    nodes[id] = (rz_signal_t *)rz_signal_ctor(head, tail);
    if (kinds[id] == SELF) {
        nodes[id]->tail = next_tail(id);
#if RZ_HEAP_SCHEDULER != 0
        rz_heap_delta_update(nodes[id], true);
#endif
    }
}

#if RZ_HEAP_SCHEDULER == 4
static rz_heap_block_t *check_tree(rz_heap_block_t *b, rz_heap_block_t *parent)
{
    if (!b) return NULL;
    assert(b->parent == parent);
    rz_heap_block_t *left = check_tree(b->left, b);
    rz_heap_block_t *right = check_tree(b->right, b);
    rz_heap_block_t *first = left ? left : b->ready ? b : right;
    assert(b->first_ready == first);
    assert(b->subtree_count == 1 + rz_heap_block_subtree_count(b->left) + rz_heap_block_subtree_count(b->right));
    return first;
}
#endif

static void event(const char *scenario, int channel, int value)
{
    nv = ne = 0;
    int expected[N], n = 0;
    bool source_updates = channel == ACTIVE && kinds[source] != DORMANT;
    for (int id = 0; id < count; ++id) {
        switch (kinds[id]) {
        case DORMANT: changed[id] = channel == IDLE; break;
        case WAIT: case BOTH: case SELF: case OPTION_SOURCE: changed[id] = channel == ACTIVE; break;
        case TAIL: changed[id] = id > source && source_updates; break;
        case WATCH: changed[id] = id > source && source_updates && option_some; break;
        }
        if (changed[id]) {
            expected[n++] = id;
            heads[id] = value;
        }
    }
#if RZ_HEAP_SCHEDULER == 4
    uint64_t moves = rz_heap_stats.block_moves, splits = rz_heap_stats.block_splits;
    uint64_t merges = rz_heap_stats.block_merges, redistributions = rz_heap_stats.block_redistributions;
#endif
    rz_step(channel, rz_make_int(value));
    assert(ne == n && memcmp(effects, expected, n * sizeof(int)) == 0);
#if RZ_HEAP_SCHEDULER == 4
    assert(nv == n && memcmp(visited, expected, n * sizeof(int)) == 0);
    assert(check_tree(rz_heap_block_root, NULL) == NULL);
    assert(rz_heap_stats.fallbacks == 0);
#if RZ_HEAP_DEFER_BLOCKS
    assert(rz_heap_stats.block_moves == moves && rz_heap_stats.block_splits == splits);
    assert(rz_heap_stats.block_merges == merges && rz_heap_stats.block_redistributions == redistributions);
#endif
#else
    assert(nv == count);
    for (int id = 0; id < count; ++id) assert(visited[id] == id);
#endif
    printf("%s %d %d effects", scenario, channel, value);
    for (int i = 0; i < ne; ++i) printf(" %d", effects[i]);
    printf(" heads");
    rz_signal_t *prev = &rz_heap_head;
    for (int id = 0; id < count; ++id) {
        rz_signal_t *node = nodes[id];
        assert(prev->next == node && node->prev == prev);
        prev = node;
        assert(rz_signal_updated(node) == changed[id]);
        if (kinds[id] == OPTION_SOURCE) {
            rz_object_t *obj = rz_unbox_ptr(node->head);
            if (changed[id]) assert(rz_object_tag(obj) == (option_some ? RZ_TAG_SOME : 0));
            if (rz_object_tag(obj) == RZ_TAG_SOME)
                assert(rz_unbox_int(rz_object_get_field(obj, 0)) == heads[id]);
            printf(" %d:option%d", id, rz_object_tag(obj));
        } else {
            assert(node->head.kind == RZ_BOX_INT && rz_unbox_int(node->head) == heads[id]);
            printf(" %d:%lld", id, (long long)heads[id]);
        }
        printf("/%d", changed[id]);
    }
    assert(prev->next == &rz_heap_tail && rz_heap_tail.prev == prev);
    assert(rz_heap_size == (size_t)count && rz_heap_cursor == &rz_heap_tail && !rz_heap_updating);
    putchar('\n');
}

static void clear(void)
{
    if (kinds[source] == SELF) {
        rz_refcount_dec_box(nodes[source]->tail);
        nodes[source]->tail = RZ_NEVER;
#if RZ_HEAP_SCHEDULER != 0
        rz_heap_delta_update(nodes[source], true);
#endif
    }
    for (int id = count - 1; id >= 0; --id) {
        rz_refcount_dec((rz_object_t *)nodes[id]);
        nodes[id] = NULL;
    }
    assert(rz_heap_size == 0 && rz_heap_stats.live_edges == 0);
    assert(rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_block_root == NULL && rz_heap_stats.block_count == 0);
#endif
    rz_heap_init();
}

static bool active(int id, int pattern)
{
    switch (pattern) {
    case 0: return true; /* long interval */
    case 1: return id < 8; /* short interval */
    case 2: return (id < 60 || (id >= 130 && id < 480) || (id >= 640 && id < 651) ||
                    (id >= 700 && id < 1000)); /* multiple gaps and lengths */
    case 3: return id % 73 == 1; /* isolated blocks, scattered */
    default: assert(0); return false;
    }
}

static void fanout(int pattern, bool forward, bool direct, bool first, bool watch, bool duplicate)
{
    count = N;
    source = first ? 0 : 1;
    for (int id = 0; id < count; ++id) {
        if (id < source) kinds[id] = WATCH; /* earlier WATCH on int head must not be inspected */
        else if (id == source) kinds[id] = watch ? OPTION_SOURCE : direct ? WAIT : SELF;
        else if (!active(id, pattern)) kinds[id] = DORMANT;
        else if (direct) kinds[id] = WAIT;
        else if (watch) kinds[id] = WATCH;
        else kinds[id] = duplicate && id % 11 == 0 ? BOTH : TAIL; /* duplicate marks on seed and notify */
    }
    add(source);
    if (source != 0) {
        rz_heap_cursor = nodes[source];
        add(0);
        rz_heap_cursor = &rz_heap_tail;
    }
    if (forward) {
        for (int id = count - 1; id > source; --id) {
            rz_heap_cursor = id == count - 1 ? &rz_heap_tail : nodes[id+1];
            add(id);
        }
        rz_heap_cursor = &rz_heap_tail;
    } else {
        for (int id = source + 1; id < count; ++id) add(id);
    }
#if RZ_HEAP_SCHEDULER == 4
    assert(rz_heap_stats.block_count > 30);
    if (!direct) {
        int previous = forward ? -1 : count;
        for (rz_heap_edge_t *e = nodes[source]->dependents; e; e = e->next_target) {
            int id = identify(e->owner);
            if (id <= source) continue;
            assert(forward ? id > previous : id < previous);
            previous = id;
        }
    }
#endif
    char name[80];
    snprintf(name, sizeof(name), "pattern%d-%s-%s-%s", pattern, forward ? "forward" : "reverse",
             watch ? "watch" : direct ? "seed" : duplicate ? "duplicate" : "tail", first ? "first" : "later");
    option_some = true;
    interval_flushes = interval_range_repairs = interval_list_visits = 0;
    event(name, ACTIVE, 100);
#if RZ_HEAP_SCHEDULER == 4 && RZ_HEAP_INTERVAL_ACTIVATION
    if (!duplicate) {
        if (pattern == 0) assert(interval_range_repairs > 0);
        if (pattern == 1) assert(interval_flushes == 0);
        if (pattern == 2) assert(interval_flushes > 1 && interval_range_repairs > 0);
        if (pattern == 3) assert(interval_list_visits > 0 && interval_range_repairs == 0);
    }
    fprintf(stderr, "%s flushes=%u range=%u list=%u\n", name, interval_flushes,
            interval_range_repairs, interval_list_visits);
#endif
    option_some = false;
    event(name, ACTIVE, 200);
    event(name, IDLE, 300);
    event(name, 999, 400);
    clear();
}

int main(void)
{
    rz_init_rizzo();
    for (int pattern = 0; pattern < 4; ++pattern)
        for (int forward = 0; forward < 2; ++forward) {
            fanout(pattern, forward, true, true, false, false);
            fanout(pattern, forward, false, true, false, false);
            fanout(pattern, forward, false, true, false, true);
            fanout(pattern, forward, false, false, false, false);
            fanout(pattern, forward, false, true, true, false);
        }
    rz_free(rz_global_output_signals);
    rz_free(rz_global_port_output_signals);
    return 0;
}

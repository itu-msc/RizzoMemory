#define _POSIX_C_SOURCE 200809L
#include <assert.h>
#include <inttypes.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#ifdef DH_COUNT
// Count runtime malloc/realloc requests, not host allocation or time.
// Include allocation.h first so its ordinary macro expands through ours.
#include "allocation.h"
struct counts {
    uint64_t requests, bytes, signals, reallocations;
};
static struct counts counted;
static void *dh_malloc(size_t n, const char *file);
static void *dh_realloc(void *p, size_t n);
#define malloc(size) dh_malloc((size), __FILE__)
#define realloc(p, size) dh_realloc((p), (size))
#endif
#define main generated_main
#include "model.c"
#undef main
#ifdef DH_COUNT
#undef malloc
#undef realloc
#undef rz_malloc
static void *dh_malloc(size_t n, const char *file)
{
    void *p = malloc(n);
    assert(p);
    ++counted.requests;
    counted.bytes += n;
    // heap.h has exactly one malloc site, the fresh signal allocation.
    const char *base = strrchr(file, '/');
    if (!strcmp(base ? base + 1 : file, "heap.h")) {
        assert(n == sizeof(rz_signal_t));
        ++counted.signals;
    }
    return p;
}
static void *dh_realloc(void *p, size_t n)
{
    void *q = realloc(p, n);
    assert(q);
    ++counted.requests;
    counted.bytes += n;
    ++counted.reallocations;
    return q;
}
#endif

enum kind { EXACT, WRAPPER, DIRECT, LIST, MAP_SCAN, ADJUST, MIXED };
struct model {
    rz_box_t root;
    enum kind kind;
    int64_t value, total;
};
static uint64_t digest = UINT64_C(14695981039346656037);
static void mix(uint64_t v) { digest = (digest ^ v) * UINT64_C(1099511628211); }

static rz_signal_t *signal(rz_box_t b)
{
    assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b));
    assert(rz_object_get_type(rz_unbox_ptr(b)) == RZ_SIGNAL);
    return (rz_signal_t *)rz_unbox_ptr(b);
}
static rz_box_t field(rz_box_t b, unsigned n)
{
    assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b));
    assert(rz_unbox_ptr(b)->header.num_fields > n);
    return rz_object_get_field(rz_unbox_ptr(b), n);
}
static void check_int(rz_box_t b, int64_t expected)
{
    assert(b.kind == RZ_BOX_INT && rz_unbox_int(b) == expected);
    mix((uint64_t)rz_unbox_int(b));
}
static rz_box_t check_signal(rz_box_t b, bool updated)
{
    rz_signal_t *s = signal(b);
    assert(rz_signal_updated(s) == updated);
    mix(rz_signal_updated(s));
    return s->head;
}
static void check_list(rz_box_t b, int64_t start)
{
    for (unsigned i = 0; i < 4; ++i) {
        assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b));
        assert(rz_object_tag(rz_unbox_ptr(b)) == RZ_TAG_LIST_CONS);
        check_int(field(b, 0), 3 * (start + i) + 1);
        b = field(b, 1);
    }
    assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b));
    assert(rz_object_tag(rz_unbox_ptr(b)) == RZ_TAG_LIST_NIL);
    mix(0);
}
static void check_model(const struct model *m, bool updated)
{
    int64_t v = m->value;
    if (m->kind == LIST) {
        rz_box_t head = check_signal(m->root, updated);
        check_list(field(head, 0), v);
        check_int(field(head, 1), m->total);
    } else if (m->kind == MAP_SCAN) {
        rz_box_t tail = field(m->root, 1);
        check_int(check_signal(field(m->root, 0), updated), v);
        check_int(check_signal(field(tail, 0), updated), 3 * v + 1);
        check_int(check_signal(field(tail, 1), updated), m->total);
    } else {
        check_int(check_signal(m->root, updated), v);
    }
}
static rz_fun *factory(enum kind k)
{
    switch (k) {
    case EXACT: return rizz_dh_exact;
    case WRAPPER: return rizz_dh_wrapped;
    case DIRECT: return rizz_dh_direct;
    case LIST: return rizz_dh_list;
    case MAP_SCAN: return rizz_dh_map_scan;
    case ADJUST: return rizz_dh_mixed;
    default: abort();
    }
}
static void empty(void)
{
    assert(rz_heap_size == 0);
    assert(rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head);
#ifdef RZ_HEAP_STATS
    assert(rz_heap_stats.live_edges == 0);
#endif
#if RZ_HEAP_DESTINATION
    assert(!rz_pending_destination && !rz_pending_destination_fn);
#endif
}
static void snapshot(const char *name)
{
    printf(",\"%s\":{\"heap_signals\":%zu", name, rz_heap_size);
#ifdef DH_COUNT
    printf(",\"allocation_requests\":%" PRIu64 ",\"requested_bytes\":%" PRIu64
           ",\"signal_allocations\":%" PRIu64 ",\"reallocation_requests\":%" PRIu64
           ",\"attempts\":%" PRIu64 ",\"hits\":%" PRIu64
           ",\"live_edges\":%" PRIu64,
        counted.requests, counted.bytes, counted.signals, counted.reallocations,
        rz_heap_stats.destination_attempts, rz_heap_stats.destination_hits,
        rz_heap_stats.live_edges);
#endif
    printf("}");
}
static void finish(void)
{
    empty();
    snapshot("teardown");
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    rz_heap_init();
}
#ifndef DH_COUNT
static uint64_t now_ns(void)
{
    struct timespec ts;
    assert(clock_gettime(CLOCK_MONOTONIC, &ts) == 0);
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}
#endif
// Generate valid shared and partial values through compiled Rizzo entry points.
static int controls(void)
{
    rz_channel_t c = rz_channel_alloc();
    rz_box_t source = rz_call(rizz_dh_fresh_leaf, 1, (rz_box_t[]){rz_make_int(42)});
    rz_refcount_inc_box(source);
    rz_box_t owner = rz_call(rizz_dh_shared, 2, (rz_box_t[]){rz_make_channel(c), source});
    check_int(check_signal(owner, false), 0);
    check_int(check_signal(source, false), 42);
    printf("{\"kind\":\"controls\"");
    snapshot("setup");
    rz_step(c, rz_make_int(100));
    check_int(check_signal(owner, true), 42);
    check_int(check_signal(source, false), 42);
    assert(signal(owner) != signal(source) && signal(source)->_base.refcount == 1);
    assert(rz_heap_size == 2);
    snapshot("events");
    rz_refcount_dec_box(owner);
    rz_refcount_dec_box(source);
    empty();
    rz_box_t part = rz_call(rizz_dh_partial, 1, (rz_box_t[]){rz_make_int(13)});
    assert(part.kind == RZ_BOX_PTR && rz_unbox_ptr(part));
    assert(rz_object_get_type(rz_unbox_ptr(part)) == RZ_PARTIAL_APP);
    assert(rz_function_get_arity(rz_unbox_fun(part)) == 2);
    assert(rz_unbox_ptr(part)->header.num_fields == 1);
    mix(2);
    mix(1);
    rz_box_t completed = rz_call(rizz_dh_consume, 2, (rz_box_t[]){part, rz_make_int(29)});
    check_int(check_signal(completed, false), 42);
    rz_refcount_dec_box(completed);
    finish();
    printf(",\"digest\":\"%016" PRIx64 "\"}\n", digest);
    return 0;
}

int main(int argc, char **argv)
{
    rz_init_rizzo();
    if (argc == 2 && !strcmp(argv[1], "controls")) return controls();
    if (argc != 5) return 2;
    const char *kinds[] = {"exact", "wrapper", "direct", "list", "map-scan", "adjust", "mixed"};
    enum kind k = EXACT;
    while (k <= MIXED && strcmp(argv[1], kinds[k])) ++k;
    if (k > MIXED) return 2;
    unsigned active = atoi(argv[2]), idle = atoi(argv[3]), events = atoi(argv[4]);
    assert(active && events);
    unsigned n = active + idle;
    struct model *models = calloc(n, sizeof(*models));
    assert(models);
    rz_channel_t chan = rz_channel_alloc(), dormant = rz_channel_alloc();
    for (unsigned i = 0; i < n; ++i) {
        struct model *m = &models[i];
        m->kind = k == MIXED ? (i % 2 == 0 ? EXACT : ADJUST) : k;
        m->root = rz_call(factory(m->kind), 1,
                          (rz_box_t[]){rz_make_channel(i < active ? chan : dormant)});
        m->total = m->kind == LIST ? 22 : m->kind == MAP_SCAN ? 1 : 0;
        check_model(m, false);
    }
    size_t expected_heap = (size_t)n * (k == MAP_SCAN ? 3 : 1);
    assert(rz_heap_size == expected_heap);
    printf("{\"kind\":\"%s\",\"active\":%u,\"idle\":%u,\"event_count\":%u",
        argv[1], active, idle, events);
    snapshot("setup");
    uint64_t *event_digests = calloc(events, sizeof(*event_digests));
    assert(event_digests);
    uint64_t elapsed = 0;
    for (unsigned e = 1; e <= events; ++e) {
#ifndef DH_COUNT
        uint64_t start = now_ns();
#endif
        rz_step(chan, rz_make_int(e));
#ifndef DH_COUNT
        elapsed += now_ns() - start;
#endif
        for (unsigned i = 0; i < n; ++i) {
            struct model *m = &models[i];
            if (i < active) {
                m->value = e + (m->kind == ADJUST);
                if (m->kind == LIST) m->total += 12 * e + 22;
                if (m->kind == MAP_SCAN) m->total += 3 * e + 1;
            }
            check_model(m, i < active);
        }
        assert(rz_heap_size == expected_heap);
        mix(rz_heap_size);
        event_digests[e - 1] = digest;
    }
    snapshot("events");
    printf(",\"event_digests\":[");
    for (unsigned i = 0; i < events; ++i)
        printf("%s\"%016" PRIx64 "\"", i ? "," : "", event_digests[i]);
    printf("]");
    free(event_digests);
    for (unsigned i = 0; i < n; ++i) rz_refcount_dec_box(models[i].root);
    free(models);
    finish();
    printf(",\"digest\":\"%016" PRIx64 "\",\"step_ns\":%" PRIu64 "}\n", digest, elapsed);
    return 0;
}

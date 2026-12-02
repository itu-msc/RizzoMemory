#include <assert.h>
#include "allocation.h"

static size_t allocations, bytes, signal_allocations;
static void *count_alloc(size_t size, const char *file);
#undef rz_malloc
#define rz_malloc(size) count_alloc((size), __FILE__)
#ifndef MODEL_HEADER
#define MODEL_HEADER "model.c"
#endif
#define main generated_main
#include MODEL_HEADER
#undef main

static void *count_alloc(size_t size, const char *file)
{
    void *p = malloc(size);
    assert(p != NULL);
    allocations++;
    bytes += size;
    if (strstr(file, "heap.h") && size == sizeof(rz_signal_t))
        signal_allocations++;
    return p;
}

int main(void)
{
    enum { ROOTS = 1024, EVENTS = 64 };
    rz_init_rizzo();
    rz_channel_t channel = rz_channel_alloc();
    rz_box_t roots[ROOTS];
    for (unsigned i = 0; i < ROOTS; i++)
        roots[i] = rz_call(rizz_destination_dynamic, 1, (rz_box_t[]){rz_make_channel(channel)});
    allocations = bytes = signal_allocations = 0;
    for (unsigned n = 1; n <= EVENTS; n++) {
        rz_step(channel, rz_make_int(n));
        for (unsigned i = 0; i < ROOTS; i++) {
            rz_signal_t *s = (rz_signal_t *)rz_unbox_ptr(roots[i]);
            assert(rz_signal_updated(s) && rz_unbox_int(s->head) == n);
        }
        assert(rz_heap_size == ROOTS);
    }
    printf("roots=%u events=%u attempts=%" PRIu64 " hits=%" PRIu64
           " allocs=%zu bytes=%zu signals=%zu\n", ROOTS, EVENTS,
           rz_heap_stats.destination_attempts, rz_heap_stats.destination_hits,
           allocations, bytes, signal_allocations);
    for (unsigned i = 0; i < ROOTS; i++)
        rz_refcount_dec_box(roots[i]);
    assert(rz_heap_size == 0 && rz_heap_stats.live_edges == 0);
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    rz_heap_init();
    return 0;
}

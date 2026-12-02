#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

// Count allocations during compiled mk_sig events, not setup or teardown.
#include <assert.h>
#include <stdbool.h>
#include <inttypes.h>
#include "allocation.h"

static bool counting;
static uint64_t released;
static struct {
    const char *file;
    unsigned line;
    size_t bytes;
    uint64_t calls;
} sites[128];
static size_t site_count;

static void *count_alloc(size_t bytes, const char *file, unsigned line)
{
    if (counting) {
        size_t i = 0;
        for (; i < site_count; ++i)
            if (sites[i].file == file && sites[i].line == line && sites[i].bytes == bytes)
                break;
        if (i == site_count) {
            assert(site_count < sizeof(sites) / sizeof(*sites));
            sites[i].file = file;
            sites[i].line = line;
            sites[i].bytes = bytes;
            ++site_count;
        }
        ++sites[i].calls;
    }
    return malloc(bytes);
}

static void count_free(void *ptr)
{
    if (counting && ptr != NULL)
        ++released;
    free(ptr);
}

#undef rz_malloc
#define rz_malloc(bytes) count_alloc(bytes, __FILE__, __LINE__)
#undef rz_free
#define rz_free count_free
#define main generated_main
#include "stable_model.c"
#undef main

int main(void)
{
    enum { OWNERS = 128, EVENTS = 1024 };
    rz_init_rizzo();
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t owners[OWNERS];
    for (size_t i = 0; i < OWNERS; i++) {
        rz_box_t arg = rz_make_channel(ch);
        owners[i] = rz_call(rizz_stable_model, 1, &arg);
    }
    rz_step(ch, rz_make_int(0));
    counting = true;
    for (int step = 1; step <= EVENTS; ++step)
        rz_step(ch, rz_make_int(step));
    counting = false;
    uint64_t calls = 0, bytes = 0;
    for (size_t i = 0; i < site_count; ++i) {
        printf("%s:%u %zu bytes x %" PRIu64 "\n", sites[i].file, sites[i].line,
               sites[i].bytes, sites[i].calls);
        calls += sites[i].calls;
        bytes += sites[i].bytes * sites[i].calls;
    }
    printf("owners=%d events=%d allocs=%" PRIu64 " frees=%" PRIu64 " requested_bytes=%" PRIu64 "\n",
           OWNERS, EVENTS, calls, released, bytes);
    assert(calls == released);
    for (size_t i = 0; i < OWNERS; i++) {
        rz_signal_t *sig = (rz_signal_t *)rz_unbox_ptr(owners[i]);
        assert(rz_unbox_int(sig->head) == EVENTS && rz_signal_updated(sig));
        rz_refcount_dec_box(owners[i]);
    }
    assert(rz_heap_size == 0);
    rz_heap_init();
}

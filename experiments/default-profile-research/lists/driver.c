/* Existing Perceus fixture and independent oracle; batch protocol adapted
   from experiments/perceus/timing_driver.c. No generated entry point runs. */
#include "pure_oracles.h"
#include <time.h>
#ifdef __EMSCRIPTEN__
#include <emscripten/heap.h>
#endif

struct sample { rz_box_t args[2], result; };
static uint64_t now_ns(void) {
    struct timespec ts;
    require(clock_gettime(CLOCK_MONOTONIC, &ts) == 0, "clock");
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}
static void no_scheduler(void) {
    require(rz_heap_size == 0 && rz_heap_epoch == 0 && !rz_heap_updating,
            "heap untouched");
#ifdef RZ_HEAP_STATS
    unsigned char zero[sizeof(rz_heap_stats)] = {0};
    require(!memcmp(&rz_heap_stats, zero, sizeof zero), "scheduler stats zero");
#endif
}
static size_t capacity(void) {
#ifdef __EMSCRIPTEN__
    return emscripten_get_heap_size();
#else
    return 0;
#endif
}
int main(int argc, char **argv) {
    require(argc == 6, "usage: driver case unique|shared length iterations batch");
    const char *kind = argv[1];
    bool shared = !strcmp(argv[2], "shared");
    require(shared || !strcmp(argv[2], "unique"), "sharing mode");
    bool ints = !strcmp(kind, "map-int");
    bool map = ints || !strcmp(kind, "map");
    bool append = !strcmp(kind, "append");
    bool reverse = !strcmp(kind, "reverse");
    require(map || append || reverse, "case");
    unsigned n = atoi(argv[3]), iterations = atoi(argv[4]), batch = atoi(argv[5]);
    require(n && iterations && batch, "positive arguments");
    rz_fun *fn = ints ? rizz_pc_map_int : map ? rizz_pc_map : append ? rizz_pc_append : rizz_pc_reverse;
    struct sample *samples = calloc(batch, sizeof(*samples));
    require(samples != NULL, "samples allocation");
    char command[16];
    while (fgets(command, sizeof command, stdin)) {
        bool timed = command[0] == 't';
        require(timed || command[0] == 'v', "command");
#ifdef RZ_HEAP_STATS
        require(!timed, "no counted timing");
        require(!requested_live, "initial requested live");
        requested_peak = requested_total = requests = releases = 0;
        uint64_t setup_live = 0, setup_peak = 0, transform_live = 0, transform_peak = 0;
        uint64_t transform_requests = 0, transform_bytes = 0, transform_frees = 0;
#endif
        uint64_t elapsed_ns = 0, expected_digest = 0;
        size_t initial_capacity = capacity();
        no_scheduler();
        for (unsigned done = 0; done < iterations;) {
            unsigned count = iterations - done < batch ? iterations - done : batch;
#ifdef RZ_HEAP_STATS
            requested_peak = 0;
#endif
            for (unsigned i = 0; i < count; ++i) {
                rz_box_t *args = samples[i].args;
                args[0] = list(0,n,ints);
                if (append) args[1] = list(n,n,false);
                if (shared) rz_refcount_inc_box(args[0]);
            }
            no_scheduler();
#ifdef RZ_HEAP_STATS
            if (requested_live > setup_live) setup_live = requested_live;
            if (requested_peak > setup_peak) setup_peak = requested_peak;
            requested_peak = requested_live;
            uint64_t old_requests = requests, old_total = requested_total, old_frees = releases;
#endif
            uint64_t start = timed ? now_ns() : 0;
            for (unsigned i = 0; i < count; ++i)
                samples[i].result = rz_call(fn, append ? 2 : 1, samples[i].args);
            if (timed) elapsed_ns += now_ns() - start;
            no_scheduler();
#ifdef RZ_HEAP_STATS
            if (requested_live > transform_live) transform_live = requested_live;
            if (requested_peak > transform_peak) transform_peak = requested_peak;
            transform_requests += requests - old_requests;
            transform_bytes += requested_total - old_total;
            transform_frees += releases - old_frees;
#endif
            for (unsigned i = 0; i < count; ++i) {
                rz_box_t *args = samples[i].args, result = samples[i].result;
                digest = UINT64_C(14695981039346656037);
                if (append) check_list(result,0,2*n,false,false,false);
                else check_list(result,0,n,reverse,map,ints);
                if (shared) {
                    check_list(args[0],0,n,false,false,ints);
                    rz_refcount_dec_box(args[0]);
                }
                if (append) {
                    check_list(args[1],n,n,false,false,false);
                    rz_refcount_dec_box(args[1]);
                }
                rz_refcount_dec_box(result);
                if (done == 0 && i == 0) expected_digest = digest;
                require(digest == expected_digest, "repeat digest");
            }
            no_scheduler();
#ifdef RZ_HEAP_STATS
            require(!requested_live && requests == releases, "balanced requested allocations");
#endif
            done += count;
        }
        printf("{\"iterations\":%u,\"transform_ns\":%" PRIu64 ",\"digest\":\"%016" PRIx64
               "\",\"heap_epoch\":%u,\"heap_signals\":%zu,\"wasm_capacity_initial\":%zu,\"wasm_capacity_final\":%zu",
               iterations, elapsed_ns, expected_digest, rz_heap_epoch, rz_heap_size, initial_capacity, capacity());
#ifdef RZ_HEAP_STATS
        printf(",\"scheduler_stats_zero\":true,\"requests\":%" PRIu64 ",\"releases\":%" PRIu64
               ",\"requested_total\":%" PRIu64 ",\"requested_final\":%" PRIu64
               ",\"setup_live\":%" PRIu64 ",\"setup_peak\":%" PRIu64
               ",\"transform_live\":%" PRIu64 ",\"transform_peak\":%" PRIu64
               ",\"transform_requests\":%" PRIu64 ",\"transform_bytes\":%" PRIu64 ",\"transform_frees\":%" PRIu64,
               requests, releases, requested_total, requested_live, setup_live, setup_peak,
               transform_live, transform_peak, transform_requests, transform_bytes, transform_frees);
#endif
        printf("}\n");
        fflush(stdout);
    }
    free(samples);
}

#include <inttypes.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#ifdef BENCH_COUNTS
#include "allocation.h"

static uint64_t alloc_calls;
static uint64_t free_calls;

#ifdef BENCH_PROFILE
#include <execinfo.h>

enum { PROFILE_FRAMES = 8, PROFILE_SITES = 256 };

struct allocation_site {
    void *frames[PROFILE_FRAMES];
    uint64_t count;
};

static bool profile_active;
static struct allocation_site profile_sites[PROFILE_SITES];
static size_t profile_site_count;

static void record_allocation(void)
{
    /* Skip record_allocation and counted_malloc. */
    void *trace[PROFILE_FRAMES + 2] = {0};
    if (backtrace(trace, PROFILE_FRAMES + 2) <= 2) {
        fprintf(stderr, "Could not capture an allocation caller\n");
        exit(EXIT_FAILURE);
    }
    void **frames = trace + 2;
    for (size_t i = 0; i < profile_site_count; ++i) {
        if (memcmp(profile_sites[i].frames, frames, sizeof(profile_sites[i].frames)) == 0) {
            ++profile_sites[i].count;
            return;
        }
    }
    if (profile_site_count == PROFILE_SITES) {
        fprintf(stderr, "Allocation profile exceeded %d distinct stacks\n", PROFILE_SITES);
        exit(EXIT_FAILURE);
    }
    struct allocation_site *site = &profile_sites[profile_site_count++];
    memcpy(site->frames, frames, sizeof(site->frames));
    site->count = 1;
}

static void print_allocation_sites(void)
{
    for (size_t i = 0; i < profile_site_count; ++i) {
        const struct allocation_site *site = &profile_sites[i];
        fprintf(stderr, "%" PRIu64, site->count);
        for (size_t j = 0; j < PROFILE_FRAMES && site->frames[j]; ++j) {
            /* Map each return address to its call instruction. */
            fprintf(stderr, "\t0x%" PRIxPTR, (uintptr_t)site->frames[j] - 1);
        }
        fputc('\n', stderr);
    }
}
#endif

static void *counted_malloc(size_t size)
{
    ++alloc_calls;
#ifdef BENCH_PROFILE
    if (profile_active) {
        record_allocation();
    }
#endif
    return malloc(size);
}

static void counted_free(void *ptr)
{
    ++free_calls;
    free(ptr);
}

#undef rz_malloc
#undef rz_free
#define rz_malloc(size) counted_malloc(size)
#define rz_free(ptr) counted_free(ptr)
#endif

#define main rz_compiled_main
#include "workloads.c"
#undef main

enum { MAX_WIDTH = 4096, MAX_ITERATIONS = 100000000 };
/* The compiler assigns List tags in declaration order. */
enum { LIST_NIL = 0, LIST_CONS = 1 };

enum scenario { EMPTY, IDLE, DENSE, CHURN };
static const char *const scenario_names[] = {"empty", "idle", "dense", "churn"};

struct workload {
    enum scenario scenario;
    size_t width;
    int64_t iterations;
    rz_channel_t tick;
    rz_channel_t inputs[2]; /* Left is index 0 and initially active. */
    rz_channel_t swap;
};

static bool parse_number(const char *arg, uintmax_t max, uintmax_t *value)
{
    if (*arg == '\0' || arg[strspn(arg, "0123456789")] != '\0') {
        return false;
    }
    *value = strtoumax(arg, NULL, 10);
    return *value <= max;
}

static bool parse_scenario(const char *arg, enum scenario *scenario)
{
    for (size_t i = 0; i < sizeof(scenario_names) / sizeof(scenario_names[0]); ++i) {
        if (strcmp(arg, scenario_names[i]) == 0) {
            *scenario = (enum scenario)i;
            return true;
        }
    }
    return false;
}

static rz_box_t setup(struct workload *work)
{
    if (work->scenario == CHURN) {
        work->inputs[0] = rz_channel_alloc();
        work->inputs[1] = rz_channel_alloc();
        work->swap = rz_channel_alloc();
        return rz_call(rizz_setup_churn, 4, (rz_box_t[]){
            rz_make_int((int64_t)work->width), rz_make_channel(work->inputs[0]),
            rz_make_channel(work->inputs[1]), rz_make_channel(work->swap)
        });
    }

    work->tick = rz_channel_alloc();
    if (work->scenario == EMPTY) {
        return RZ_UNIT;
    }

    rz_channel_t input = work->tick;
    if (work->scenario == IDLE) {
        work->tick = rz_channel_alloc();
    }
#ifdef BENCH_FIXED_FANOUT
    rz_fun *setup_fanout = rizz_setup_fanout_fixed;
#else
    rz_fun *setup_fanout = rizz_setup_fanout;
#endif
    return rz_call(setup_fanout, 2, (rz_box_t[]){
        rz_make_int((int64_t)work->width), rz_make_channel(input)
    });
}

static rz_object_t *object_of_type(rz_box_t box, rz_object_type_t type)
{
    if (box.kind == RZ_BOX_PTR && box.as.obj && rz_object_get_type(box.as.obj) == type) {
        return box.as.obj;
    }
    return NULL;
}

static void read_leaves(const struct workload *work, rz_box_t list, rz_signal_t **leaves)
{
    const char *scenario = scenario_names[work->scenario];
    for (size_t i = 0; i < work->width; ++i) {
        rz_object_t *cell = object_of_type(list, RZ_OBJECT);
        if (!cell || rz_object_tag(cell) != LIST_CONS || cell->header.num_fields != 2) {
            fprintf(stderr, "%s iteration 0: expected List Cons at index %zu\n", scenario, i);
            exit(EXIT_FAILURE);
        }
        leaves[i] = (rz_signal_t *)object_of_type(rz_object_get_field(cell, 0), RZ_SIGNAL);
        if (!leaves[i]) {
            fprintf(stderr, "%s iteration 0: expected Signal at index %zu\n", scenario, i);
            exit(EXIT_FAILURE);
        }
        list = rz_object_get_field(cell, 1);
    }
    rz_object_t *nil = object_of_type(list, RZ_OBJECT);
    if (!nil || rz_object_tag(nil) != LIST_NIL || nil->header.num_fields != 0) {
        fprintf(stderr, "%s iteration 0: expected List Nil after %zu leaves\n",
                scenario, work->width);
        exit(EXIT_FAILURE);
    }
}

static uint64_t monotonic_ns(void)
{
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
        perror("clock_gettime(CLOCK_MONOTONIC)");
        exit(EXIT_FAILURE);
    }
    return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}

static uint64_t run_timed(const struct workload *work)
{
    uint64_t start = monotonic_ns();
    if (work->scenario == CHURN) {
        for (int64_t payload = 1; payload <= work->iterations; ++payload) {
            int active = payload & 1;
            rz_step(work->swap, rz_make_int(active));
            rz_step(work->inputs[1 - active], rz_make_int(payload));
            rz_step(work->inputs[active], rz_make_int(payload));
        }
    } else {
        for (int64_t payload = 1; payload <= work->iterations; ++payload) {
            rz_step(work->tick, rz_make_int(payload));
        }
    }
    return monotonic_ns() - start;
}

#ifdef BENCH_COUNTS
struct counts {
    uint64_t updates;
    size_t live_initial;
    size_t live_max;
    uint64_t allocs;
    uint64_t frees;
};

static void check_boundary(const struct workload *work, rz_signal_t *const *leaves,
                           struct counts *counts, size_t expected_live, int64_t iteration,
                           const char *phase, int64_t offset, bool updated)
{
    const char *scenario = scenario_names[work->scenario];
    if (rz_heap_size != expected_live) {
        fprintf(stderr, "%s iteration %" PRId64 " (%s): expected %zu live signals, got %zu\n",
                scenario, iteration, phase, expected_live, rz_heap_size);
        exit(EXIT_FAILURE);
    }
    if (rz_heap_size > counts->live_max) {
        counts->live_max = rz_heap_size;
    }

    size_t width = work->scenario == EMPTY ? 0 : work->width;
    for (size_t i = 0; i < width; ++i) {
        rz_signal_t *leaf = leaves[i];
        int64_t expected_head = (int64_t)i + offset;
        if (leaf->head.kind != RZ_BOX_INT || leaf->updated.kind != RZ_BOX_INT) {
            fprintf(stderr, "%s iteration %" PRId64 " (%s): leaf %zu has head kind %d and "
                            "update flag kind %d, expected integers\n",
                    scenario, iteration, phase, i, leaf->head.kind, leaf->updated.kind);
            exit(EXIT_FAILURE);
        }
        int64_t head = rz_unbox_int(leaf->head);
        int64_t flag = rz_unbox_int(leaf->updated);
        if (head != expected_head || flag != updated) {
            fprintf(stderr, "%s iteration %" PRId64 " (%s): leaf %zu expected head %" PRId64
                            " and update flag %d, got head %" PRId64 " and flag %" PRId64 "\n",
                    scenario, iteration, phase, i, expected_head, updated, head, flag);
            exit(EXIT_FAILURE);
        }
        counts->updates += (uint64_t)flag;
    }
}

static struct counts run_checked(const struct workload *work, rz_signal_t *const *leaves)
{
    size_t expected_live = 0;
    if (work->scenario != EMPTY) {
        expected_live = work->scenario == CHURN ? 2 * work->width : work->width + 2;
    }
    struct counts counts = {.live_initial = rz_heap_size};
    check_boundary(work, leaves, &counts, expected_live, 0, "initial", 0, false);

    /* Only rz_step calls in this interval can allocate through the runtime hooks. */
    uint64_t initial_allocs = alloc_calls;
    uint64_t initial_frees = free_calls;
#ifdef BENCH_PROFILE
    profile_active = true;
#endif
    if (work->scenario == CHURN) {
        for (int64_t payload = 1; payload <= work->iterations; ++payload) {
            int active = payload & 1;
            rz_step(work->swap, rz_make_int(active));
            check_boundary(work, leaves, &counts, expected_live, payload, "swap", -1, true);
            rz_step(work->inputs[1 - active], rz_make_int(payload));
            check_boundary(work, leaves, &counts, expected_live, payload, "former input", -1, false);
            rz_step(work->inputs[active], rz_make_int(payload));
            check_boundary(work, leaves, &counts, expected_live, payload, "active input", payload, true);
        }
    } else {
        bool dense = work->scenario == DENSE;
        for (int64_t payload = 1; payload <= work->iterations; ++payload) {
            rz_step(work->tick, rz_make_int(payload));
            check_boundary(work, leaves, &counts, expected_live, payload, "tick",
                           dense ? 2 * payload : 0, dense);
        }
    }
#ifdef BENCH_PROFILE
    profile_active = false;
#endif
    counts.allocs = alloc_calls - initial_allocs;
    counts.frees = free_calls - initial_frees;
    return counts;
}
#endif

int main(int argc, char **argv)
{
    struct workload work = {0};
    uintmax_t width, iterations;
    if (argc != 5 || (strcmp(argv[1], "time") != 0 && strcmp(argv[1], "check") != 0)
        || !parse_scenario(argv[2], &work.scenario)
        || !parse_number(argv[3], MAX_WIDTH, &width) || (work.scenario != EMPTY && width == 0)
        || !parse_number(argv[4], MAX_ITERATIONS, &iterations)) {
        fprintf(stderr, "Usage: %s <time|check> <empty|idle|dense|churn> <width> <iterations>\n"
                        "Width must be 1..%d (0 is valid for empty); iterations must be 0..%d.\n",
                argv[0], MAX_WIDTH, MAX_ITERATIONS);
        return EXIT_FAILURE;
    }
    bool checked = strcmp(argv[1], "check") == 0;
#ifndef BENCH_COUNTS
    if (checked) {
        fprintf(stderr, "check mode requires a build with -DBENCH_COUNTS\n");
        return EXIT_FAILURE;
    }
#endif
    work.width = (size_t)width;
    work.iterations = (int64_t)iterations;
    int64_t steps = work.iterations * (work.scenario == CHURN ? 3 : 1);
    const char *scenario = scenario_names[work.scenario];

    if (rz_compiled_main() != 0) {
        fprintf(stderr, "%s iteration 0: compiled workload entry returned nonzero\n", scenario);
        return EXIT_FAILURE;
    }
    rz_box_t roots = setup(&work);
    if (rz_global_output_signals->count != 0 || rz_global_port_output_signals->count != 0) {
        fprintf(stderr, "%s iteration 0: expected empty output registries\n", scenario);
        return EXIT_FAILURE;
    }
    /* The list owns these signals until teardown. */
    rz_signal_t *leaves[MAX_WIDTH];
    if (work.scenario != EMPTY) {
        read_leaves(&work, roots, leaves);
    }

    uint64_t elapsed = 0;
#ifdef BENCH_COUNTS
    struct counts counts;
    if (checked) {
        counts = run_checked(&work, leaves);
    } else
#endif
    {
        elapsed = run_timed(&work);
    }

    rz_refcount_dec_box(roots);
    size_t live_post_teardown = rz_heap_size;
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    if (live_post_teardown != 0) {
        fprintf(stderr, "%s iteration %" PRId64 " (teardown): expected 0 live signals, got %zu\n",
                scenario, work.iterations, live_post_teardown);
        return EXIT_FAILURE;
    }

    printf("%s,%s,%zu,%" PRId64 ",%" PRId64, argv[1], scenario, work.width, work.iterations, steps);
#ifdef BENCH_COUNTS
    if (checked) {
#ifdef BENCH_PROFILE
        print_allocation_sites();
#endif
        printf(",,%" PRIu64 ",%zu,%zu,%zu,%" PRIu64 ",%" PRIu64 "\n",
               counts.updates, counts.live_initial, counts.live_max, live_post_teardown,
               counts.allocs, counts.frees);
        return EXIT_SUCCESS;
    }
#endif
    printf(",%" PRIu64 ",,,,,,\n", elapsed);
    return EXIT_SUCCESS;
}

// Native driver for the actual spreadsheet host, not a duplicate engine.
#define _POSIX_C_SOURCE 200809L
#include <inttypes.h>
#include <time.h>
#include "frontier-counted-host.c"
#define FRONTIER_FIELDS 71
static void print_frontier_stats(void) {
    const uint32_t *data = sheet_frontier_stats_data();
    printf("[");
    for (unsigned i = 0; i < FRONTIER_FIELDS; ++i)
        printf("%s%" PRIu64, i ? "," : "", ((uint64_t)data[2*i+1] << 32) | data[2*i]);
    printf("]");
}


#define CHECK(expr) do { if (!(expr)) { fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #expr); exit(1); } } while (0)
typedef struct {
    int32_t count, effective;
    int32_t edits[MAX_ACTIONS * ACTION_WIDTH];
    int32_t *expected;
} batch_t;
static int32_t rows;
static size_t words;

static void read_words(int32_t *dest, size_t count) {
    CHECK(fread(dest, sizeof(*dest), count, stdin) == count);
}
static int32_t read_word(void) {
    int32_t value;
    read_words(&value, 1);
    return value;
}
static int32_t *read_cells(void) {
    int32_t *cells = malloc(words * sizeof(*cells));
    CHECK(cells);
    read_words(cells, words);
    return cells;
}
static batch_t *read_batches(int32_t count) {
    CHECK(count >= 0);
    batch_t *batches = calloc((size_t)count, sizeof(*batches));
    CHECK(!count || batches);
    for (int32_t i = 0; i < count; ++i) {
        batch_t *b = &batches[i];
        b->count = read_word();
        b->effective = read_word();
        CHECK(b->count >= 0 && b->count <= MAX_ACTIONS);
        read_words(b->edits, (size_t)b->count * ACTION_WIDTH);
        b->expected = read_cells();
    }
    return batches;
}
static void free_batches(batch_t *batches, int32_t count) {
    for (int32_t i = 0; i < count; ++i) free(batches[i].expected);
    free(batches);
}
static void check_cells(const int32_t *expected) {
    const int32_t *actual = sheet_collect(0, rows);
    CHECK(actual && !memcmp(actual, expected, words * sizeof(*actual)));
}
static uint64_t now_ns(void) {
    struct timespec t;
    CHECK(clock_gettime(CLOCK_MONOTONIC, &t) == 0);
    return (uint64_t)t.tv_sec * UINT64_C(1000000000) + t.tv_nsec;
}
static uint64_t apply_batch(const batch_t *batch, bool timed) {
    // Packing and correctness checks are outside the interval.
    memcpy(sheet_tx_data(), batch->edits, (size_t)batch->count * ACTION_WIDTH * sizeof(int32_t));
    uint64_t before = timed ? now_ns() : 0;
    int32_t effective = sheet_apply(batch->count);
    uint64_t elapsed = timed ? now_ns() - before : 0;
    CHECK(effective == batch->effective);
    return elapsed;
}
#ifdef SHEET_PROFILE
static void profile_array(const uint64_t *values, size_t count) {
    printf("[");
    for (size_t i = 0; i < count; ++i) printf("%s%" PRIu64, i ? "," : "", values[i]);
    printf("]");
}
static void profile_snapshot(const char *name) {
    printf("\"%s\":{\"metrics\":", name);
    profile_array(sheet_profile_metrics(), sizeof(dp) / sizeof(uint64_t));
    printf(",\"hits\":"); profile_array(sheet_profile_hits(), SITE_COUNT);
    printf(",\"mallocs\":"); profile_array(sheet_profile_mallocs(), SITE_COUNT);
    printf(",\"bytes\":"); profile_array(sheet_profile_bytes(), SITE_COUNT);
    printf(",\"stats\":[");
    int32_t *stats = sheet_stats_data();
    for (int i = 0; i < STAT_COUNT; ++i) printf("%s%d", i ? "," : "", stats[i]);
    printf("]}");
}
#endif
static void dispose_checked(void) {
    sheet_dispose();
    int32_t *stats = sheet_stats_data();
    CHECK(stats[LIVE_NODES] == 0 && stats[ATTACHMENTS] == 0);
#ifdef SHEET_INSTRUMENT
    CHECK(sheet_scheduler_stats_data()[5] == 0);
#endif
}
int main(int argc, char **argv) {
    CHECK(argc == 2);
    bool verify = !strcmp(argv[1], "verify");
    int samples = verify ? 0 : atoi(argv[1]);
    CHECK(verify || (samples >= 1 && samples <= 101));
#ifdef SHEET_INSTRUMENT
    CHECK(verify); // Counted binaries must never be timed.
#endif
    uint16_t endian = 1;
    CHECK(*(uint8_t *)&endian == 1);
    rows = read_word();
    CHECK(rows > 0 && rows <= MAX_ROWS);
    words = (size_t)rows * COLUMN_COUNT;
    int32_t n = read_word();
    CHECK(n > 0);
    int32_t *initial = read_cells();
    batch_t *trace = read_batches(n);
    int32_t r = read_word();
    batch_t *reset = read_batches(r);
    CHECK(fgetc(stdin) == EOF);
    CHECK(sheet_start(rows));
    check_cells(initial);
    printf("{\"scheduler\":%d,\"flags\":%d,", sheet_scheduler_mode(), sheet_experiment_flags());
    if (verify) {
        printf("\"runtimeStats\":[");
        print_frontier_stats();
#ifdef SHEET_PROFILE
        profile_snapshot("before");
        printf(",");
#endif
        for (int32_t i = 0; i < n; ++i) {
            apply_batch(&trace[i], false);
            check_cells(trace[i].expected);
            printf(",");
            print_frontier_stats();
        }
#ifdef SHEET_PROFILE
        profile_snapshot("after");
        printf(",");
#endif
        printf("],\"verifiedResetRuntimeStats\":[");
        print_frontier_stats();
        for (int32_t i = 0; i < r; ++i) {
            apply_batch(&reset[i], false);
            check_cells(reset[i].expected);
            printf(",");
            print_frontier_stats();
        }
        check_cells(initial);
        printf("],");
        printf("\"verifiedBatches\":%d,\"verifiedResetBatches\":%d", n, r);
    } else {
        printf("\"samples\":[");
        uint64_t *batch_ns = calloc((size_t)n, sizeof(*batch_ns));
        CHECK(batch_ns);
        for (int i = 0; i < 3 + samples; ++i) {
            check_cells(initial);
            uint64_t total = 0;
            for (int32_t j = 0; j < n; ++j) {
                batch_ns[j] = apply_batch(&trace[j], i >= 3);
                total += batch_ns[j];
            }
            check_cells(trace[n-1].expected);
            for (int32_t j = 0; j < r; ++j) apply_batch(&reset[j], false);
            if (i >= 3) {
                printf("%s{\"coreNs\":%" PRIu64 ",\"batchNs\":[", i == 3 ? "" : ",", total);
                for (int32_t j = 0; j < n; ++j) printf("%s%" PRIu64, j ? "," : "", batch_ns[j]);
                printf("]}");
            }
        }
        free(batch_ns);
        check_cells(initial);
        printf("]");
    }
    dispose_checked();
    printf(",\"disposedRuntimeStats\":");
    print_frontier_stats();
#ifdef SHEET_PROFILE
    printf(",");
    profile_snapshot("afterDispose");
#endif
    printf(",\"disposed\":true}\n");
    free_batches(trace, n);
    free_batches(reset, r);
    free(initial);
    return 0;
}

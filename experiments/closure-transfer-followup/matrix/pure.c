/* Repeat compiler-generated probes; compare every result to independent strings. */
#include "corpus.h"
#include "expected.h"
#ifndef DP_PROFILE
#include <time.h>
static uint64_t now_ns(void) {
    struct timespec ts;
    assert(clock_gettime(CLOCK_MONOTONIC, &ts) == 0);
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}
#endif
int main(void) {
    corpus_begin();
    corpus_snapshot("setup");
#ifndef DP_PROFILE
    uint64_t start = now_ns();
#endif
    for (unsigned rep = 0; rep < 4096; ++rep)
        for (unsigned i = 0; i < 8; ++i) {
            rz_box_t result = rz_call(rizz_probe, 1, (rz_box_t[]){rz_make_int(i)});
            assert(strcmp(rz_string_data(result), expected[i]) == 0);
            rz_refcount_dec_box(result);
        }
#ifndef DP_PROFILE
    uint64_t elapsed = now_ns() - start;
#endif
    corpus_snapshot("events");
    corpus_end();
#ifdef DP_PROFILE
    puts("ok");
#else
    printf("%" PRIu64 "\n", elapsed);
#endif
    return 0;
}

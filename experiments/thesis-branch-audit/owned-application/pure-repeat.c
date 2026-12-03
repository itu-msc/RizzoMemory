/* Repeated real generated probe, with each result checked independently. */
#include "corpus.h"
#include <string.h>
#include <time.h>
#include "expected.h"

static uint64_t clock_ns(void) {
    struct timespec ts;
    assert(clock_gettime(CLOCK_MONOTONIC, &ts) == 0);
    return (uint64_t)ts.tv_sec * 1000000000u + ts.tv_nsec;
}

int main(void) {
    corpus_begin();
    uint64_t start = clock_ns();
    for (unsigned rep = 0; rep < 4096; ++rep) {
        for (unsigned i = 0; i < 8; ++i) {
            rz_box_t v = rz_call(rizz_probe, 1, (rz_box_t[]){rz_make_int(i)});
            assert(strcmp(rz_string_data(v), expected[i]) == 0);
            rz_refcount_dec_box(v);
        }
    }
    uint64_t elapsed = clock_ns() - start;
    corpus_end();
    printf("%" PRIu64 "\n", elapsed);
}

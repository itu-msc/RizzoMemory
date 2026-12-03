/* Host adapted from the reviewed pure fixture. */
#include "corpus.h"

int main(void) {
    corpus_begin();
    corpus_snapshot("setup");
    for (int i = 0; i < 8; ++i) {
        rz_box_t result = rz_call(rizz_probe, 1, (rz_box_t[]){rz_make_int(i)});
        puts(rz_string_data(result));
        rz_refcount_dec_box(result);
    }
    corpus_snapshot("events");
    corpus_end();
    return 0;
}

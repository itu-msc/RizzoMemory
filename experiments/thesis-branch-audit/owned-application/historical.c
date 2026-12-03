#include <assert.h>
#include <stdio.h>
#define main fixture_generated_main
#include "model.c"
#undef main

int main(void) {
    rz_heap_init();
    rz_box_t root=rz_call(rizz_start,2,(rz_box_t[]){rz_make_channel(7),rz_make_int(3)});
    rz_signal_t *sig=(rz_signal_t*)rz_unbox_ptr(root);
    puts(rz_string_data(sig->head));
    for (int i=1;i<=8;i++) {
        rz_heap_update(7,rz_make_int(i));
        puts(rz_string_data(sig->head));
        assert(rz_heap_size==1);
    }
    rz_refcount_dec_box(root);
    assert(rz_heap_size==0);
#ifdef DP_PROFILE
    assert(dp.live_requested_bytes==0);
    assert(dp.malloc_calls==dp.free_calls);
    assert(dp.pap_alloc==dp.pap_free);
    fputs("@resource ",stdout); dp_print(); puts("");
#endif
    return 0;
}

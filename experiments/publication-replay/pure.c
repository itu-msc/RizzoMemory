// Adapted from the pure_list and verify_string_list routines in the
// consolidated driver. Use the same 64 allocated strings and 256 reversals.
#define DP_DRIVER_MAIN replay_reactive_main
#include "reactive.c"

static void verify_string_list(rz_box_t xs, unsigned n, bool reversed) {
    for (unsigned i = 0; i < n; ++i) {
        rz_object_t *obj = rz_unbox_ptr(xs);
        require(rz_object_tag(obj) == RZ_TAG_LIST_CONS, "list cons");
        unsigned value = reversed ? n - i - 1 : i;
        char text[32]; snprintf(text, sizeof text, "item-%u", value);
        require(!strcmp(rz_string_data(rz_object_get_field(obj,0)), text), "list value");
        mix(value);
        xs = rz_object_get_field(obj,1);
    }
    require(rz_object_tag(rz_unbox_ptr(xs)) == RZ_TAG_LIST_NIL, "list nil");
}

int main(int argc, char **argv) {
    require(argc == 2 && (!strcmp(argv[1], "unique") || !strcmp(argv[1], "shared")), "usage: pure unique|shared");
    bool shared = !strcmp(argv[1], "shared");
    const unsigned n = 64, events = 256;
    rz_init_rizzo();
    rz_box_t root = rz_make_ptr(rz_ctor(RZ_TAG_LIST_NIL, 0, NULL));
    for (unsigned i = n; i > 0; --i) {
        char text[32]; snprintf(text, sizeof text, "item-%u", i - 1);
        root = rz_make_ptr(rz_ctor_var(RZ_TAG_LIST_CONS, 2, rz_make_string_len(text, strlen(text)), root));
    }
    printf("{\"kind\":\"%s\",\"length\":%u,\"events\":%u", argv[1], n, events);
#ifndef REPLAY_VERIFY_ONLY
    printf(",\"call_ns\":[");
#endif
    for (unsigned i = 0; i < events; ++i) {
        if (shared) rz_refcount_inc_box(root);
#ifndef REPLAY_VERIFY_ONLY
        uint64_t start = now_ns();
#endif
        rz_box_t result = rz_call(rizz_eval_reverse, 1, (rz_box_t[]){root});
#ifndef REPLAY_VERIFY_ONLY
        uint64_t elapsed = now_ns() - start;
        printf("%s%" PRIu64, i ? "," : "", elapsed);
#endif
        verify_string_list(result, n, shared || i % 2 == 0);
        if (shared) { verify_string_list(root, n, false); rz_refcount_dec_box(result); }
        else root = result;
    }
#ifndef REPLAY_VERIFY_ONLY
    printf("]");
#endif
    rz_refcount_dec_box(root);
    require(rz_heap_size == 0, "empty heap");
    rz_heap_init();
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    printf(",\"digest\":\"%016" PRIx64 "\"}\n", digest);
    return 0;
}

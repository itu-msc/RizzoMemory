/* All program objects originate from compiled Rizzo or typed host values. */
#include <stdint.h>
static uint64_t fusion_hits;
#define RZ_HEAP_DELAY_FUSION_HIT() (++fusion_hits)
#define main generated_main
#include "model.c"
#undef main

#include <assert.h>
#include <inttypes.h>

#define I(x) rz_make_int(x)
#define CALL(fn, ...) rz_call(rizz_##fn, sizeof((rz_box_t[]){__VA_ARGS__})/sizeof(rz_box_t), (rz_box_t[]){__VA_ARGS__})

static rz_box_t retain(rz_box_t b) { rz_refcount_inc_box(b); return b; }
static rz_object_t *object(rz_box_t b) {
    assert(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b));
    return rz_unbox_ptr(b);
}
static rz_box_t field(rz_box_t b, unsigned i) {
    assert(rz_object_tag(object(b)) == 0 && object(b)->header.num_fields == 2);
    return rz_object_get_field(object(b), i);
}
static rz_signal_t *signal(rz_box_t b, bool updated) {
    assert(rz_object_get_type(object(b)) == RZ_SIGNAL);
    rz_signal_t *s = (rz_signal_t *)object(b);
    assert(rz_signal_updated(s) == updated);
    return s;
}
static int64_t integer(rz_box_t b) {
    assert(b.kind == RZ_BOX_INT);
    return rz_unbox_int(b);
}
static int equality(rz_box_t a, rz_box_t b) {
    rz_box_t v = CALL(sc_equal, a, b);
    int yes = object(v) == rz_bool_ctor(true);
    assert(yes || object(v) == rz_bool_ctor(false));
    rz_refcount_dec_box(v);
    return yes;
}
static void heap_integrity(bool empty) {
    size_t count = 0;
    rz_signal_t *prev = &rz_heap_head;
    for (rz_signal_t *s = prev->next; s != &rz_heap_tail; s = s->next) {
        assert(s && s->prev == prev && count < rz_heap_size);
        prev = s;
        count++;
    }
    assert(rz_heap_tail.prev == prev && count == rz_heap_size);
    if (empty) {
        assert(!count && rz_heap_stats.live_edges == 0);
    }
}

typedef struct scenario {
    int64_t a, b, m;
    int64_t inputs[8];
} scenario_t;
static const scenario_t scenarios[] = {
    {0, 0, 1, {INT64_MIN, INT64_MAX, INT64_MIN, 0, -1, 1, 0, INT64_MAX}},
    {1, 1, -1, {INT64_MIN+1, INT64_MAX-1, -1, 0, 1, 1, -17, 23}},
    {-7, -5, 3, {-100, 100, 0, -1, 1, -123456789, 0, 123456789}},
    {8, -9, 0, {0, -9, 9, 0, -2, 2, -10000000000LL, 10000000000LL}},
    {INT64_MIN, INT64_MAX, INT64_MIN, {0, 1, 0, 1, 1, 0, 1, 0}},
    {INT64_MAX, INT64_MIN, 0, {-1, INT64_MIN, -2, -17, INT64_MIN+1, -1, -1, -23}},
};

static void observe(rz_box_t root, int trial, int tick, bool updated) {
    rz_box_t values[8], sigs[8];
    for (unsigned i = 0; i < 8; i++) {
        sigs[i] = field(root, 0);
        root = field(root, 1);
        values[i] = signal(sigs[i], updated)->head;
        for (unsigned j = 0; j < i; j++) assert(object(sigs[j]) != object(sigs[i]));
    }
    /* Use the independently retained, ordinary callback through compiled generic apply. */
    assert(rz_object_get_type(object(root)) == RZ_PARTIAL_APP);
    rz_box_t applied = CALL(sc_apply, retain(root), values[0]);
    printf("case %d tick %d updated %d", trial, tick, updated);
    for (unsigned i = 0; i < 8; i++) {
        if (i == 6) {
            printf(" %.*s", (int)rz_string_byte_length(values[i]), rz_string_data(values[i]));
        } else {
            printf(" %" PRId64, integer(values[i]));
        }
    }
    printf(" %" PRId64 " eq %d%d%d%d\n", integer(applied),
        equality(values[1], values[4]), equality(values[4], values[5]),
        equality(values[1], values[2]), equality(values[3], values[0]));
    rz_refcount_dec_box(applied);
    heap_integrity(false);
}

int main(void) {
    rz_init_rizzo();
    for (unsigned trial = 0; trial < sizeof(scenarios)/sizeof(*scenarios); trial++) {
        const scenario_t *s = &scenarios[trial];
        rz_channel_t input = rz_channel_alloc(), idle = rz_channel_alloc();
        rz_box_t label = rz_make_string_len("managed", 7);
        rz_box_t root = CALL(sc_setup, rz_make_channel(input), I(s->inputs[0]),
            I(s->a), I(s->b), I(s->m), retain(label));
        rz_box_t callback = root;
        for (unsigned i = 0; i < 8; i++) callback = field(callback, 1);
        retain(callback);
        observe(root, trial, 0, false);
        int tick = 0;
        for (unsigned j = 1; j < 8; j++) {
            rz_step(input, I(s->inputs[j]));
            observe(root, trial, ++tick, true);
            uint64_t before_idle = fusion_hits;
            rz_step(idle, I(42));
            assert(fusion_hits == before_idle);
            observe(root, trial, ++tick, false);
        }
        rz_refcount_dec_box(root);
        heap_integrity(true);
        assert(object(label)->header.refcount == 1);
        assert(rz_string_byte_length(label) == 7 && !memcmp(rz_string_data(label), "managed", 7));
        rz_refcount_dec_box(label);
        assert(object(callback)->header.refcount == 1);
        rz_box_t applied = CALL(sc_apply, callback, I(s->inputs[0]));
        printf("escaped %u %" PRId64 "\n", trial, integer(applied));
        rz_refcount_dec_box(applied);
    }
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    heap_integrity(true);
    rz_heap_init();
    puts("retired heap=0 edges=0");
    printf("fusion hits=%" PRIu64 "\n", fusion_hits);
    return 0;
}

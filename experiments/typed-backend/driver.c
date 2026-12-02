/* Native semantic oracle for the unmodified generated model.c.
 * Repetition is explicit; no clock is read unless the Python runner requests timing.
 */
#define main generated_main
#include "model.c"
#undef main
#include <limits.h>
#include <time.h>

static void require(bool ok, const char *what) {
    if (!ok) { fprintf(stderr, "oracle failed: %s\n", what); exit(1); }
}

static uint64_t digest = UINT64_C(14695981039346656037);
static void mix(uint64_t v) { digest = (digest ^ v) * UINT64_C(1099511628211); }
static void check_int(rz_box_t b, int64_t v) {
    require(b.kind == RZ_BOX_INT && rz_unbox_int(b) == v, "integer");
    mix((uint64_t)v);
}
static void check_label(rz_box_t b) {
    require(rz_string_byte_length(b) == 7 && !memcmp(rz_string_data(b), "reading", 7), "label");
    mix(7);
}
static rz_box_t field(rz_box_t b, unsigned n) {
    require(b.kind == RZ_BOX_PTR && rz_unbox_ptr(b)->header.num_fields == 2, "pair");
    require(rz_object_tag(rz_unbox_ptr(b)) == 0, "pair tag");
    return rz_object_get_field(rz_unbox_ptr(b), n);
}
static int64_t input_x(unsigned i) { return (int64_t)(i % 127) - 63; }
static int64_t input_y(unsigned i) { return (int64_t)((i * UINT64_C(31)) % 89) - 44; }
static int64_t expect_chain(int64_t x, int64_t y) { return 16*x-5*y; }
static int64_t expect_direct(int64_t x, int64_t y) { return 10*x+2*y; }
static int64_t expect_wide(int64_t x, int64_t y) {
    return 2*x*y + 12*x + 9*y + 20;
}
static void pure(const char *name, unsigned i) {
    int64_t x = input_x(i);
    int64_t y = input_y(i);
    if (!strcmp(name, "mixed")) {
        for (unsigned shared = 0; shared <= 1; ++shared) {
            rz_box_t label = rz_make_string_len("reading", 7);
            rz_box_t reading = rz_make_ptr(rz_ctor_var(0,2,rz_make_int(x),label));
            if (shared) rz_refcount_inc_box(reading);
            rz_box_t out = rz_call(rizz_tb_mixed, 2, (rz_box_t[]){reading,rz_make_int(y)});
            check_int(field(out,0), 3*x+y);
            check_label(field(out,1));
            if (shared) {
                check_int(field(reading,0), x);
                check_label(field(reading,1));
                rz_refcount_dec_box(reading);
            }
            rz_refcount_dec_box(out);
        }
        return;
    }
    if (!strcmp(name, "poly-box")) {
        rz_box_t label = rz_make_string_len("reading", 7);
        rz_box_t out = rz_call(rizz_tb_poly_box, 1, &label);
        check_label(out);
        rz_refcount_dec_box(out);
        check_label(label); /* borrowed argument remains valid */
        rz_refcount_dec_box(label);
        return;
    }
    rz_fun *fn;
    int64_t expected;
    if (!strcmp(name,"chain")) { fn = rizz_tb_chain; expected = expect_chain(x,y); }
    else if (!strcmp(name,"direct")) { fn = rizz_tb_direct; expected = expect_direct(x,y); }
    else if (!strcmp(name,"recursive")) {
        fn = rizz_tb_recursive;
        x = x % 33;
        expected = y;
        for (int64_t j = 1; j <= x; ++j) expected += 3*j;
    }
    else if (!strcmp(name,"wide")) {
        fn = rizz_tb_wide_call;
        expected = expect_wide(x,y);
    }
    else if (!strcmp(name,"closure")) { fn = rizz_tb_closure; expected = 3*x+y; }
    else if (!strcmp(name,"poly")) { fn = rizz_tb_poly; expected = x+y; }
    else { require(false,"case"); return; }
    rz_box_t out = rz_call(fn, 2, (rz_box_t[]){rz_make_int(x),rz_make_int(y)});
    check_int(out,expected);
    rz_refcount_dec_box(out);
}
/* Prepare varying boxed inputs before the clock. Select an opaque runtime
 * call target once, so GCC cannot specialize the loop to a known function.
 * Store every result and validate it outside the measured interval.
 */
static uint64_t monotonic_ns(void) {
    struct timespec t;
    require(clock_gettime(CLOCK_MONOTONIC, &t) == 0, "monotonic clock");
    return (uint64_t)t.tv_sec * UINT64_C(1000000000) + (uint64_t)t.tv_nsec;
}
__attribute__((noinline))
static uint64_t kernel(const char *name, unsigned n, bool timed) {
    rz_fun *volatile selected;
    int64_t (*expected)(int64_t, int64_t);
    if (!strcmp(name,"chain")) { selected = rizz_tb_chain; expected = expect_chain; }
    else if (!strcmp(name,"direct")) { selected = rizz_tb_direct; expected = expect_direct; }
    else if (!strcmp(name,"wide")) { selected = rizz_tb_wide_call; expected = expect_wide; }
    else { require(false,"kernel case"); return 0; }
    rz_fun *fn = selected;
    rz_box_t (*inputs)[2] = calloc(n, sizeof *inputs);
    require(n <= SIZE_MAX / sizeof(rz_box_t), "kernel output size");
    rz_box_t *outputs = malloc(n * sizeof *outputs);
    require(inputs && outputs, "kernel arrays");
    for (unsigned i=0;i<n;++i) {
        inputs[i][0] = rz_make_int(input_x(i));
        inputs[i][1] = rz_make_int(input_y(i));
    }
    /* Volatile stores touch output pages before timing, even when GCC
     * would otherwise replace malloc and memset with lazy calloc.
     * Compiler barriers keep loop accesses between clock reads. */
    for (unsigned i=0;i<n;++i) ((volatile rz_box_t*)outputs)[i] = rz_make_int(0);
    __asm__ volatile("" ::: "memory");
    uint64_t start = timed ? monotonic_ns() : 0;
    __asm__ volatile("" ::: "memory");
    for (unsigned i=0;i<n;++i) outputs[i] = rz_call(fn, 2, inputs[i]);
    __asm__ volatile("" ::: "memory");
    uint64_t end = timed ? monotonic_ns() : 0;
    for (unsigned i=0;i<n;++i) {
        check_int(outputs[i], expected(input_x(i),input_y(i)));
        rz_refcount_dec_box(outputs[i]);
    }
    free(outputs);
    free(inputs);
    return end-start;
}
static void check_signal(rz_box_t b, int64_t v, bool updated) {
    require(b.kind == RZ_BOX_PTR && rz_object_get_type(rz_unbox_ptr(b)) == RZ_SIGNAL,"signal");
    rz_signal_t *s = (rz_signal_t*)rz_unbox_ptr(b);
    require(rz_signal_updated(s) == updated,"updated");
    mix(updated);
    check_int(s->head,v);
}
static void check_reactive(rz_box_t root, int64_t x, bool updated) {
    check_signal(field(root,0),x,updated);
    check_signal(field(field(root,1),0),3*x+7,updated);
    check_signal(field(field(root,1),1),16*(3*x+7)-10,updated);
}
static void reactive(unsigned steps) {
    rz_channel_t input = rz_channel_alloc(), idle = rz_channel_alloc();
    rz_box_t arg = rz_make_channel(input);
    rz_box_t root = rz_call(rizz_tb_reactive,1,&arg);
    int64_t x = 0;
    check_reactive(root,x,false);
    for (unsigned i=0;i<steps;++i) {
        bool changed = i % 7 != 6;
        int64_t v = (int64_t)(i/2 % 43)-21; /* also repeated values */
        if (changed) x=v;
        rz_step(changed ? input : idle,rz_make_int(v));
        check_reactive(root,x,changed);
    }
    rz_refcount_dec_box(root);
    require(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail &&
            rz_heap_tail.prev == &rz_heap_head,"empty signal heap");
}
int main(int argc, char **argv) {
    require(argc == 3 || (argc == 4 && (!strcmp(argv[3],"kernel") || !strcmp(argv[3],"kernel-check"))),
            "usage: oracle case iterations [kernel|kernel-check]");
    char *end;
    errno = 0;
    unsigned long count = strtoul(argv[2],&end,10);
    require(!errno && *end == '\0' && count > 0 && count <= UINT_MAX,"iterations");
    unsigned n = (unsigned)count;
    rz_init_rizzo();
    uint64_t ns = 0;
    if (argc == 4) ns = kernel(argv[1],n,!strcmp(argv[3],"kernel"));
    else if (!strcmp(argv[1],"reactive")) reactive(n);
    else for (unsigned i=0;i<n;++i) pure(argv[1],i);
    free(rz_global_output_signals);
    free(rz_global_port_output_signals);
    if (argc == 4) printf("%u %016" PRIx64 " %" PRIu64 "\n", n, digest, ns);
    else printf("%016" PRIx64 "\n", digest);
    return 0;
}

/* The benchmark copies the unmodified baseline driver's native helpers
   (everything before main) into pure_oracles.h in its temporary directory. */
#include "pure_oracles.h"
#include <time.h>

struct sample {
    rz_box_t args[2], result;
};

static uint64_t now_ns(void) {
    struct timespec ts;
    require(clock_gettime(CLOCK_MONOTONIC, &ts) == 0, "clock");
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}

int main(int argc, char **argv) {
    require(argc == 5, "usage: driver case unique|shared iterations batch");
    const char *kind = argv[1];
    bool shared = !strcmp(argv[2], "shared");
    require(shared || !strcmp(argv[2], "unique"), "sharing mode");
    bool ints = !strcmp(kind, "map-int");
    bool map = ints || !strcmp(kind, "map");
    bool append = !strcmp(kind, "append");
    bool reverse = !strcmp(kind, "reverse");
    bool is_tree = !strcmp(kind, "tree");
    bool tuple = !strcmp(kind, "tuple");
    bool borrowed = !strcmp(kind, "borrow-swap");
    require(map || append || reverse || is_tree || tuple || borrowed || !strcmp(kind, "record"), "case");
    const unsigned n = 64, depth = 5;
    unsigned iterations = atoi(argv[3]), batch = atoi(argv[4]);
    require(iterations && batch, "positive iterations and batch");
    struct sample *samples = calloc(batch, sizeof(*samples));
    require(samples != NULL, "samples allocation");
    rz_fun *fn = ints ? rizz_pc_map_int : map ? rizz_pc_map : append ? rizz_pc_append : reverse ? rizz_pc_reverse :
                 is_tree ? rizz_pc_tree : tuple ? rizz_pc_tuple : borrowed ? rizz_pc_borrow_then_swap : rizz_pc_record;
    uint64_t elapsed_ns = 0, expected_digest = 0;
    for (unsigned done = 0; done < iterations;) {
        unsigned count = iterations - done < batch ? iterations - done : batch;
        for (unsigned i = 0; i < count; ++i) {
            rz_box_t *args = samples[i].args;
            args[0] = map || append || reverse ? list(0,n,ints) : is_tree ? tree(depth,0) :
                      ctor(0,2,(rz_box_t[]){str(4),str(9)});
            if (append) args[1] = list(n,n,false);
            if (shared) rz_refcount_inc_box(args[0]);
        }
        uint64_t start = now_ns();
        for (unsigned i = 0; i < count; ++i)
            samples[i].result = rz_call(fn, append ? 2 : 1, samples[i].args);
        elapsed_ns += now_ns() - start;
        for (unsigned i = 0; i < count; ++i) {
            rz_box_t *args = samples[i].args, result = samples[i].result;
            digest = UINT64_C(14695981039346656037);
            /* Same independent result and retained-input checks as driver.c. */
            if (append) check_list(result,0,2*n,false,false,false);
            else if (map || reverse) check_list(result,0,n,reverse,map,ints);
            else if (is_tree) check_tree(result,depth,0,true);
            else if (borrowed) {
                shape(result,0,2); check_pair(field(result,0),9,4);
                require(rz_object_tag(rz_unbox_ptr(field(result,1))) == RZ_TAG_BOOL_FALSE, "borrowed equality");
            } else check_pair(result,9,4);
            if (shared) {
                if (map || reverse || append) check_list(args[0],0,n,false,false,ints);
                else if (is_tree) check_tree(args[0],depth,0,false);
                else check_pair(args[0],4,9);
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
        done += count;
    }
    free(samples);
    printf("{\"iterations\":%u,\"transform_ns\":%" PRIu64 ",\"digest\":\"%016" PRIx64 "\"}\n",
           iterations, elapsed_ns, expected_digest);
}

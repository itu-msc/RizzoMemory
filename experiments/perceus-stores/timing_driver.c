/* Copied from the independent count driver by bench.py, without its main. */
#include "store_oracles.h"
#include <time.h>

struct sample {
    rz_box_t args[3], out;
};

static uint64_t now_ns(void) {
    struct timespec ts;
    require(clock_gettime(CLOCK_MONOTONIC, &ts) == 0, "clock");
    return (uint64_t)ts.tv_sec * UINT64_C(1000000000) + ts.tv_nsec;
}

int main(int argc, char **argv) {
    require(argc == 5, "case unique|shared iterations batch");
    const char *kind = argv[1];
    bool shared = !strcmp(argv[2],"shared");
    require(shared || !strcmp(argv[2],"unique"), "sharing");
    bool ints = !strcmp(kind,"map-int"), map = ints || !strcmp(kind,"map");
    bool append = !strcmp(kind,"append"), reverse = !strcmp(kind,"reverse");
    bool path = !strcmp(kind,"path"), search = !strcmp(kind,"bst");
    require(map || append || reverse || path || search, "pure case");
    const unsigned n=64, depth=5, target=2;
    unsigned iterations = atoi(argv[3]), batch = atoi(argv[4]);
    require(iterations && batch, "positive iterations and batch");
    struct sample *samples = calloc(batch,sizeof(*samples));
    require(samples != NULL,"samples allocation");
    rz_fun *fn = ints ? rizz_pc_map_int : map ? rizz_pc_map : append ? rizz_pc_append :
        reverse ? rizz_pc_reverse : path ? rizz_store_leftmost : rizz_store_update;
    const unsigned arity = search ? 3 : append || path ? 2 : 1;
    uint64_t elapsed_ns = 0, expected_digest = 0;
    for (unsigned done = 0; done < iterations;) {
        unsigned count = iterations-done < batch ? iterations-done : batch;
        for (unsigned i=0; i<count; ++i) {
            rz_box_t *args = samples[i].args;
            if (path) { args[0] = path_tree(depth,0); args[1] = str(9999); }
            else if (search) { args[0] = bst(depth,0); args[1] = rz_make_int(target); args[2] = str(9999); }
            else {
                args[0] = list(0,n,ints);
                if (append) args[1] = list(n,n,false);
            }
            if (shared) rz_refcount_inc_box(args[0]);
        }
        uint64_t start = now_ns();
        for (unsigned i=0; i<count; ++i)
            samples[i].out = rz_call(fn,arity,samples[i].args);
        elapsed_ns += now_ns()-start;
        for (unsigned i=0; i<count; ++i) {
            rz_box_t *args = samples[i].args, out = samples[i].out;
            digest = UINT64_C(14695981039346656037);
            if (append) check_list(out,0,n*2,false,false,false);
            else if (map || reverse) check_list(out,0,n,reverse,map,ints);
            else if (path) check_path(out,depth,0,true);
            else if (search) check_bst(out,depth,0,target,true);
            if (shared) {
                if (map || reverse || append) check_list(args[0],0,n,false,false,ints);
                else if (path) check_path(args[0],depth,0,false);
                else if (search) check_bst(args[0],depth,0,target,false);
                rz_refcount_dec_box(args[0]);
            }
            if (append) { check_list(args[1],n,n,false,false,false); rz_refcount_dec_box(args[1]); }
            if (path) rz_refcount_dec_box(args[1]);
            if (search) rz_refcount_dec_box(args[2]);
            rz_refcount_dec_box(out);
            if (!done && !i) expected_digest = digest;
            require(digest == expected_digest,"repeat digest");
        }
        done += count;
    }
    free(samples);
    printf("{\"iterations\":%u,\"transform_ns\":%" PRIu64 ",\"digest\":\"%016" PRIx64 "\"}\n",
           iterations,elapsed_ns,expected_digest);
}

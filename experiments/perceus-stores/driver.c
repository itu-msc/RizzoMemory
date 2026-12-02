/* Reuses the prior independent list, string and shape oracles. */
#include "pure_oracles.h"

static rz_box_t path_tree(unsigned depth, unsigned start) {
    if (!depth) return ctor(0, 3, (rz_box_t[]){rz_make_int(start), str(start), str(1000+start)});
    unsigned half = 1u << (depth-1);
    return ctor(1, 5, (rz_box_t[]){path_tree(depth-1,start), rz_make_int(start+half),
        str(2000+start+half), str(3000+start+half), path_tree(depth-1,start+half)});
}
static void check_int(rz_box_t x, unsigned n) {
    require(x.kind == RZ_BOX_INT && x.as.i64 == n, "integer");
    mix(n);
}
static void check_path(rz_box_t x, unsigned depth, unsigned start, bool updated) {
    shape(x, depth ? 1 : 0, depth ? 5 : 3);
    if (!depth) {
        check_int(field(x,0),start);
        check_string(field(x,1),updated && start == 0 ? 9999 : start,false);
        check_string(field(x,2),1000+start,false);
    } else {
        unsigned half = 1u << (depth-1);
        check_path(field(x,0),depth-1,start,updated);
        check_int(field(x,1),start+half);
        check_string(field(x,2),2000+start+half,false);
        check_string(field(x,3),3000+start+half,false);
        check_path(field(x,4),depth-1,start+half,updated);
    }
}
static rz_box_t bst(unsigned depth, unsigned start) {
    if (!depth) return ctor(0,0,NULL);
    unsigned key = start + (1u << (depth-1)) - 1;
    return ctor(1,5,(rz_box_t[]){bst(depth-1,start),rz_make_int(key),str(key),
        str(1000+key),bst(depth-1,key+1)});
}
static void check_bst(rz_box_t x, unsigned depth, unsigned start, unsigned target, bool updated) {
    shape(x,depth ? 1 : 0,depth ? 5 : 0);
    if (!depth) return;
    unsigned key = start + (1u << (depth-1)) - 1;
    check_bst(field(x,0),depth-1,start,target,updated);
    check_int(field(x,1),key);
    check_string(field(x,2),updated && key == target ? 9999 : key,false);
    check_string(field(x,3),1000+key,false);
    check_bst(field(x,4),depth-1,key+1,target,updated);
}

int main(int argc, char **argv) {
    require(argc == 3, "case unique|shared");
    const char *kind = argv[1];
    bool shared = !strcmp(argv[2],"shared");
    require(shared || !strcmp(argv[2],"unique"), "sharing");
    bool ints = !strcmp(kind,"map-int"), map = ints || !strcmp(kind,"map");
    bool append = !strcmp(kind,"append"), reverse = !strcmp(kind,"reverse");
    bool path = !strcmp(kind,"path"), search = !strcmp(kind,"bst");
    bool from_signal = !strcmp(kind,"from-signal"), to_signal = !strcmp(kind,"to-signal");
    require(map || append || reverse || path || search || from_signal || to_signal, "case");
    const unsigned n=64, depth=5, target=2;
    rz_box_t args[3], out;
    rz_channel_t channel = 0;
    if (from_signal || to_signal) {
        rz_init_rizzo();
        channel = rz_channel_alloc();
        if (from_signal) {
            args[0] = rz_call(rizz_store_signal,1,(rz_box_t[]){rz_make_channel(channel)});
            rz_step(channel,str(123)); /* Allocated string rather than a literal. */
        } else {
            args[0] = ctor(0,5,(rz_box_t[]){rz_make_int(1),rz_make_int(2),rz_make_int(3),rz_make_int(4),rz_make_int(5)});
            args[1] = rz_make_channel(channel);
        }
    } else if (path) {
        args[0] = path_tree(depth,0); args[1] = str(9999);
    } else if (search) {
        args[0] = bst(depth,0); args[1] = rz_make_int(target); args[2] = str(9999);
    } else {
        args[0] = list(0,n,ints);
        if (append) args[1] = list(n,n,false);
    }
    if (shared) rz_refcount_inc_box(args[0]);
    pc_clear();
    rz_fun *fn = ints ? rizz_pc_map_int : map ? rizz_pc_map : append ? rizz_pc_append :
        reverse ? rizz_pc_reverse : path ? rizz_store_leftmost : search ? rizz_store_update :
        from_signal ? rizz_store_from_signal : rizz_scheduler_reuse;
    out = rz_call(fn,search ? 3 : append || path || to_signal ? 2 : 1,args);
    printf("{\"profile\":"); dp_print();
    if (append) check_list(out,0,n*2,false,false,false);
    else if (map || reverse) check_list(out,0,n,reverse,map,ints);
    else if (path) check_path(out,depth,0,true);
    else if (search) check_bst(out,depth,0,target,true);
    else if (from_signal) {
        shape(out,0,5);
        check_string(field(out,0),123,false);
        for (unsigned i=1;i<5;++i) {
            char expected[] = {(char)('a'+i),0};
            require(rz_box_is_string(field(out,i)) && !strcmp(rz_string_data(field(out,i)),expected),"signal record constant");
            mix((unsigned char)expected[0]);
        }
        require(rz_heap_size == (shared ? 1 : 0), "signal unlink");
    } else {
        require(out.kind == RZ_BOX_PTR && out.as.obj->header.obj_type == RZ_SIGNAL, "signal");
        check_int(((rz_signal_t*)out.as.obj)->head,15);
    }
    if (shared) {
        if (map || reverse || append) check_list(args[0],0,n,false,false,ints);
        else if (path) check_path(args[0],depth,0,false);
        else if (search) check_bst(args[0],depth,0,target,false);
        else if (from_signal) {
            require(args[0].as.obj->header.obj_type == RZ_SIGNAL,"retained signal");
            check_string(((rz_signal_t*)args[0].as.obj)->head,123,false);
        } else {
            shape(args[0],0,5);
            for (unsigned i=0;i<5;++i) check_int(field(args[0],i),i+1);
        }
        rz_refcount_dec_box(args[0]);
    }
    if (append) { check_list(args[1],n,n,false,false,false); rz_refcount_dec_box(args[1]); }
    if (path) rz_refcount_dec_box(args[1]); /* Borrowed payload. */
    if (search) rz_refcount_dec_box(args[2]);
    if (to_signal) {
        rz_step(channel,rz_make_int(47));
        check_int(((rz_signal_t*)out.as.obj)->head,47);
    }
    rz_refcount_dec_box(out);
    if (from_signal || to_signal) {
        require(rz_heap_size == 0 && rz_heap_head.next == &rz_heap_tail && rz_heap_tail.prev == &rz_heap_head,"empty heap");
        rz_heap_init();
        free(rz_global_output_signals); free(rz_global_port_output_signals);
    }
    printf(",\"digest\":\"%016" PRIx64 "\"}\n",digest);
}

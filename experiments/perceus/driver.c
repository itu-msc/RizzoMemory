/* Native construction and independent value oracle. Only transformations count. */
#define _POSIX_C_SOURCE 200809L
#include <assert.h>
#define main generated_main
#include "model.c"
#undef main
static uint64_t digest = UINT64_C(14695981039346656037);
static void mix(uint64_t v) { digest = (digest ^ v) * UINT64_C(1099511628211); }
static void require(bool ok, const char *s) {
    if (!ok) { fprintf(stderr, "failed: %s\n", s); exit(1); }
}
static rz_box_t ctor(int tag, int n, rz_box_t *fields) {
    return rz_make_ptr(rz_ctor(tag, n, fields));
}
static rz_box_t field(rz_box_t x, int i) {
    require(x.kind == RZ_BOX_PTR && x.as.obj && x.as.obj->header.obj_type == RZ_OBJECT, "object");
    return rz_object_get_field(x.as.obj, i);
}
static void shape(rz_box_t x, int tag, int n) {
    require(x.kind == RZ_BOX_PTR && x.as.obj && x.as.obj->header.obj_type == RZ_OBJECT &&
            x.as.obj->header.tag == tag && x.as.obj->header.num_fields == n, "shape");
}
static rz_box_t str(unsigned n) {
    char buf[40];
    int len = snprintf(buf, sizeof(buf), "s%u", n);
    return rz_make_string_len(buf, len);
}
static void check_string(rz_box_t x, unsigned n, bool mapped) {
    char buf[40]; snprintf(buf, sizeof(buf), "s%u%s", n, mapped ? "!" : "");
    require(rz_box_is_string(x) && !strcmp(rz_string_data(x), buf), "string");
    for (const char *p = buf; *p; ++p) mix((unsigned char)*p);
    mix(0);
}
static rz_box_t list(unsigned start, unsigned n, bool ints) {
    rz_box_t x = ctor(0, 0, NULL);
    for (unsigned i = n; i > 0; --i)
        x = ctor(1, 2, (rz_box_t[]){ints ? rz_make_int(start+i-1) : str(start+i-1), x});
    return x;
}
static void check_list(rz_box_t x, unsigned start, unsigned n, bool rev, bool mapped, bool ints) {
    for (unsigned i = 0; i < n; ++i) {
        shape(x, 1, 2);
        unsigned v = start + (rev ? n-1-i : i);
        rz_box_t a = field(x, 0);
        if (ints) { require(a.kind == RZ_BOX_INT && a.as.i64 == v + mapped, "int"); mix(a.as.i64); }
        else check_string(a, v, mapped);
        x = field(x, 1);
    }
    shape(x, 0, 0); mix(n);
}
static rz_box_t tree(unsigned depth, unsigned start) {
    if (!depth) return ctor(0, 1, (rz_box_t[]){str(start)});
    return ctor(1, 2, (rz_box_t[]){tree(depth-1, start), tree(depth-1, start+(1u<<(depth-1)))});
}
static void check_tree(rz_box_t x, unsigned depth, unsigned start, bool mapped) {
    if (!depth) { shape(x, 0, 1); check_string(field(x, 0), start, mapped); return; }
    shape(x, 1, 2);
    unsigned half = 1u << (depth-1);
    check_tree(field(x, 0), depth-1, start+(mapped ? half : 0), mapped);
    check_tree(field(x, 1), depth-1, start+(mapped ? 0 : half), mapped);
}
static void check_pair(rz_box_t x, unsigned a, unsigned b) {
    shape(x, 0, 2); check_string(field(x, 0), a, false); check_string(field(x, 1), b, false);
}
int main(int argc, char **argv) {
    require(argc == 3, "usage: driver case unique|shared");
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
    rz_box_t args[2];
    args[0] = map || append || reverse ? list(0,n,ints) : is_tree ? tree(depth,0) :
              ctor(0,2,(rz_box_t[]){str(4),str(9)});
    if (append) args[1] = list(n,n,false); // pc_append's second parameter is Borrowed.
    if (shared) rz_refcount_inc_box(args[0]);
    pc_clear();
    rz_fun *fn = ints ? rizz_pc_map_int : map ? rizz_pc_map : append ? rizz_pc_append : reverse ? rizz_pc_reverse :
                 is_tree ? rizz_pc_tree : tuple ? rizz_pc_tuple : borrowed ? rizz_pc_borrow_then_swap : rizz_pc_record;
    rz_box_t result = rz_call(fn, append ? 2 : 1, args);
    printf("{\"profile\":"); dp_print();
    // Verify results, then verify all retained inputs before releasing either.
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
    printf(",\"digest\":\"%016" PRIx64 "\"}\n", digest);
}

/* Native oracles for compiler-emitted code; use the runtime's actual entry. */
#define _POSIX_C_SOURCE 200809L
#include "rizzo.h"

#define CHECK(c) do { if (!(c)) { fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #c); exit(1); } } while (0)

#define main generated_main
#include "regression-generated.c"
#undef main

static rz_box_t call1(rz_fun *f, rz_box_t x) { return rz_call(f, 1, (rz_box_t[]){x}); }
static rz_box_t call2(rz_fun *f, rz_box_t x, rz_box_t y) { return rz_call(f, 2, (rz_box_t[]){x,y}); }
static rz_box_t str(const char *s) { return rz_make_string_len(s, strlen(s)); }
static rz_box_t ctor(int tag, int n, rz_box_t *fields) { return rz_make_ptr(rz_ctor(tag,n,fields)); }
static rz_box_t field(rz_box_t b, int i) { return rz_object_get_field(rz_unbox_ptr(b),i); }
static uintptr_t address(rz_box_t b) { return (uintptr_t)rz_unbox_ptr(b); }
static void refs(rz_box_t b, int n) { CHECK(rz_unbox_ptr(b)->header.refcount == n); }
static void integer(rz_box_t b, int i) { CHECK(b.kind == RZ_BOX_INT && rz_unbox_int(b) == i); }
static void string(rz_box_t b, const char *s) { CHECK(rz_box_is_string(b) && !strcmp(rz_string_data(b),s)); }
static void shape(rz_box_t b, int tag, int n) {
    rz_object_t *o = rz_unbox_ptr(b);
    CHECK(o && o->header.obj_type == RZ_OBJECT && o->header.tag == tag && o->header.num_fields == n);
}
static rz_signal_t *signal(rz_box_t b) {
    rz_object_t *o = rz_unbox_ptr(b);
    CHECK(o && o->header.obj_type == RZ_SIGNAL);
#ifdef __RZ_DEBUG_INFO
    CHECK(o->header.num_fields == 6);
#else
    CHECK(o->header.num_fields == 5);
#endif
    return (rz_signal_t *)o;
}
static void heap(size_t size) {
    CHECK(rz_heap_size == size);
    size_t n = 0;
    rz_signal_t *prev = &rz_heap_head;
    for (rz_signal_t *s = prev->next; s != &rz_heap_tail; s = s->next) {
        CHECK(++n <= size && s->prev == prev);
        prev = s;
    }
    CHECK(n == size && rz_heap_tail.prev == prev);
    if (!size) CHECK(rz_heap_stats.live_edges == 0);
}

static unsigned visits;
static int seen[16];
static rz_box_t plus_one(size_t argc, rz_box_t *args) {
    CHECK(argc == 1 && visits < 16);
    int i = rz_unbox_int(args[0]);
    seen[visits++] = i;
    rz_refcount_dec_box(args[0]);
    return rz_make_int(i + 1);
}
static rz_box_t at_three(size_t argc, rz_box_t *args) {
    CHECK(argc == 1 && visits < 16);
    int i = rz_unbox_int(args[0]);
    seen[visits++] = i;
    rz_refcount_dec_box(args[0]);
    return rz_make_ptr(rz_bool_ctor(i == 3));
}
static rz_box_t lift(rz_fun *fn) { return rz_lift_c_fun(fn,1,NULL,0); }
static rz_box_t initial(rz_channel_t ch, rz_box_t value) {
    rz_box_t b = call2(rizz_init_signal,rz_make_channel(ch),value);
    rz_refcount_dec_box(value); /* init_signal borrows its head. */
    return b;
}
static void test_map(bool match, bool shared) {
    heap(0);
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t input = initial(ch,rz_make_int(1));
    if (shared) rz_refcount_inc_box(input);
    visits = 0;
    rz_box_t out = call2(match ? rizz_map_match : rizz_map_no_match,lift(plus_one),input);
    integer(signal(out)->head,2);
    CHECK(visits == 1 && seen[0] == 1);
    for (int i = 2; i <= 5; ++i) {
        rz_heap_update(ch,rz_make_int(i));
        integer(signal(out)->head,i+1);
        CHECK(visits == (unsigned)i && seen[i-1] == i);
        if (shared) integer(signal(input)->head,i);
    }
    if (shared) rz_refcount_dec_box(input);
    rz_refcount_dec_box(out);
    heap(0);
}
static void test_stop(bool immediate, bool shared) {
    heap(0);
    rz_channel_t ch = rz_channel_alloc();
    rz_box_t input = initial(ch,rz_make_int(immediate ? 3 : 1));
    uintptr_t old = address(input);
    if (shared) rz_refcount_inc_box(input);
    visits = 0;
    rz_box_t out = call2(rizz_stop,lift(at_three),input);
    integer(signal(out)->head,immediate ? 3 : 1);
    if (immediate && !shared) {
        CHECK((address(out) == old) == REG_REUSE);
        heap(1); /* old channel membership was retired before reinsert. */
        CHECK(rz_heap_stats.live_edges == 0);
    }
    if (!immediate) {
        rz_heap_update(ch,rz_make_int(2));
        integer(signal(out)->head,2);
        rz_heap_update(ch,rz_make_int(3));
        integer(signal(out)->head,3);
        CHECK(visits == 3 && seen[0] == 1 && seen[1] == 2 && seen[2] == 3);
    }
    rz_heap_update(ch,rz_make_int(4));
    integer(signal(out)->head,3);
    CHECK(visits == (immediate ? 1u : 3u));
    if (shared) {
        integer(signal(input)->head,4);
        rz_refcount_dec_box(input);
    }
    rz_refcount_dec_box(out);
    heap(0);
}

static rz_box_t list(const int *values, size_t n) {
    rz_box_t b = ctor(0,0,NULL);
    while (n) b = ctor(1,2,(rz_box_t[]){rz_make_int(values[--n]),b});
    return b;
}
static void check_list(rz_box_t lst, const int *values, size_t n) {
    for (size_t i=0; i<n; ++i) {
        shape(lst,1,2); integer(field(lst,0),values[i]); lst=field(lst,1);
    }
    shape(lst,0,0);
}
static void test_lists(bool shared) {
    for (int n=0; n<=3; n+=3) {
        const int in[] = {1,2,3}, expected[] = {2,3,4};
        rz_box_t lst = list(in,n);
        uintptr_t old = address(lst);
        if (shared) rz_refcount_inc_box(lst);
        visits = 0;
        rz_box_t out = call2(rizz_list_map,lift(plus_one),lst);
        check_list(out,expected,n);
        CHECK(visits == (unsigned)n);
        for (int i=0; i<n; ++i) CHECK(seen[i] == in[i]);
        CHECK((address(out) == old) == (!shared && (n ? REG_REUSE : REG_ZERO_REUSE)));
        if (shared) { check_list(lst,in,n); rz_refcount_dec_box(lst); }
        rz_refcount_dec_box(out);
    }
    rz_box_t lst = list((int[]){1,2},2);
    rz_box_t tail = list((int[]){3},1);
    uintptr_t old = address(lst);
    if (shared) rz_refcount_inc_box(lst);
    rz_box_t out = call2(rizz_list_append,lst,tail);
    CHECK((address(out) == old) == (!shared && REG_REUSE));
    check_list(out,(int[]){1,2,3},3);
    if (shared) { check_list(lst,(int[]){1,2},2); rz_refcount_dec_box(lst); }
    check_list(tail,(int[]){3},1);
    rz_refcount_dec_box(tail);
    rz_refcount_dec_box(out);
}

static void test_filter(void) {
#if REG_FILTER
    rz_box_t input = list((int[]){1,3,2},3);
    visits = 0;
    rz_box_t out = call2(rizz_list_filter,lift(at_three),input);
    check_list(out,(int[]){3},1);
    CHECK(visits == 3 && seen[0] == 1 && seen[1] == 3 && seen[2] == 2);
    rz_refcount_dec_box(out);
#endif
}

static void test_pair(bool shared) {
    for (int flag=0; flag<2; ++flag) {
        rz_box_t a=str("north"), b=str("south"), p=ctor(0,2,(rz_box_t[]){a,b});
        uintptr_t old = address(p);
        if (shared) rz_refcount_inc_box(p);
        rz_box_t out = call2(rizz_reg_pair,p,rz_make_ptr(rz_bool_ctor(flag)));
        shape(out,0,2);
        CHECK((address(out) == old) == (!shared && REG_ZERO_REUSE));
        if (flag) { CHECK(address(field(out,0)) == address(a)); string(field(out,1),"south!"); }
        else { CHECK(address(field(out,0)) == address(b)); CHECK(address(field(out,1)) == address(a)); }
        if (shared) { string(field(p,0),"north"); string(field(p,1),"south"); rz_refcount_dec_box(p); }
        rz_refcount_dec_box(out);
    }
}

static void test_token_branch(bool shared) {
    for (int flag=0; flag<2; ++flag) {
        rz_box_t a=str("north"), b=str(flag?"south":"other"), p=ctor(0,2,(rz_box_t[]){a,b});
        uintptr_t old=address(p);
        if (shared) rz_refcount_inc_box(p);
        rz_box_t out=call1(rizz_reg_token_branch,p);
        CHECK((address(out)==old)==(!shared && REG_ZERO_REUSE));
        shape(out,0,2);
        if (flag) { string(field(out,0),"north"); string(field(out,1),"south!"); }
        else { string(field(out,0),"other"); string(field(out,1),"north"); }
        if (shared) { string(field(p,0),"north"); string(field(p,1),flag?"south":"other"); rz_refcount_dec_box(p); }
        rz_refcount_dec_box(out);
    }
}

static void test_tree(bool shared) {
    for (int flag=0; flag<2; ++flag) {
        rz_box_t l=ctor(0,2,(rz_box_t[]){rz_make_int(1),str("left")});
        rz_box_t r=ctor(0,2,(rz_box_t[]){rz_make_int(2),str("right")});
        rz_box_t t=ctor(1,2,(rz_box_t[]){l,r});
        uintptr_t old=address(t), left=address(l), right=address(r);
        if (shared) rz_refcount_inc_box(t);
        rz_box_t out=call2(rizz_reg_tree,t,rz_make_ptr(rz_bool_ctor(flag)));
        shape(out,1,2);
        CHECK((address(out)==old)==(!shared && REG_REUSE));
        rz_box_t ol=field(out,0), or=field(out,1);
        shape(ol,0,2); shape(or,0,2);
        CHECK((address(ol)==left)==(!shared && REG_ZERO_REUSE));
        CHECK((address(or)==right)==(!shared && REG_ZERO_REUSE));
        integer(field(ol,0),1); integer(field(or,0),2);
        string(field(ol,1),flag?"left!":"left");
        string(field(or,1),flag?"right!":"right");
        if (shared) {
            string(field(l,1),"left"); string(field(r,1),"right");
            rz_refcount_dec_box(t);
        }
        rz_refcount_dec_box(out);
    }
}

static rz_channel_t old_channel;
static bool observe_shared;
static unsigned observations;
static rz_box_t observe(size_t argc, rz_box_t *args) {
    CHECK(argc == 1);
    string(args[0],"keep");
    heap(observe_shared ? 1 : 0);
    if (!observe_shared) CHECK(rz_heap_stats.live_edges == 0);
    rz_heap_update(old_channel,rz_make_int(47));
    heap(observe_shared ? 1 : 0);
    ++observations;
    rz_refcount_dec_box(args[0]);
    return rz_make_int(10);
}
static void test_signal_child(bool shared) {
    heap(0);
    old_channel = rz_channel_alloc();
    rz_channel_t next = rz_channel_alloc();
    rz_box_t old=initial(old_channel,rz_make_int(5));
    rz_box_t marker=str("keep"), p=ctor(0,2,(rz_box_t[]){marker,old});
    if (shared) rz_refcount_inc_box(p);
    observe_shared=shared;
    unsigned before=observations;
    rz_box_t out=rz_call(rizz_reg_signal_child,3,(rz_box_t[]){p,lift(observe),rz_make_channel(next)});
    CHECK(observations==before+1);
    string(field(out,0),"keep");
    integer(signal(field(out,1))->head,10);
    if (shared) { integer(signal(old)->head,47); rz_refcount_dec_box(p); }
    heap(1);
    rz_heap_update(next,rz_make_int(93));
    integer(signal(field(out,1))->head,93);
    rz_refcount_dec_box(out);
    heap(0);
}
static void test_cross_layout(bool shared) {
    rz_channel_t ch=rz_channel_alloc();
    rz_box_t p=ctor(0,5,(rz_box_t[]){str("a"),str("b"),str("c"),str("d"),str("e")});
    uintptr_t record_address=address(p);
    if (shared) rz_refcount_inc_box(p);
    rz_box_t s=call2(rizz_reg_to_signal,p,rz_make_channel(ch));
    string(signal(s)->head,"abcde");
#ifdef __RZ_DEBUG_INFO
    CHECK(address(s)!=record_address);
#else
    CHECK((address(s)==record_address)==(!shared && REG_REUSE));
#endif
    if (shared) { string(field(p,0),"a"); string(field(p,4),"e"); rz_refcount_dec_box(p); }
    rz_box_t event=str("tick");
    rz_heap_update(ch,event);
    rz_refcount_dec_box(event);
    string(signal(s)->head,"tick");
    uintptr_t signal_address=address(s);
    if (shared) rz_refcount_inc_box(s);
    rz_box_t out=call1(rizz_reg_from_signal,s);
    shape(out,0,5);
    CHECK((address(out)==signal_address)==(!shared && REG_REUSE));
    for (int i=0;i<5;++i) string(field(out,i),"tick");
    refs(field(out,0),5+shared);
    if (shared) { heap(1); string(signal(s)->head,"tick"); rz_refcount_dec_box(s); }
    heap(0);
    rz_refcount_dec_box(out);
}

static void test_values(void) {
    rz_box_t a=str("north-heap"), b=str("south-heap");
    rz_box_t out=call2(rizz_reg_outside,a,b);
    shape(out,0,2);
    CHECK(address(field(out,0))==address(b) && address(field(out,1))==address(a));
    rz_refcount_dec_box(out);
    refs(a,1); refs(b,1);
    rz_refcount_dec_box(a); rz_refcount_dec_box(b);

    for (int i=0;i<2;++i) {
        out=call1(rizz_reg_global_pair,RZ_UNIT);
        shape(out,0,2);
        CHECK(address(field(out,0))==address(field(rizz_reg_global,1)));
        CHECK(address(field(out,1))==address(field(rizz_reg_global,0)));
        refs(rizz_reg_global,1);
        refs(field(rizz_reg_global,0),2); refs(field(rizz_reg_global,1),2);
        rz_refcount_dec_box(out);
        refs(field(rizz_reg_global,0),1); refs(field(rizz_reg_global,1),1);
    }
    rz_box_t p=ctor(0,2,(rz_box_t[]){str("north-heap"),str("south-heap")});
    rz_box_t q=ctor(0,2,(rz_box_t[]){str("north-heap"),str("south-heap")});
    CHECK(address(p)!=address(q));
    CHECK(call2(rizz_reg_equal,p,q).as.obj==&RZ_BOOL_TRUE);
    rz_refcount_dec_box(q);
    q=ctor(0,2,(rz_box_t[]){str("other"),str("south-heap")});
    CHECK(call2(rizz_reg_equal,p,q).as.obj==&RZ_BOOL_FALSE);
    rz_refcount_dec_box(q);
    refs(p,1);
    rz_box_t pap=call1(rizz_reg_borrowed_pap,RZ_UNIT);
    rz_refcount_inc_box(pap);
    rz_refcount_inc_box(p); /* PAP application convention is owned. */
    CHECK(rz_apply1(rz_unbox_ptr(pap),p).as.obj==&RZ_BOOL_TRUE);
    refs(p,1);
    rz_refcount_inc_box(p);
    CHECK(rz_apply1(rz_unbox_ptr(pap),p).as.obj==&RZ_BOOL_TRUE);
    refs(p,1);
    a=str("north-heap");
    pap=call1(rizz_reg_owned_pap,a);
    rz_refcount_inc_box(pap);
    rz_refcount_inc_box(p);
    CHECK(rz_apply1(rz_unbox_ptr(pap),p).as.obj==&RZ_BOOL_TRUE);
    refs(p,1);
    rz_refcount_inc_box(p);
    CHECK(rz_apply1(rz_unbox_ptr(pap),p).as.obj==&RZ_BOOL_TRUE);
    refs(p,1);
    /* reg_owned_pap consumes the captured string. */
    rz_refcount_dec_box(p);
    for (int bval=0;bval<2;++bval) {
        out=call1(rizz_reg_bool,rz_make_ptr(rz_bool_ctor(bval)));
        shape(out,0,0); rz_refcount_dec_box(out);
        out=call2(rizz_reg_known_bool,rz_make_int(bval),rz_make_int(1));
        shape(out,0,0); rz_refcount_dec_box(out);
    }
}

int main(void) {
    CHECK(generated_main()==0);
    for (int shared=0;shared<2;++shared) {
        test_map(true,shared); test_map(false,shared);
        test_stop(true,shared); test_stop(false,shared);
        test_lists(shared); test_pair(shared); test_token_branch(shared); test_tree(shared);
        test_signal_child(shared); test_cross_layout(shared);
    }
    test_filter();
    test_values();
    heap(0);
#if RZ_HEAP_DESTINATION
    CHECK(rz_heap_stats.destination_hits > 0);
#else
    CHECK(rz_heap_stats.destination_hits == 0);
#endif
    rz_refcount_dec_box(rizz_reg_global);
    rizz_reg_global=RZ_UNIT;
    free(rz_global_output_signals); rz_global_output_signals=NULL;
    free(rz_global_port_output_signals); rz_global_port_output_signals=NULL;
    puts("PASS native hybrid reuse oracles");
    return 0;
}

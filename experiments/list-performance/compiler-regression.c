/* Real compiler output, no rewritten C or instrumented runtime. */
#define _POSIX_C_SOURCE 200809L
#include <assert.h>
#define main generated_main
#include "model.c"
#undef main

static int refs(rz_box_t x) {
    assert(x.kind == RZ_BOX_PTR && x.as.obj);
    return x.as.obj->header.refcount;
}
static void same(rz_box_t a, rz_box_t b) {
    assert(a.kind == RZ_BOX_PTR && b.kind == RZ_BOX_PTR && a.as.obj == b.as.obj);
}
static rz_box_t field(rz_box_t x, unsigned i) {
    assert(x.kind == RZ_BOX_PTR && x.as.obj && x.as.obj->header.obj_type == RZ_OBJECT);
    return rz_object_get_field(x.as.obj, i);
}
static void shape(rz_box_t x, unsigned tag, unsigned n) {
    assert(x.kind == RZ_BOX_PTR && x.as.obj && x.as.obj->header.obj_type == RZ_OBJECT);
    assert(x.as.obj->header.tag == tag && x.as.obj->header.num_fields == n);
}
static rz_box_t str(const char *s) { return rz_make_string_len(s, strlen(s)); }
static rz_box_t digit(unsigned i) {
    char s[] = {(char)('0'+i), 0}; return str(s);
}
static void check_string(rz_box_t x, const char *s) {
    assert(rz_box_is_string(x) && !strcmp(rz_string_data(x),s));
}
static void check_int(rz_box_t x, int64_t n) {
    assert(x.kind == RZ_BOX_INT && x.as.i64 == n);
}
static rz_box_t nil(void) { return rz_make_ptr(rz_ctor(0,0,NULL)); }
static rz_box_t cons(rz_box_t h, rz_box_t t) {
    return rz_make_ptr(rz_ctor(1,2,(rz_box_t[]){h,t}));
}
static rz_box_t call1(rz_fun *fn, rz_box_t a) { return rz_call(fn,1,&a); }
static rz_box_t call2(rz_fun *fn, rz_box_t a, rz_box_t b) {
    return rz_call(fn,2,(rz_box_t[]){a,b});
}
static rz_box_t list(bool ints, unsigned start, unsigned n) {
    rz_box_t p = nil();
    for (unsigned i=n; i>0; --i)
        p = cons(ints ? rz_make_int(start+i-1) : digit(start+i-1),p);
    return p;
}
static void check_list(rz_box_t p, bool ints, unsigned start, unsigned n,
                       bool reverse, bool mapped, bool captured) {
    for (unsigned i=0; i<n; ++i, p=field(p,1)) {
        shape(p,1,2);
        unsigned v = start + (reverse ? n-1-i : i);
        if (ints) check_int(field(p,0),v+mapped);
        else {
            char s[3] = {(char)('0'+v),0,0};
            if (mapped) s[1]='!';
            if (captured) { s[1]=s[0]; s[0]='p'; }
            check_string(field(p,0),s);
        }
    }
    shape(p,0,0);
}
static void generated(bool shared) {
    for (unsigned k=0; k<5; ++k) {
        bool ints = k==0 || k==4;
        rz_box_t p = list(ints,0,4), out;
        if (shared) rz_refcount_inc_box(p);
        if (k==0) out=call1(rizz_lp_map_int,p);
        else if (k==1) out=call1(rizz_lp_map_string,p);
        else if (k==2) out=call1(rizz_lp_reverse,p);
        else if (k==3) {
            rz_box_t tail=list(false,4,2);
            out=call2(rizz_lp_append,p,tail);
            check_list(tail,false,4,2,false,false,false);
            rz_refcount_dec_box(tail); /* borrowed argument */
        } else out=call1(rizz_lp_fold_int,p);
        if (k==4) check_int(out,6);
        else check_list(out,ints,0,k==3 ? 6 : 4,k==2,k<=1,false);
        if (shared) {
            assert(refs(p)==1);
            check_list(p,ints,0,4,false,false,false);
            rz_refcount_dec_box(p);
        }
        rz_refcount_dec_box(out);
    }
    /* Generated closure captures a managed string. Native caller keeps its
       reference across the call, independently of the PAP's ownership. */
    rz_box_t prefix=str("p"), p=list(false,0,4);
    rz_refcount_inc_box(prefix); /* lp_capture consumes one captured reference. */
    if (shared) rz_refcount_inc_box(p);
    rz_box_t out=call2(rizz_lp_capture,prefix,p);
    check_list(out,false,0,4,false,false,true);
    assert(refs(prefix)==1); check_string(prefix,"p");
    if (shared) { check_list(p,false,0,4,false,false,false); rz_refcount_dec_box(p); }
    rz_refcount_dec_box(out); rz_refcount_dec_box(prefix);
}
static void records(bool shared) {
    rz_box_t head=str("alias"); rz_refcount_inc_box(head); rz_refcount_inc_box(head);
    rz_box_t p=rz_make_ptr(rz_ctor(0,2,(rz_box_t[]){head,head}));
    if (shared) rz_refcount_inc_box(p);
    rz_box_t out=call1(rizz_lp_record,p);
    same(field(out,0),head); same(field(out,1),head);
    assert(refs(head)==(shared ? 5 : 3));
    if (shared) { same(field(p,0),head); same(field(p,1),head); rz_refcount_dec_box(p); }
    rz_refcount_dec_box(out); assert(refs(head)==1); rz_refcount_dec_box(head);

    rz_box_t a=str("a"), b=str("b"), c=str("c");
    p=rz_make_ptr(rz_ctor(0,3,(rz_box_t[]){a,b,c}));
    if (shared) rz_refcount_inc_box(p);
    out=call1(rizz_lp_wide,p);
    shape(out,0,3); same(field(out,0),c); same(field(out,1),a); same(field(out,2),b);
    if (shared) { same(field(p,0),a); rz_refcount_dec_box(p); }
    rz_refcount_dec_box(out);
    p=rz_make_ptr(rz_ctor(0,2,(rz_box_t[]){str("a"),str("b")}));
    out=call1(rizz_lp_record_head,p);
    same(out,field(p,0)); assert(refs(out)==2);
    rz_refcount_dec_box(p); assert(refs(out)==1); rz_refcount_dec_box(out);
}
static void mixed(void) {
    rz_box_t h=digit(7), suffix=cons(h,nil());
    rz_refcount_inc_box(h); rz_refcount_inc_box(suffix);
    rz_box_t p=cons(h,suffix), out=call1(rizz_lp_reverse,p);
    same(field(out,0),h); same(field(field(out,1),0),h);
    same(field(suffix,0),h);
    assert(refs(suffix)==1 && refs(h)==3);
    rz_refcount_dec_box(out); assert(refs(h)==1);
    rz_refcount_dec_box(suffix);

    h=digit(8); p=cons(h,nil()); rz_refcount_inc_box(p);
    out=call2(rizz_lp_append,p,p);
    assert(out.as.obj!=p.as.obj); same(field(out,0),h); same(field(out,1),p);
    assert(refs(p)==2 && refs(h)==2);
    rz_refcount_dec_box(out); assert(refs(p)==1 && refs(h)==1);
    rz_refcount_dec_box(p);
}
static unsigned effects, curried;
static rz_box_t observed_f;
static int expected_refs;
#if RZ_HEAP_DESTINATION
static rz_destination_t marker;
static void begin_destination(void) {
    marker=(rz_destination_t){0};
    assert(!rz_pending_destination && !rz_pending_destination_fn);
    rz_pending_destination=&marker; rz_pending_destination_fn=rizz_list_map;
}
static void check_destination(void) {
    assert(rz_pending_destination==&marker && rz_pending_destination_fn==rizz_list_map);
    assert(!marker.filled);
}
static void end_destination(void) {
    check_destination(); rz_pending_destination=NULL; rz_pending_destination_fn=NULL;
}
#else
static void begin_destination(void) {}
static void check_destination(void) {}
static void end_destination(void) {}
#endif
static void effect(rz_box_t x) {
    char s[]={(char)('0'+effects),0}; check_string(x,s);
    assert(refs(observed_f)==expected_refs); check_destination(); ++effects;
}
static rz_box_t map_id(size_t n, rz_box_t *a) {
    assert(n==1); effect(a[0]); return a[0];
}
static rz_box_t map_capture(size_t n, rz_box_t *a) {
    assert(n==2); check_string(a[0],"capture"); effect(a[1]);
    rz_refcount_dec_box(a[0]); return a[1];
}
static rz_box_t fold_replace(size_t n, rz_box_t *a) {
    assert(n==2);
    char s[]={(char)('0'+effects-1),0};
    check_string(a[0],effects==0 ? "initial" : s);
    effect(a[1]); rz_refcount_dec_box(a[0]); return a[1];
}
static rz_box_t fold_capture(size_t n, rz_box_t *a) {
    assert(n==3); check_string(a[0],"capture"); rz_refcount_dec_box(a[0]);
    return fold_replace(2,a+1);
}
static rz_box_t fold_curried(size_t n, rz_box_t *a) {
    assert(n==1 && curried++==effects && refs(observed_f)==expected_refs);
    check_destination();
    return rz_lift_c_fun(fold_replace,2,a,1);
}
static void callbacks(bool shared, bool fold, unsigned variant) {
    rz_box_t p=list(false,0,4), f, first=field(p,0), cap=RZ_UNIT;
    rz_refcount_inc_box(first);
    if (variant==1) {
        cap=str("capture"); rz_refcount_inc_box(cap);
        f=rz_lift_c_fun(fold ? fold_capture : map_capture,fold ? 3 : 2,&cap,1);
    } else if (variant==2) f=rz_lift_c_fun(fold_curried,1,NULL,0);
    else f=rz_lift_c_fun(fold ? fold_replace : map_id,fold ? 2 : 1,NULL,0);
    if (shared) { rz_refcount_inc_box(p); rz_refcount_inc_box(f); }
    observed_f=f; expected_refs=shared ? 2 : 1; effects=curried=0;
    begin_destination();
    rz_box_t out=fold ? rz_call(rizz_list_fold,3,(rz_box_t[]){f,str("initial"),p})
                      : call2(rizz_list_map,f,p);
    end_destination();
    assert(effects==4 && curried==(variant==2 ? 4 : 0));
    if (fold) check_string(out,"3");
    else { check_list(out,false,0,4,false,false,false); same(field(out,0),first); }
    if (shared) {
        assert(refs(p)==1 && refs(f)==1);
        check_list(p,false,0,4,false,false,false);
        rz_refcount_dec_box(p); rz_refcount_dec_box(f);
    }
    if (variant==1) { assert(refs(cap)==1); rz_refcount_dec_box(cap); }
    rz_refcount_dec_box(out);
    assert(refs(first)==1); rz_refcount_dec_box(first);
}
static void mixed_callbacks(bool fold) {
    rz_box_t suffix=list(false,1,3); rz_refcount_inc_box(suffix);
    rz_box_t p=cons(digit(0),suffix);
    rz_box_t f=rz_lift_c_fun(fold ? fold_replace : map_id,fold ? 2 : 1,NULL,0);
    effects=curried=0; observed_f=f; expected_refs=1;
    begin_destination();
    rz_box_t out=fold ? rz_call(rizz_list_fold,3,(rz_box_t[]){f,str("initial"),p})
                      : call2(rizz_list_map,f,p);
    end_destination();
    assert(effects==4 && refs(suffix)==1);
    check_list(suffix,false,1,3,false,false,false);
    if (fold) check_string(out,"3");
    else check_list(out,false,0,4,false,false,false);
    rz_refcount_dec_box(out); rz_refcount_dec_box(suffix);
}
static unsigned phase;
static rz_box_t observe_middle(size_t n, rz_box_t *a) {
    assert(n==1 && phase==1); ++phase; return a[0];
}
static rz_box_t finish(size_t n, rz_box_t *a) {
    assert(n==2 && (phase==1 || phase==2)); ++phase;
    check_string(a[0],"a"); rz_refcount_dec_box(a[0]); return a[1];
}
static rz_box_t begin(size_t n, rz_box_t *a) {
    assert(n==1 && phase==0); ++phase;
    return rz_lift_c_fun(finish,2,a,1);
}
static rz_box_t identity(size_t n, rz_box_t *a) { assert(n==1); return a[0]; }
static void negative_callbacks(void) {
    rz_box_t f0=rz_lift_c_fun(identity,1,NULL,0);
    rz_box_t out=call2(rizz_lp_owned,f0,str("owned"));
    check_string(out,"owned"); rz_refcount_dec_box(out);
    f0=rz_lift_c_fun(identity,1,NULL,0);
    rz_refcount_inc_box(f0); /* native caller retains its own reference */
    out=call2(rizz_lp_borrowed,f0,str("retained"));
    check_string(field(out,0),"retained"); same(field(out,1),f0);
    assert(refs(f0)==2); rz_refcount_dec_box(out); assert(refs(f0)==1);
    rz_refcount_dec_box(f0);
    phase=0;
    rz_box_t f=rz_lift_c_fun(begin,1,NULL,0);
    rz_box_t r=rz_call(rizz_lp_nonterminal,4,(rz_box_t[]){f,str("a"),str("b"),
         rz_lift_c_fun(observe_middle,1,NULL,0)});
    assert(phase==3); check_string(field(r,0),"b"); same(field(r,1),f);
    rz_refcount_dec_box(r);
    phase=0;
    f=rz_lift_c_fun(begin,1,NULL,0);
    r=rz_call(rizz_lp_escape,3,(rz_box_t[]){f,str("a"),str("b")});
    assert(phase==2); check_string(field(r,0),"b");
    rz_box_t p=field(field(r,1),0);
    same(field(field(r,1),1),f); assert(refs(p)==1);
    rz_refcount_inc_box(p);
    rz_box_t b=rz_apply1(rz_unbox_ptr(p),str("c"));
    assert(phase==3); check_string(b,"c"); rz_refcount_dec_box(b);
    rz_refcount_dec_box(r);
}
static rz_box_t consume_signal(size_t n, rz_box_t *a) {
    assert(n==2 && a[1].as.obj->header.obj_type==RZ_SIGNAL);
    rz_refcount_dec_box(a[1]); return a[0];
}
static void heap_empty(void) {
    assert(rz_heap_size==0 && rz_heap_stats.live_edges==0);
    assert(rz_heap_head.next==&rz_heap_tail && rz_heap_tail.prev==&rz_heap_head);
}
static size_t expected_heap;
static rz_box_t observe_signal(size_t n, rz_box_t *a) {
    assert(n==1 && rz_heap_size==expected_heap);
    check_string(a[0],"consume"); return a[0];
}
static void signals(bool shared) {
    heap_empty();
    rz_channel_t ch=rz_channel_alloc();
    rz_box_t payload=str("payload"), sig=call2(rizz_lp_signal,rz_make_channel(ch),payload);
    assert(refs(payload)==2 && rz_heap_size==1);
    rz_box_t pair=call1(rizz_lp_signal_fields,sig); /* borrowed signal */
    same(field(pair,0),payload); same(field(pair,1),payload);
    assert(refs(payload)==4);
    rz_box_t p=cons(sig,nil());
    if (shared) rz_refcount_inc_box(p);
    rz_box_t f=rz_lift_c_fun(consume_signal,2,NULL,0);
    rz_box_t out=rz_call(rizz_list_fold,3,(rz_box_t[]){f,rz_make_int(9),p});
    check_int(out,9);
    if (shared) {
        assert(rz_heap_size==1 && refs(sig)==1);
        rz_box_t tick=str("tick"); rz_heap_update(ch,tick);
        same(((rz_signal_t*)sig.as.obj)->head,tick);
        rz_refcount_dec_box(tick); rz_refcount_dec_box(p);
    }
    heap_empty();
    assert(refs(payload)==3);
    uint64_t visits=rz_heap_stats.candidate_visits;
    rz_box_t tick=str("retired"); rz_heap_update(ch,tick); rz_refcount_dec_box(tick);
    assert(rz_heap_stats.candidate_visits==visits);
    rz_refcount_dec_box(pair); assert(refs(payload)==1); rz_refcount_dec_box(payload);

    ch=rz_channel_alloc(); payload=str("consume");
    sig=call2(rizz_lp_signal,rz_make_channel(ch),payload);
    rz_refcount_dec_box(payload);
    if (shared) rz_refcount_inc_box(sig);
    expected_heap=shared;
    out=call2(rizz_lp_signal_consume,sig,rz_lift_c_fun(observe_signal,1,NULL,0));
    same(out,payload); assert(refs(out)==(shared ? 2 : 1));
    if (shared) rz_refcount_dec_box(sig);
    heap_empty(); assert(refs(out)==1); rz_refcount_dec_box(out);
}
int main(void) {
    assert(generated_main()==0);
    for (unsigned shared=0; shared<2; ++shared) {
        generated(shared); records(shared);
        callbacks(shared,false,0); callbacks(shared,false,1);
        callbacks(shared,true,0); callbacks(shared,true,1); callbacks(shared,true,2);
        signals(shared);
    }
    mixed(); mixed_callbacks(false); mixed_callbacks(true); negative_callbacks();
    heap_empty();
    free(rz_global_output_signals); rz_global_output_signals=NULL;
    free(rz_global_port_output_signals); rz_global_port_output_signals=NULL;
    puts("PASS: generated list values, mixed ownership, ordered callbacks, captures and signal retirement");
}

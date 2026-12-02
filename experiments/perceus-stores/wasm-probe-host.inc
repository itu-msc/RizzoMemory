uint32_t web_preserving_attempts(void) { return preserving_attempts; }
uint32_t web_preserving_hits(void) { return preserving_hits; }
int web_probe_reverse(int shared) {
    rz_box_t tail = rz_make_ptr(rz_ctor_var(0,0));
    rz_box_t b = rz_make_ptr(rz_ctor_var(1,2,rz_make_int(20),tail));
    rz_box_t list = rz_make_ptr(rz_ctor_var(1,2,rz_make_int(10),b));
    if (shared) rz_refcount_inc_box(list);
    uint32_t attempts = preserving_attempts, hits = preserving_hits;
    rz_box_t out = rz_call(rizz_list_reverse,1,(rz_box_t[]){list});
    assert(preserving_attempts-attempts==2);
    assert(preserving_hits-hits==(shared ? 0 : 2));
    assert(rz_unbox_int(rz_object_get_field(rz_unbox_ptr(out),0))==20);
    rz_box_t next = rz_object_get_field(rz_unbox_ptr(out),1);
    assert(rz_unbox_int(rz_object_get_field(rz_unbox_ptr(next),0))==10);
    assert(rz_object_tag(rz_unbox_ptr(rz_object_get_field(rz_unbox_ptr(next),1)))==0);
    if (shared) {
        assert(rz_unbox_int(rz_object_get_field(rz_unbox_ptr(list),0))==10);
        assert(rz_unbox_int(rz_object_get_field(rz_unbox_ptr(rz_object_get_field(rz_unbox_ptr(list),1)),0))==20);
        rz_refcount_dec_box(list);
    }
    rz_refcount_dec_box(out);
    return 1;
}

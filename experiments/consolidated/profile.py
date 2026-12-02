"""Extend the existing allocated-prefix profiler, without modifying production runtime."""
from pathlib import Path


def instrument(frame, path):
    frame.instrument_runtime(path)
    one = frame.dp.replace_one
    h = path / "profile.h"
    s = h.read_text()
    s = one(s, "X(advances) X(boxed_results)", "X(live_requested_bytes) X(peak_requested_bytes) "
            "X(transfer_drop_hits) X(transfer_reset_hits) X(parent_zero_writes) X(box_inc_calls) X(box_dec_calls) "
            "X(ordinary_payload_stores) X(omitted_payload_stores) X(advances) X(boxed_results)")
    s = one(s, "static uint64_t dp_serial;", """static void dp_mem_add(size_t bytes) {
    dp.live_requested_bytes += bytes;
    if (dp.live_requested_bytes > dp.peak_requested_bytes)
        dp.peak_requested_bytes = dp.live_requested_bytes;
}
static void dp_mem_sub(size_t bytes) {
    assert(dp.live_requested_bytes >= bytes);
    dp.live_requested_bytes -= bytes;
}
static uint64_t dp_serial;""")
    s = one(s, "++dp.malloc_calls;", "dp_mem_add(bytes);\n    ++dp.malloc_calls;")
    s = one(s, "++dp.free_calls;", "dp_mem_sub(m->m.bytes);\n    ++dp.free_calls;")
    s = one(s, "++dp.realloc_calls;", "dp_mem_sub(old_bytes);\n    dp_mem_add(bytes);\n    ++dp.realloc_calls;")
    h.write_text(s)
    h = path / "core.h"
    s = h.read_text()
    s = one(s, "obj->_base.header.obj_type = RZ_OBJECT;\n    for (int i = 0;", 
            "obj->_base.header.obj_type = RZ_OBJECT;\n    dp.ordinary_payload_stores += num_fields;\n    for (int i = 0;")
    s = one(s, "    if (!keep_storage)\n        obj->header.refcount = 0;",
            """    if (keep_storage) {
        ++dp.transfer_reset_hits;
        ++dp.object_reset_unique;
    } else {
        ++dp.transfer_drop_hits;
        ++dp.parent_zero_writes;
        obj->header.refcount = 0;
    }""")
    s = one(s, "/* reuse-unique */\n    ++dp.object_reused;", "/* reuse-unique */\n    ++dp.object_reused;\n    dp.ordinary_payload_stores += num_fields;")
    s = one(s, "if ((mask & ~all) != 0)\n        return rz_reuse_object(obj, tag, num_fields, args);",
            """if ((mask & ~all) != 0)
        return rz_reuse_object(obj, tag, num_fields, args);
    ++dp.object_reused;
    unsigned skipped = __builtin_popcountll(mask);
    dp.omitted_payload_stores += skipped;
    dp.ordinary_payload_stores += num_fields - skipped;""")
    s = one(s, "static inline void rz_refcount_inc_box(rz_box_t box) {",
            "static inline void rz_refcount_inc_box(rz_box_t box) {\n    ++dp.box_inc_calls;")
    s = one(s, "static inline void rz_refcount_dec_box(rz_box_t box) {",
            "static inline void rz_refcount_dec_box(rz_box_t box) {\n    ++dp.box_dec_calls;")
    h.write_text(s)


def instrument_driver(root, tmp):
    source = root / "experiments/combined-frame/app-driver.c"
    driver = source.read_text().replace('#include "../destination-passing/driver.c"',
        f'#include "{root}/experiments/destination-passing/driver.c"')
    driver = driver.replace("int main(int argc, char **argv)", '#include "driver-extra.inc"\n\nint main(int argc, char **argv)')
    driver = driver.replace('    else return original_driver_main(argc, argv);',
        '''    else if (!strcmp(argv[1], "spreadsheet")) sheet_replay(active, idle, events);
    else if (!strcmp(argv[1], "pure-list")) pure_list(active, idle, events);
    else return original_driver_main(argc, argv);''')
    (tmp / "app-driver.c").write_text(driver)
    host = (root / "web/spreadsheet-host.c").read_text()
    start = host.index("#define main rizz_generated_main")
    end = host.index("#undef main", start) + len("#undef main")
    host = host[:start] + "/* generated model already included by the application driver */" + host[end:]
    (tmp / "sheet-host.inc").write_text(host)
    return tmp / "app-driver.c"

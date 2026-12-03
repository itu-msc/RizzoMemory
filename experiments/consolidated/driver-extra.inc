/* Included after the actual application driver and generated model. The
   temporary host include removes only the duplicate generated-C include. */
#define SHEET_CLOCK_DELTA_WORKLOAD 1
#define SHEET_SCHEDULER_BUILD 1
#define rizz_generated_main generated_main
#include "sheet-host.inc"
#undef rizz_generated_main

static void sample_elapsed(uint64_t start) {
#ifndef DP_PROFILE
    samples[sample_count++] = now_ns() - start;
#else
    (void)start;
#endif
}

static void sheet_replay(unsigned rows, unsigned scenario, unsigned events) {
    require(rows > 0 && rows <= MAX_ROWS, "sheet rows");
    require(sheet_start(rows), "production sheet_start");
    int32_t *a = calloc(rows, sizeof(*a)), *b = calloc(rows, sizeof(*b));
    int32_t *sel = calloc(rows, sizeof(*sel)), *attached = calloc(rows, sizeof(*attached));
    require(a && b && sel && attached, "spreadsheet oracle");
    for (unsigned row = 0; row < rows; ++row) {
        a[row] = row % 31; b[row] = -(int32_t)(row % 17);
    }
    app_begin("spreadsheet", rows, scenario, events);
    int32_t global = 0, disconnected = 0;
    for (unsigned i = 0; i < events; ++i) {
        unsigned row = (i * 37 + i / 8) % rows;
        int32_t code, value = (int32_t)i + 100;
        if (scenario == 1) { code = SET_GLOBAL; row = 0; }
        else {
            switch (i % 8) {
            case 0: case 3: code = SET_A; break;
            case 1: case 5: code = SET_B; break;
            case 2: code = SET_SELECTOR; value = 1 - sel[row]; break;
            case 4: code = scenario == 2 ? SET_GLOBAL : SET_A; if (code == SET_GLOBAL) row = 0; break;
            case 6: code = SET_ATTACHMENT; value = 1 - attached[row]; break;
            default: code = SET_DISCONNECTED; row = 0; break;
            }
        }
        int32_t *slot = code == SET_GLOBAL ? &global : code == SET_DISCONNECTED ? &disconnected
           : code == SET_A ? &a[row] : code == SET_B ? &b[row] : code == SET_SELECTOR ? &sel[row] : &attached[row];
        bool changed = *slot != value;
        *slot = value;
        int32_t *tx = sheet_tx_data(); tx[0] = code; tx[1] = row; tx[2] = value;
#ifndef DP_PROFILE
        uint64_t start = now_ns();
#else
        uint64_t start = 0;
#endif
        int32_t effective = sheet_apply(1);
        sample_elapsed(start);
        require(effective == (int)changed, "sheet apply effect");
        int32_t *out = sheet_collect(0, rows);
        require(out != NULL, "sheet_collect");
        for (unsigned k = 0; k < rows; ++k) {
            int32_t left = a[k] * 2 + 1, right = a[k] * 3 - 2;
            int32_t selected = sel[k] ? b[k] * 11 - 4 : a[k] * 7 + 3;
            int32_t expected[COLUMN_COUNT] = {a[k], b[k], left, right, left + right, selected,
                                              (int32_t)k + global, attached[k] ? selected * 2 + 1 : INT32_MIN};
            for (int col = 0; col < COLUMN_COUNT; ++col) {
                require(out[k * COLUMN_COUNT + col] == expected[col], "sheet cell value");
                mix((uint64_t)(int64_t)expected[col]);
            }
            if (changed && code != SET_ATTACHMENT) {
                bool hit_a = code == SET_A && k == row;
                bool hit_b = code == SET_B && k == row;
                bool hit_s = (code == SET_SELECTOR && k == row) || (hit_a && !sel[k]) || (hit_b && sel[k]);
                const bool flags[COLUMN_COUNT] = {hit_a, hit_b, hit_a, hit_a, hit_a, hit_s,
                                                  code == SET_GLOBAL, hit_s && attached[k]};
                for (int col = 0; col < COLUMN_COUNT; ++col)
                    if (col != CELL_C || attached[k]) check_update(as_signal(sheet_rows[k].cells[col]), flags[col]);
            }
        }
        mix(rz_heap_size);
    }
    snapshot("events");
    sheet_dispose();
    free(a); free(b); free(sel); free(attached);
    app_end();
}

static void verify_string_list(rz_box_t xs, unsigned n, bool reversed) {
    for (unsigned i = 0; i < n; ++i) {
        rz_object_t *obj = rz_unbox_ptr(xs);
        require(rz_object_tag(obj) == RZ_TAG_LIST_CONS, "list cons");
        unsigned value = reversed ? n - i - 1 : i;
        char text[32]; snprintf(text, sizeof text, "item-%u", value);
        require(!strcmp(rz_string_data(rz_object_get_field(obj,0)), text), "list value");
        mix(value);
        xs = rz_object_get_field(obj,1);
    }
    require(rz_object_tag(rz_unbox_ptr(xs)) == RZ_TAG_LIST_NIL, "list nil");
}
static void pure_list(unsigned n, bool shared, unsigned events) {
    rz_init_rizzo();
    rz_box_t root = rz_make_ptr(rz_ctor(RZ_TAG_LIST_NIL, 0, NULL));
    for (unsigned i = n; i > 0; --i) {
        char text[32]; snprintf(text, sizeof text, "item-%u", i - 1);
        root = rz_make_ptr(rz_ctor_var(RZ_TAG_LIST_CONS, 2, rz_make_string_len(text, strlen(text)), root));
    }
    app_begin("pure-list", n, shared, events);
    for (unsigned i = 0; i < events; ++i) {
        if (shared) rz_refcount_inc_box(root);
#ifndef DP_PROFILE
        uint64_t start = now_ns();
#else
        uint64_t start = 0;
#endif
        rz_box_t result = rz_call(rizz_eval_reverse, 1, (rz_box_t[]){root});
        sample_elapsed(start);
        verify_string_list(result, n, shared || i % 2 == 0);
        if (shared) { verify_string_list(root, n, false); rz_refcount_dec_box(result); }
        else root = result;
    }
    snapshot("events");
    rz_refcount_dec_box(root);
    app_end();
}

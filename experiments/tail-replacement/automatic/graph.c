// Read-only graph inspection around ordinary workbook actions.
// This driver is separate from all production/timing artifacts.
#include <assert.h>
#include <stdint.h>
#include <inttypes.h>
#include "spreadsheet-host.c"

static uintptr_t roots[MAX_ROWS][4];
static void check_graph(int rows, bool capture, bool exact_identity)
{
    rz_signal_t *global = as_signal(global_input);
    assert(global != NULL && global->_base.refcount == rows + 1);
    assert(global->_base.obj_type == RZ_SIGNAL && global->head.kind == RZ_BOX_INT);
    assert(rz_heap_size == 7 * (size_t)rows + 1);
    for (int i = 0; i < rows; ++i) {
        rz_signal_t *owner = as_signal(sheet_rows[i].cells[CELL_D]);
        assert(owner->head.kind == RZ_BOX_INT);
        rz_object_t *app = rz_unbox_ptr(owner->tail);
        assert(app->header.obj_type == RZ_OBJECT && app->header.tag == RZ_TAG_LATER_APP);
        assert(app->header.num_fields == 2 && app->header.refcount == 1);
        rz_object_t *delay = rz_unbox_ptr(rz_object_get_field(app, 0));
        assert(delay->header.obj_type == RZ_OBJECT && delay->header.tag == RZ_TAG_DELAY);
        assert(delay->header.num_fields == 1 && delay->header.refcount == 1);
        rz_box_t pap_box = rz_object_get_field(delay, 0);
        rz_object_t *pap = rz_unbox_ptr(pap_box);
        assert(pap->header.obj_type == RZ_PARTIAL_APP && pap->header.num_fields == 1);
        assert(pap->header.refcount == 1);
        rz_function_t *thunk = rz_unbox_fun(pap_box);
        assert(thunk->fun == rizz_map_SCALAR_CONTINUATION_THUNK0 && rz_function_get_arity(thunk) == 2);
#if RZ_HEAP_TAIL_REPLACEMENT
        assert(rz_tail_replacement_formula(thunk->fun) == rizz_sheet_dependent_value);
#endif
        rz_box_t key = ARGS_OF(thunk)->args[0];
        assert(key.kind == RZ_BOX_INT && key.as.i64 == i);
        rz_object_t *tail = rz_unbox_ptr(rz_object_get_field(app, 1));
        assert(tail->header.obj_type == RZ_OBJECT && tail->header.tag == RZ_TAG_LATER_TAIL);
        assert(tail->header.num_fields == 1 && tail->header.refcount == 1);
        assert(rz_unbox_ptr(rz_object_get_field(tail, 0)) == (rz_object_t *)global);
        uintptr_t now[] = {(uintptr_t)app,(uintptr_t)delay,(uintptr_t)pap,(uintptr_t)tail};
        if (capture) memcpy(roots[i], now, sizeof(now));
        else if (exact_identity) assert(!memcmp(roots[i], now, sizeof(now)));
        assert(owner->head.as.i64 == global->head.as.i64 + i);
    }
}

int main(void)
{
    for (int rows = 128; rows <= 1280; rows *= 10) {
        for (int life = 0; life < 3; ++life) {
            assert(sheet_start(rows));
            check_graph(rows, true, false);
            int values[] = {0, 23, 23, -17, 0, 42, 0, 0};
            for (size_t j = 0; j < sizeof(values)/sizeof(values[0]); ++j) {
                int previous = read_signal(global_input);
                uint64_t before = formulas[COUNT_D];
                actions[0][0] = SET_GLOBAL;
                actions[0][1] = 0;
                actions[0][2] = values[j];
                int effective = sheet_apply(1);
                assert(effective == (previous != values[j]));
                assert(formulas[COUNT_D] - before == (uint64_t)(rows * effective));
                check_graph(rows, false, RZ_HEAP_TAIL_REPLACEMENT);
            }
            printf("rows=%d lifetime=%d global_rc=%d formulas=%" PRIu64 " graph=verified\n",
                   rows, life, as_signal(global_input)->_base.refcount, formulas[COUNT_D]);
            sheet_dispose();
            assert(rz_heap_size == 0);
            assert(sheet_scheduler_stats_data()[5] == 0);
        }
    }
    return 0;
}

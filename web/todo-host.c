#ifdef __wasm32__
#include "allocation.h"

static void *todo_runtime_malloc(size_t size);

#undef rz_malloc
#define rz_malloc(size) todo_runtime_malloc(size)
#endif

#define main rizz_generated_main
#include "todo.c"
#undef main

#ifdef __wasm32__
#undef rz_malloc

// Cover the alignment padding before a closure's boxed arguments.
static void *todo_runtime_malloc(size_t size)
{
    size_t alignment = _Alignof(rz_box_t);
    return malloc((size + alignment - 1) & ~(alignment - 1));
}
#endif

enum {
    STATE_NEXT_ID,
    STATE_FILTER,
    STATE_REMAINING,
    STATE_TOTAL,
    STATE_DELTA,
    STATE_BLOCKS,
};

enum { DELTA_UPSERT = 1, DELTA_DELETE = 2 };
typedef uint32_t todo_record_t[5];

static bool runtime_initialized;
static rz_channel_t input_channel;
static rz_signal_t *model;
static char *input_data;
static size_t input_capacity;
static size_t input_length;
static todo_record_t change_data;
static todo_record_t *snapshot_data;
static size_t snapshot_capacity;
static bool snapshot_has_data;

static rz_box_t state_field(int16_t field)
{
    return rz_object_get_field(rz_unbox_ptr(model->head), field);
}

void todo_start(void)
{
    if (!runtime_initialized) {
        (void)rizz_generated_main();
        input_channel = rz_channel_alloc();
        runtime_initialized = true;
    }

    if (model == NULL) {
        rz_box_t root = rz_call(rizz_todo_model, 1, (rz_box_t[]){rz_make_channel(input_channel)});
        model = (rz_signal_t *)rz_unbox_ptr(root);
    }
}

void todo_dispose(void)
{
    rz_refcount_dec((rz_object_t *)model);
    model = NULL;
    free(input_data);
    input_data = NULL;
    input_capacity = 0;
    input_length = 0;
    free(snapshot_data);
    snapshot_data = NULL;
    snapshot_capacity = 0;
    snapshot_has_data = false;
}

int32_t todo_live_signals(void)
{
    return (int32_t)rz_heap_size;
}

// Reserve a writable buffer for the next step. A step can consume a shorter prefix.
char *todo_input(int32_t byte_length)
{
    input_length = 0;
    if (byte_length < 0) {
        return NULL;
    }

    size_t capacity = byte_length > 0 ? (size_t)byte_length : 1;
    if (capacity > input_capacity) {
        char *data = realloc(input_data, capacity);
        if (data == NULL) {
            return NULL;
        }
        input_data = data;
        input_capacity = capacity;
    }

    input_length = (size_t)byte_length;
    return input_data;
}

void todo_step(int32_t op, int32_t key_or_filter, int32_t complete, int32_t byte_length)
{
    size_t available = input_length;
    input_length = 0;
    snapshot_has_data = false;
    if (model == NULL) {
        return;
    }

    rz_box_t title = rz_make_str_lit("");
    if (op == 1 || op == 2 || op == 7) {
        if (byte_length < 0 || (size_t)byte_length > available) {
            op = 0;
        } else if (byte_length > 0) {
            title = rz_make_string_len(input_data, (size_t)byte_length);
        }
    }

    rz_box_t event = rz_call(rizz_todo_event, 4, (rz_box_t[]){
        rz_make_int(op), rz_make_int(key_or_filter), rz_make_int(complete), title,
    });
    rz_refcount_dec_box(title);
    rz_step(input_channel, event);
}

int32_t todo_summary(int32_t field)
{
    if (model == NULL || field < STATE_NEXT_ID || field > STATE_DELTA) {
        return 0;
    }

    rz_box_t value = state_field((int16_t)field);
    if (field == STATE_DELTA) {
        value = rz_object_get_field(rz_unbox_ptr(value), 0);
    }
    return (int32_t)rz_unbox_int(value);
}

static void write_row(todo_record_t record, rz_object_t *row, int16_t offset, rz_box_t filter)
{
    rz_box_t complete = rz_object_get_field(row, offset + 1);
    rz_box_t title = rz_object_get_field(row, offset + 2);
    rz_box_t visible = rz_call(rizz_todo_visible, 2, (rz_box_t[]){filter, complete});

    record[0] = (uint32_t)rz_unbox_int(rz_object_get_field(row, offset));
    record[1] = (uint32_t)rz_unbox_int(complete);
    record[2] = (uint32_t)rz_unbox_int(visible);
    record[3] = (uint32_t)(uintptr_t)rz_string_data(title);
    record[4] = (uint32_t)rz_string_byte_length(title);
}

const uint32_t *todo_change_data(void)
{
    if (model == NULL) {
        return NULL;
    }

    rz_object_t *delta = rz_unbox_ptr(state_field(STATE_DELTA));
    int64_t kind = rz_unbox_int(rz_object_get_field(delta, 0));
    if (kind == DELTA_UPSERT) {
        write_row(change_data, delta, 1, state_field(STATE_FILTER));
    } else if (kind == DELTA_DELETE) {
        memset(change_data, 0, sizeof(change_data));
        change_data[0] = (uint32_t)rz_unbox_int(rz_object_get_field(delta, 1));
    } else {
        return NULL;
    }
    return change_data;
}

int32_t todo_snapshot(void)
{
    snapshot_has_data = false;
    if (model == NULL) {
        return 0;
    }

    int64_t total = rz_unbox_int(state_field(STATE_TOTAL));
    if (total == 0) {
        return 0;
    }
    size_t max_capacity = SIZE_MAX / sizeof(*snapshot_data);
    if ((uint64_t)total > max_capacity || total > INT32_MAX) {
        return -1;
    }

    size_t count = (size_t)total;
    if (count > snapshot_capacity) {
        size_t capacity = snapshot_capacity == 0 ? 16 : snapshot_capacity;
        while (capacity < count) {
            capacity = capacity <= max_capacity / 2 ? capacity * 2 : max_capacity;
        }
        todo_record_t *data = realloc(snapshot_data, capacity * sizeof(*snapshot_data));
        if (data == NULL) {
            return -1;
        }
        snapshot_data = data;
        snapshot_capacity = capacity;
    }

    rz_box_t filter = state_field(STATE_FILTER);
    rz_object_t *blocks = rz_unbox_ptr(state_field(STATE_BLOCKS));
    size_t index = 0;
    while (index < count) {
        rz_object_t *block = rz_unbox_ptr(rz_object_get_field(blocks, 0));
        size_t block_count = (size_t)rz_unbox_int(rz_object_get_field(block, 0));
        rz_object_t *rows = rz_unbox_ptr(rz_object_get_field(block, 1));
        for (size_t row = 0; row < block_count; row++) {
            write_row(snapshot_data[index++], rz_unbox_ptr(rz_object_get_field(rows, 0)), 0, filter);
            rows = rz_unbox_ptr(rz_object_get_field(rows, 1));
        }
        blocks = rz_unbox_ptr(rz_object_get_field(blocks, 1));
    }
    snapshot_has_data = true;
    return (int32_t)count;
}

// Row records and their borrowed title addresses are valid until a step or disposal.
const uint32_t *todo_snapshot_data(void)
{
    return snapshot_has_data ? snapshot_data[0] : NULL;
}

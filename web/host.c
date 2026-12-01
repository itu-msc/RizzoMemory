#ifdef __wasm32__
#include "allocation.h"

static void *web_runtime_malloc(size_t size);

#undef rz_malloc
#define rz_malloc(size) web_runtime_malloc(size)
#endif

/* Include the generated code in the same translation unit as the runtime state. */
#define main rizz_generated_main
#include "model.c"
#undef main

#ifdef __wasm32__
#undef rz_malloc

// On wasm32 the closure header is 12 bytes and its boxed arguments start at
// offset 16. Round allocation sizes up to cover the alignment padding.
static void *web_runtime_malloc(size_t size)
{
    size_t alignment = _Alignof(rz_box_t);
    return malloc((size + alignment - 1) & ~(alignment - 1));
}
#endif

static bool runtime_initialized;
static rz_channel_t input_channel;
static rz_channel_t list_input_channel;
/* The host owns one reference to each output signal. */
static rz_signal_t *model;
static rz_signal_t *list_model;
static int64_t *list_snapshot_keys;
static size_t list_snapshot_capacity;
static bool list_snapshot_has_data;

void web_start(void)
{
    if (!runtime_initialized) {
        (void)rizz_generated_main();
        input_channel = rz_channel_alloc();
        list_input_channel = rz_channel_alloc();
        runtime_initialized = true;
    }

    if (model == NULL) {
        rz_box_t root = rz_call(rizz_web_model, 1, (rz_box_t[]){rz_make_channel(input_channel)});
        model = (rz_signal_t *)rz_unbox_ptr(root);
    }
    if (list_model == NULL) {
        rz_box_t list_root = rz_call(rizz_web_list_model, 1, (rz_box_t[]){rz_make_channel(list_input_channel)});
        list_model = (rz_signal_t *)rz_unbox_ptr(list_root);
    }
}

void web_step(int32_t delta)
{
    if (model != NULL) {
        rz_step(input_channel, rz_make_int(delta));
    }
}

static int64_t web_read_field(int16_t index)
{
    if (model == NULL) {
        return 0;
    }

    return rz_unbox_int(rz_object_get_field(rz_unbox_ptr(model->head), index));
}

int64_t web_total(void)
{
    return web_read_field(0);
}

int64_t web_doubled(void)
{
    return web_read_field(1);
}

void web_list_step(int32_t op)
{
    if (list_model != NULL) {
        rz_step(list_input_channel, rz_make_int(op));
    }
}

/* Return the count of copied keys in model order, zero when inactive or empty,
 * or -1 if allocation fails or the count or byte size exceeds the ABI limits.
 * Each call invalidates the prior snapshot, including when it fails. */
int32_t web_list_snapshot(void)
{
    list_snapshot_has_data = false;
    if (list_model == NULL) {
        return 0;
    }

    size_t max_capacity = SIZE_MAX / sizeof(*list_snapshot_keys);
    if (max_capacity > INT32_MAX) {
        max_capacity = INT32_MAX;
    }

    size_t count = 0;
    rz_object_t *node = rz_unbox_ptr(list_model->head);
    while (rz_object_tag(node) == RZ_TAG_LIST_CONS) {
        if (count == list_snapshot_capacity) {
            if (count == max_capacity) {
                return -1;
            }
            size_t capacity = list_snapshot_capacity;
            if (capacity == 0) {
                capacity = 16;
            } else if (capacity <= max_capacity / 2) {
                capacity *= 2;
            } else {
                capacity = max_capacity;
            }

            int64_t *keys = realloc(list_snapshot_keys, capacity * sizeof(*keys));
            if (keys == NULL) {
                return -1;
            }
            list_snapshot_keys = keys;
            list_snapshot_capacity = capacity;
        }
        list_snapshot_keys[count++] = rz_unbox_int(rz_object_get_field(node, 0));
        node = rz_unbox_ptr(rz_object_get_field(node, 1));
    }
    list_snapshot_has_data = count > 0;
    return (int32_t)count;
}

/* After a positive count, this is the wasm32 byte address of that many signed
 * 64-bit keys in host-owned memory, valid until the next snapshot or disposal.
 * Returns a null pointer (address zero) when no snapshot data is available. */
const int64_t *web_list_snapshot_data(void)
{
    return list_snapshot_has_data ? list_snapshot_keys : NULL;
}

size_t web_heap_size(void)
{
    return rz_heap_size;
}

void web_dispose(void)
{
    rz_refcount_dec((rz_object_t *)model);
    model = NULL;
    rz_refcount_dec((rz_object_t *)list_model);
    list_model = NULL;
    free(list_snapshot_keys);
    list_snapshot_keys = NULL;
    list_snapshot_capacity = 0;
    list_snapshot_has_data = false;
}

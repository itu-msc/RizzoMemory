#ifdef __wasm32__
#include "allocation.h"

static void *nested_runtime_malloc(size_t size);

#undef rz_malloc
#define rz_malloc(size) nested_runtime_malloc(size)
#endif

#define main rizz_generated_main
#include "nested.c"
#undef main

#ifdef __wasm32__
#undef rz_malloc

// Round up to cover the alignment padding before a closure's boxed arguments.
static void *nested_runtime_malloc(size_t size)
{
    size_t alignment = _Alignof(rz_box_t);
    return malloc((size + alignment - 1) & ~(alignment - 1));
}
#endif

enum { INSTANCE_COUNT = 2, ROW_COUNT = 3 };

typedef struct {
    rz_channel_t input;
    rz_signal_t *signal;
} nested_graph_t;

typedef struct {
    nested_graph_t parent;
    nested_graph_t rows[ROW_COUNT];
} nested_instance_t;

static bool runtime_initialized;
static nested_instance_t instances[INSTANCE_COUNT];

static nested_instance_t *get_instance(int32_t instance)
{
    return instance >= 0 && instance < INSTANCE_COUNT ? &instances[instance] : NULL;
}

static nested_graph_t *get_row(int32_t instance, int32_t key)
{
    nested_instance_t *widget = get_instance(instance);
    return widget != NULL && key >= 1 && key <= ROW_COUNT ? &widget->rows[key - 1] : NULL;
}

static void init_runtime(void)
{
    if (runtime_initialized) {
        return;
    }

    (void)rizz_generated_main();
    // Reserve one channel per graph slot and reuse it across graph lifetimes.
    for (int32_t instance = 0; instance < INSTANCE_COUNT; instance++) {
        nested_instance_t *widget = &instances[instance];
        widget->parent.input = rz_channel_alloc();
        for (int32_t row = 0; row < ROW_COUNT; row++) {
            widget->rows[row].input = rz_channel_alloc();
        }
    }
    runtime_initialized = true;
}

static rz_box_t read_field(const rz_signal_t *signal, int16_t field)
{
    return rz_object_get_field(rz_unbox_ptr(signal->head), field);
}

static void mount_rows(nested_instance_t *widget)
{
    for (int32_t row = 0; row < ROW_COUNT; row++) {
        nested_graph_t *graph = &widget->rows[row];
        rz_box_t root = rz_call(rizz_nested_row_model, 2,
            (rz_box_t[]){rz_make_channel(graph->input), rz_make_int(row + 1)});
        graph->signal = (rz_signal_t *)rz_unbox_ptr(root);
    }
}

static void release_graph(nested_graph_t *graph)
{
    rz_refcount_dec((rz_object_t *)graph->signal);
    graph->signal = NULL;
}

static void unmount_rows(nested_instance_t *widget)
{
    for (int32_t row = 0; row < ROW_COUNT; row++) {
        release_graph(&widget->rows[row]);
    }
}

void nested_start(int32_t instance)
{
    nested_instance_t *widget = get_instance(instance);
    if (widget == NULL || widget->parent.signal != NULL) {
        return;
    }

    init_runtime();
    rz_box_t root = rz_call(rizz_nested_parent_model, 1,
        (rz_box_t[]){rz_make_channel(widget->parent.input)});
    widget->parent.signal = (rz_signal_t *)rz_unbox_ptr(root);
    mount_rows(widget);
}

void nested_dispose(int32_t instance)
{
    nested_instance_t *widget = get_instance(instance);
    if (widget != NULL) {
        unmount_rows(widget);
        release_graph(&widget->parent);
    }
}

int32_t nested_parent(int32_t instance, int32_t field)
{
    nested_instance_t *widget = get_instance(instance);
    if (widget == NULL || widget->parent.signal == NULL || field < 0 || field > 2) {
        return 0;
    }

    return (int32_t)rz_unbox_int(read_field(widget->parent.signal, field));
}

void nested_toggle_children(int32_t instance)
{
    nested_instance_t *widget = get_instance(instance);
    if (widget == NULL || widget->parent.signal == NULL) {
        return;
    }

    rz_box_t event = rz_call(rizz_nested_visibility_toggle, 1, (rz_box_t[]){RZ_UNIT});
    rz_step(widget->parent.input, event);
    if (nested_parent(instance, 0)) {
        mount_rows(widget);
    } else {
        unmount_rows(widget);
    }
}

int32_t nested_row(int32_t instance, int32_t key, int32_t field)
{
    nested_graph_t *row = get_row(instance, key);
    if (row == NULL || row->signal == NULL || field < 0 || field > 1) {
        return 0;
    }

    return (int32_t)rz_unbox_int(read_field(row->signal, field));
}

void nested_edit(int32_t instance, int32_t key, int32_t value)
{
    nested_graph_t *row = get_row(instance, key);
    if (row != NULL && row->signal != NULL) {
        rz_step(row->input, rz_builtin_make_just(rz_make_int(value)));
    }
}

void nested_toggle(int32_t instance, int32_t key)
{
    nested_graph_t *row = get_row(instance, key);
    if (row == NULL || row->signal == NULL) {
        return;
    }

    rz_step(row->input, rz_builtin_make_nothing());
    nested_instance_t *widget = get_instance(instance);
    rz_box_t completions = rz_call(rizz_nested_completions, ROW_COUNT, (rz_box_t[]){
        read_field(widget->rows[0].signal, 1),
        read_field(widget->rows[1].signal, 1),
        read_field(widget->rows[2].signal, 1),
    });
    rz_step(widget->parent.input, completions);
}

int32_t nested_live_signals(void)
{
    return (int32_t)rz_heap_size;
}

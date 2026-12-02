#include <stdint.h>

enum {
    LIVE_NODES,
    ATTACHMENTS,
    STEPS,
    SCANNED_NODES,
    DERIVED_COMPUTATIONS,
    LEFT_COMPUTATIONS,
    RIGHT_COMPUTATIONS,
    DIAMOND_COMPUTATIONS,
    SELECTED_COMPUTATIONS,
    CHILD_COMPUTATIONS,
    STAT_COUNT,
};

#ifdef SHEET_INSTRUMENT
enum { COUNT_L, COUNT_R, COUNT_J, COUNT_S, COUNT_D, COUNT_C, FORMULA_COUNT };
static uint64_t scanned_nodes;
static uint64_t formulas[FORMULA_COUNT];

#define RZ_HEAP_VISIT() (++scanned_nodes)
#ifdef SHEET_SCHEDULER_BUILD
#define RZ_HEAP_STATS 1
#endif
#endif

#define main rizz_generated_main
#ifdef SHEET_INSTRUMENT
#include "spreadsheet-counted.c"
#else
#include "spreadsheet.c"
#endif
#undef main

#ifdef SHEET_SCHEDULER_BUILD
int32_t sheet_scheduler_mode(void)
{
    return RZ_HEAP_SCHEDULER;
}

int32_t sheet_experiment_flags(void)
{
    int32_t flags = RZ_HEAP_DESTINATION | (RZ_HEAP_DEFER_BLOCKS << 1)
        | (RZ_HEAP_STABLE_TAIL << 2) | (RZ_HEAP_CHANNEL_HEADS << 4);
#ifdef RZ_HEAP_SCAN_BUDGET
    flags |= (RZ_HEAP_SCAN_BUDGET < 0 ? 101 : RZ_HEAP_SCAN_BUDGET) << 5;
#endif
    return flags;
}
#endif

enum { CELL_A, CELL_B, CELL_L, CELL_R, CELL_J, CELL_S, CELL_D, CELL_C, COLUMN_COUNT };
enum { SET_A, SET_B, SET_GLOBAL, SET_DISCONNECTED, SET_SELECTOR, SET_ATTACHMENT };
enum { MAX_ROWS = 1280, MAX_ACTIONS = 64, ACTION_WIDTH = 3, INPUT_LIMIT = 10000 };

typedef struct {
    rz_channel_t a_channel, b_channel, selector_channel;
    rz_box_t cells[COLUMN_COUNT];
    int32_t selector;
} sheet_row_t;

static bool runtime_initialized;
static sheet_row_t *sheet_rows;
static int32_t row_count;
static rz_channel_t global_channel, disconnected_channel;
static rz_box_t global_input;
static int32_t disconnected_value, attachments;
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
static rz_channel_t shared_selector_channel;
static int32_t shared_selector_value;
#endif
static uint64_t steps;
static int32_t actions[MAX_ACTIONS][ACTION_WIDTH];
static int32_t *collected;
static int32_t stats[STAT_COUNT];

static rz_box_t retain(rz_box_t box)
{
    rz_refcount_inc_box(box);
    return box;
}

static rz_signal_t *as_signal(rz_box_t box)
{
    return (rz_signal_t *)rz_unbox_ptr(box);
}

static int32_t read_signal(rz_box_t box)
{
    return (int32_t)rz_unbox_int(as_signal(box)->head);
}

static int32_t read_child(const sheet_row_t *row)
{
    return row->cells[CELL_C].as.obj == NULL ? INT32_MIN : read_signal(row->cells[CELL_C]);
}

#ifdef SHEET_INSTRUMENT
enum { TRACE_WIDTH = 4 };
static int32_t watched_row = -1;
static int32_t trace_count;
static int32_t trace[MAX_ACTIONS][TRACE_WIDTH];

static bool trace_signal_updated(const rz_signal_t *signal)
{
#ifdef RZ_HEAP_SCHEDULER
    return rz_signal_updated(signal);
#else
    // The pre-index baseline stores the update flag directly.
    return rz_unbox_int(signal->updated) != 0;
#endif
}

#ifdef SHEET_CLOCK_DELTA_WORKLOAD
static int32_t event_code = -1, event_row;

// The differential runner invokes sheet_apply with one action per call.
int32_t *sheet_event_updates(void)
{
    static int32_t masks[MAX_ROWS];
    for (int32_t i = 0; i < row_count; ++i) {
        int32_t mask = 0;
        if (event_code == SET_ATTACHMENT) {
            if (i == event_row)
                mask = 1 << CELL_C;
        } else if (event_code >= 0) {
            for (int column = 0; column < COLUMN_COUNT; ++column) {
                rz_signal_t *signal = as_signal(sheet_rows[i].cells[column]);
                if (signal != NULL && trace_signal_updated(signal))
                    mask |= 1 << column;
            }
        }
        masks[i] = mask;
    }
    return masks;
}
#endif

int32_t sheet_watch(int32_t row)
{
    if (row < -1 || row >= row_count) {
        return 0;
    }
    watched_row = row;
    trace_count = 0;
    return 1;
}

int32_t *sheet_trace_data(void)
{
    return &trace[0][0];
}

int32_t sheet_trace_count(void)
{
    return trace_count;
}

static void record_trace(int32_t code, int32_t row_index)
{
    if (watched_row < 0) {
        return;
    }
    const sheet_row_t *row = &sheet_rows[watched_row];
    int32_t mask = 0;
    if (code == SET_ATTACHMENT) {
        if (row_index == watched_row) {
            mask = 1 << CELL_C;
        }
    } else {
        const int columns[] = {CELL_J, CELL_S, CELL_C};
        for (size_t i = 0; i < sizeof(columns) / sizeof(columns[0]); ++i) {
            int column = columns[i];
            rz_signal_t *signal = as_signal(row->cells[column]);
            if (signal != NULL && trace_signal_updated(signal)) {
                mask |= 1 << column;
            }
        }
    }
    int32_t *output = trace[trace_count++];
    output[0] = mask;
    output[1] = read_signal(row->cells[CELL_J]);
    output[2] = read_signal(row->cells[CELL_S]);
    output[3] = read_child(row);
}
#endif

static void create_row(sheet_row_t *row, int32_t index)
{
    row->a_channel = rz_channel_alloc();
    row->b_channel = rz_channel_alloc();
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
    row->selector_channel = shared_selector_channel != 0 ? shared_selector_channel : rz_channel_alloc();
#else
    row->selector_channel = rz_channel_alloc();
#endif
    rz_box_t key = rz_make_int(index);
    rz_box_t *cells = row->cells;
    cells[CELL_A] = rz_call(rizz_sheet_input_a, 2, (rz_box_t[]){rz_make_channel(row->a_channel), key});
    cells[CELL_B] = rz_call(rizz_sheet_input_b, 2, (rz_box_t[]){rz_make_channel(row->b_channel), key});
    cells[CELL_L] = rz_call(rizz_sheet_left, 1, (rz_box_t[]){retain(cells[CELL_A])});
    cells[CELL_R] = rz_call(rizz_sheet_right, 1, (rz_box_t[]){retain(cells[CELL_A])});
    cells[CELL_J] = rz_call(rizz_sheet_diamond, 2, (rz_box_t[]){retain(cells[CELL_L]), retain(cells[CELL_R])});
    cells[CELL_S] = rz_call(rizz_sheet_selected, 4, (rz_box_t[]){
        rz_make_channel(row->selector_channel), retain(cells[CELL_A]), retain(cells[CELL_B]), rz_make_int(0),
    });
    cells[CELL_D] = rz_call(rizz_sheet_dependent, 2, (rz_box_t[]){key, retain(global_input)});
    cells[CELL_C] = rz_make_ptr(NULL);
}

static int32_t start_sheet(int32_t rows, bool shared_selector)
{
    if (rows < 1 || rows > MAX_ROWS) {
        return 0;
    }
    if (sheet_rows != NULL) {
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
        if (shared_selector != (shared_selector_channel != 0))
            return 0;
#endif
        return row_count == rows;
    }

    sheet_rows = calloc((size_t)rows, sizeof(*sheet_rows));
    collected = malloc((size_t)rows * COLUMN_COUNT * sizeof(*collected));
    if (sheet_rows == NULL || collected == NULL) {
        free(sheet_rows);
        free(collected);
        sheet_rows = NULL;
        collected = NULL;
        return 0;
    }

    if (!runtime_initialized) {
        rizz_generated_main();
        runtime_initialized = true;
    }
    rz_channel_reset_dynamic();
    steps = 0;
    disconnected_value = 0;
#ifdef SHEET_INSTRUMENT
    scanned_nodes = 0;
    memset(formulas, 0, sizeof(formulas));
#endif
    global_channel = rz_channel_alloc();
    disconnected_channel = rz_channel_alloc();
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
    shared_selector_channel = shared_selector ? rz_channel_alloc() : 0;
    shared_selector_value = 0;
#endif
    global_input = rz_call(rizz_sheet_global, 1, (rz_box_t[]){rz_make_channel(global_channel)});
    for (int32_t row = 0; row < rows; ++row) {
        create_row(&sheet_rows[row], row);
    }
    row_count = rows;
    return 1;
}

int32_t sheet_start(int32_t rows)
{
    return start_sheet(rows, false);
}

#ifdef SHEET_CLOCK_DELTA_WORKLOAD
int32_t sheet_start_shared(int32_t rows)
{
    return start_sheet(rows, true);
}
#endif

void sheet_dispose(void)
{
    if (sheet_rows == NULL) {
        return;
    }
    for (int32_t row = 0; row < row_count; ++row) {
        // Release outputs before the inputs they depend on.
        for (int column = COLUMN_COUNT - 1; column >= 0; --column) {
            rz_refcount_dec_box(sheet_rows[row].cells[column]);
        }
    }
    rz_refcount_dec_box(global_input);
    global_input = rz_make_ptr(NULL);
    free(sheet_rows);
    free(collected);
    sheet_rows = NULL;
    collected = NULL;
    row_count = 0;
    attachments = 0;
#ifdef SHEET_INSTRUMENT
    watched_row = -1;
    trace_count = 0;
#endif
}

int32_t *sheet_tx_data(void)
{
    return &actions[0][0];
}

static bool valid_action(const int32_t action[ACTION_WIDTH])
{
    int32_t code = action[0], row = action[1], value = action[2];
    if (code < SET_A || code > SET_ATTACHMENT) {
        return false;
    }
    bool shared_input = code == SET_GLOBAL || code == SET_DISCONNECTED;
    if (shared_input ? row != 0 : (row < 0 || row >= row_count)) {
        return false;
    }
    if (code >= SET_SELECTOR) {
        return value == 0 || value == 1;
    }
    return value >= -INPUT_LIMIT && value <= INPUT_LIMIT;
}

static bool set_attachment(sheet_row_t *row, int32_t value)
{
    rz_box_t *cells = row->cells;
    bool attached = cells[CELL_C].as.obj != NULL;
    if (attached == (value != 0)) {
        return false;
    }
    if (attached) {
        rz_refcount_dec_box(cells[CELL_C]);
        cells[CELL_C] = rz_make_ptr(NULL);
        --attachments;
    } else {
        cells[CELL_C] = rz_call(rizz_sheet_child, 1, (rz_box_t[]){retain(cells[CELL_S])});
        ++attachments;
    }
    return true;
}

static bool apply_step(int32_t code, int32_t row_index, int32_t value)
{
    rz_channel_t channel;
    int32_t previous;
    switch (code) {
    case SET_GLOBAL:
        channel = global_channel;
        previous = read_signal(global_input);
        break;
    case SET_DISCONNECTED:
        channel = disconnected_channel;
        previous = disconnected_value;
        disconnected_value = value;
        break;
    default: {
        sheet_row_t *row = &sheet_rows[row_index];
        switch (code) {
        case SET_A:
            channel = row->a_channel;
            previous = read_signal(row->cells[CELL_A]);
            break;
        case SET_B:
            channel = row->b_channel;
            previous = read_signal(row->cells[CELL_B]);
            break;
        default:
            channel = row->selector_channel;
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
            if (shared_selector_channel != 0) {
                previous = shared_selector_value;
                shared_selector_value = value;
                break;
            }
#endif
            previous = row->selector;
            row->selector = value;
            break;
        }
        break;
    }
    }
    if (previous == value) {
        return false;
    }
    rz_step(channel, rz_make_int(value));
    ++steps;
    return true;
}

int32_t sheet_apply(int32_t count)
{
#ifdef SHEET_INSTRUMENT
    trace_count = 0;
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
    event_code = -1;
#endif
#endif
    if (sheet_rows == NULL || count < 0 || count > MAX_ACTIONS) {
        return -1;
    }
    for (int32_t i = 0; i < count; ++i) {
        if (!valid_action(actions[i])) {
            return -1;
        }
    }

    int32_t effective = 0;
    for (int32_t i = 0; i < count; ++i) {
        int32_t code = actions[i][0], row = actions[i][1], value = actions[i][2];
        bool changed = code == SET_ATTACHMENT
            ? set_attachment(&sheet_rows[row], value)
            : apply_step(code, row, value);
        if (changed) {
            ++effective;
#ifdef SHEET_INSTRUMENT
            record_trace(code, row);
#ifdef SHEET_CLOCK_DELTA_WORKLOAD
            event_code = code;
            event_row = row;
#endif
#endif
        }
    }
    return effective;
}

int32_t *sheet_collect(int32_t start, int32_t count)
{
    if (start < 0 || start > row_count || count <= 0 || count > row_count - start) {
        return NULL;
    }
    for (int32_t i = 0; i < count; ++i) {
        const sheet_row_t *row = &sheet_rows[start + i];
        int32_t *output = &collected[i * COLUMN_COUNT];
        for (int column = 0; column < CELL_C; ++column) {
            output[column] = read_signal(row->cells[column]);
        }
        output[CELL_C] = read_child(row);
    }
    return collected;
}

static int32_t pack_counter(uint64_t count)
{
    return count > INT32_MAX ? INT32_MAX : (int32_t)count;
}

#if defined(SHEET_INSTRUMENT) && defined(SHEET_SCHEDULER_BUILD)
int32_t *sheet_scheduler_stats_data(void)
{
    // Field order matches schedulerStats in the Node benchmark.
    static int32_t data[7];
    data[0] = pack_counter(rz_heap_stats.edge_links);
    data[1] = pack_counter(rz_heap_stats.edge_unlinks);
    data[2] = pack_counter(rz_heap_stats.enqueues);
    data[3] = pack_counter(rz_heap_stats.fallbacks);
    data[4] = pack_counter(rz_heap_stats.relabels);
    data[5] = pack_counter(rz_heap_stats.live_edges);
    data[6] = pack_counter(rz_heap_stats.index_bytes);
    return data;
}
#endif

#if defined(SHEET_INSTRUMENT) && defined(SHEET_SCHEDULER_BUILD)
int32_t *sheet_destination_stats_data(void)
{
    static int32_t data[2];
    data[0] = pack_counter(rz_heap_stats.destination_attempts);
    data[1] = pack_counter(rz_heap_stats.destination_hits);
    return data;
}
#endif

#if defined(SHEET_INSTRUMENT) && defined(SHEET_CLOCK_DELTA_STATS)
int32_t *sheet_clock_delta_stats_data(void)
{
    // Field order matches clockDeltaStats in the Node benchmark.
    static int32_t data[24];
    data[0] = pack_counter(rz_heap_stats.scan_visits);
    data[1] = pack_counter(rz_heap_stats.candidate_visits);
    data[2] = pack_counter(rz_heap_stats.wait_edge_visits);
    data[3] = pack_counter(rz_heap_stats.dependent_edge_visits);
    data[4] = pack_counter(rz_heap_stats.enqueue_attempts);
    data[5] = pack_counter(rz_heap_stats.index_live_bytes);
    data[6] = pack_counter(rz_heap_stats.index_reserved_bytes);
    data[7] = pack_counter(rz_heap_stats.index_peak_bytes);
    data[8] = pack_counter(rz_heap_stats.index_peak_live_bytes);
    data[9] = pack_counter(rz_heap_stats.index_peak_reserved_bytes);
    data[10] = pack_counter(rz_heap_stats.delta_attempts);
    data[11] = pack_counter(rz_heap_stats.delta_refreshes);
    data[12] = pack_counter(rz_heap_stats.delta_nodes);
    data[13] = pack_counter(rz_heap_stats.delta_stable_hits);
    data[14] = pack_counter(rz_heap_stats.delta_spills);
    data[15] = pack_counter(rz_heap_stats.delta_mask_updates);
    data[16] = pack_counter(rz_heap_stats.delta_trigger_adds);
    data[17] = pack_counter(rz_heap_stats.delta_trigger_removes);
    data[18] = pack_counter(rz_heap_stats.delta_scratch_bytes);
    data[19] = pack_counter(rz_heap_stats.delta_scratch_peak_bytes);
    data[20] = pack_counter(rz_heap_stats.delta_refresh_edge_links);
    data[21] = pack_counter(rz_heap_stats.delta_refresh_edge_unlinks);
    data[22] = pack_counter(rz_heap_stats.delta_refresh_trigger_adds);
    data[23] = pack_counter(rz_heap_stats.delta_refresh_trigger_removes);
    return data;
}
#endif

#if defined(SHEET_INSTRUMENT) && defined(SHEET_READY_BLOCK_STATS)
int32_t *sheet_ready_block_stats_data(void)
{
    // Field order matches readyBlockStats in the Node benchmark.
    static int32_t data[17];
    data[0] = pack_counter(rz_heap_stats.relabel_visits);
    data[1] = pack_counter(rz_heap_stats.epoch_reset_visits);
    data[2] = pack_counter(rz_heap_stats.index_clear_visits);
    data[3] = pack_counter(rz_heap_stats.queue_moves);
    data[4] = pack_counter(rz_heap_stats.wait_rehashes);
    data[5] = pack_counter(rz_heap_stats.wait_rehash_slots);
    data[6] = pack_counter(rz_heap_stats.wait_rehash_edges);
    data[7] = pack_counter(rz_heap_stats.block_visits);
    data[8] = pack_counter(rz_heap_stats.order_steps);
    data[9] = pack_counter(rz_heap_stats.tree_steps);
    data[10] = pack_counter(rz_heap_stats.block_splits);
    data[11] = pack_counter(rz_heap_stats.block_merges);
    data[12] = pack_counter(rz_heap_stats.block_redistributions);
    data[13] = pack_counter(rz_heap_stats.block_moves);
    data[14] = pack_counter(rz_heap_stats.block_activations);
    data[15] = pack_counter(rz_heap_stats.block_count);
    data[16] = pack_counter(rz_heap_stats.block_peak_bytes);
    return data;
}
#endif

#if defined(SHEET_INSTRUMENT) && defined(SHEET_READY_BLOCK_STATS)
int32_t *sheet_adaptive_stats_data(void)
{
    static int32_t data[4];
    data[0] = pack_counter(rz_heap_stats.budget_seed_scans);
    data[1] = pack_counter(rz_heap_stats.budget_notify_scans);
    data[2] = pack_counter(rz_heap_stats.budget_forced_scans);
    data[3] = pack_counter(rz_heap_stats.discarded_candidates);
    return data;
}
#endif

// Live nodes and attachments are current counts. The remaining fields accumulate
// since start. Scan visits and actual formula calls are available in the counted build.
int32_t *sheet_stats_data(void)
{
    stats[LIVE_NODES] = pack_counter(rz_heap_size);
    stats[ATTACHMENTS] = attachments;
    stats[STEPS] = pack_counter(steps);
#ifdef SHEET_INSTRUMENT
    stats[SCANNED_NODES] = pack_counter(scanned_nodes);
    uint64_t total = 0;
    for (int formula = 0; formula < FORMULA_COUNT; ++formula) {
        total += formulas[formula];
    }
    stats[DERIVED_COMPUTATIONS] = pack_counter(total);
    stats[LEFT_COMPUTATIONS] = pack_counter(formulas[COUNT_L]);
    stats[RIGHT_COMPUTATIONS] = pack_counter(formulas[COUNT_R]);
    stats[DIAMOND_COMPUTATIONS] = pack_counter(formulas[COUNT_J]);
    stats[SELECTED_COMPUTATIONS] = pack_counter(formulas[COUNT_S]);
    stats[CHILD_COMPUTATIONS] = pack_counter(formulas[COUNT_C]);
#endif
    return stats;
}

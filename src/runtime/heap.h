#pragma once

#include "allocation.h"
#include "core.h"
#include "later.h"
#include "channel.h"
#include "os.h"

#ifndef RZ_HEAP_DESTINATION_HO
#define RZ_HEAP_DESTINATION_HO 0
#endif

#ifndef RZ_HEAP_DELAY_FUSION
#define RZ_HEAP_DELAY_FUSION 0
#endif

#ifndef RZ_HEAP_TAIL_REPLACEMENT
#define RZ_HEAP_TAIL_REPLACEMENT 0
#endif

#if RZ_HEAP_DESTINATION && (defined(RZ_HEAP_STATS) || defined(__RZ_DEBUG_INFO))
#include <assert.h>
#endif

/* TODO: assume some has tag 1 */
#define RZ_TAG_SOME 1

#ifndef RZ_HEAP_SCHEDULER
#define RZ_HEAP_SCHEDULER 0
#endif

#ifndef RZ_HEAP_CHANNEL_HEADS
#define RZ_HEAP_CHANNEL_HEADS 0
#endif

#ifndef RZ_HEAP_DEFER_BLOCKS
#define RZ_HEAP_DEFER_BLOCKS 0
#endif

#ifndef RZ_HEAP_STABLE_TAIL
#define RZ_HEAP_STABLE_TAIL 0
#endif

#if RZ_HEAP_SCHEDULER < 0 || RZ_HEAP_SCHEDULER > 4
#error "RZ_HEAP_SCHEDULER must be 0, 1, 2, 3, or 4"
#endif

typedef struct rz_heap_edge rz_heap_edge_t;
#if RZ_HEAP_SCHEDULER == 4
typedef struct rz_heap_block rz_heap_block_t;
#endif

typedef struct rz_signal
{
    rz_header_t _base;
    rz_box_t head, tail;
    union
    {
        /* The compiler can reuse a five-field constructor allocation as a signal. */
        rz_box_t storage[3];
        struct
        {
            struct rz_signal *prev, *next;
            uint32_t updated_epoch;
#if RZ_HEAP_SCHEDULER != 0
#if RZ_HEAP_SCHEDULER == 4
            uint8_t block_slot, queue_pos;
            rz_heap_block_t *block;
#else
            uint32_t queue_pos;
            uint64_t order;
#endif
            rz_heap_edge_t *subscriptions, *dependents;
#endif
        };
    };
#ifdef __RZ_DEBUG_INFO
    rz_box_t debug_index;
#endif
} rz_signal_t;

#define RZ_SIGNAL_BYTES (sizeof(rz_object_t) + 5 * sizeof(rz_box_t))
_Static_assert(offsetof(rz_signal_t, head) == offsetof(rz_object_fields_t, fields),
               "signal head must be constructor field 0");
_Static_assert(offsetof(rz_signal_t, tail) == offsetof(rz_signal_t, head) + sizeof(rz_box_t),
               "signal tail must be constructor field 1");
#ifdef __RZ_DEBUG_INFO
_Static_assert(offsetof(rz_signal_t, debug_index) == RZ_SIGNAL_BYTES,
               "signal debug index must be constructor field 5");
_Static_assert(sizeof(rz_signal_t) == RZ_SIGNAL_BYTES + sizeof(rz_box_t),
               "debug signal needs six constructor fields");
#else
_Static_assert(sizeof(rz_signal_t) == RZ_SIGNAL_BYTES,
               "signal must fit in five constructor fields");
#endif

#define RZ_HEAP_SENTINEL_TAG 255

static rz_signal_t rz_heap_head = {
    ._base = {.num_fields = 0, .tag = RZ_HEAP_SENTINEL_TAG, .obj_type = RZ_SIGNAL, .refcount = -1},
    .head = {.kind = RZ_BOX_INT, .as.i64 = 0},
    .tail = {.kind = RZ_BOX_PTR, .as.obj = &RZ_NEVER_OBJ},
};

static rz_signal_t rz_heap_tail = {
    ._base = {.num_fields = 0, .tag = RZ_HEAP_SENTINEL_TAG, .obj_type = RZ_SIGNAL, .refcount = -1},
    .head = {.kind = RZ_BOX_INT, .as.i64 = 0},
    .tail = {.kind = RZ_BOX_PTR, .as.obj = &RZ_NEVER_OBJ},
#if RZ_HEAP_SCHEDULER != 0 && RZ_HEAP_SCHEDULER != 4
    .order = UINT64_MAX,
#endif
};

rz_signal_t *rz_heap_base = &rz_heap_head;
rz_signal_t *rz_heap_cursor = &rz_heap_tail;
size_t rz_heap_size = 0;
static uint32_t rz_heap_epoch;
static bool rz_heap_updating;
#ifdef __RZ_DEBUG_INFO
uint64_t rz_debug_signal_next_index = 0;
#endif

#ifdef RZ_HEAP_STATS
static struct
{
    uint64_t edge_links, edge_unlinks, enqueues, fallbacks, relabels;
    uint64_t relabel_visits, epoch_reset_visits, index_clear_visits, queue_moves;
    uint64_t wait_rehashes, wait_rehash_slots, wait_rehash_edges;
    uint64_t wait_head_visits, wait_head_links, wait_head_unlinks, live_wait_heads;
    uint64_t wait_rehash_heads, wait_bucket_bytes, wait_head_bytes;
    uint64_t block_visits, order_steps, tree_steps, block_splits, block_merges;
    uint64_t block_redistributions, block_moves, block_activations;
    uint64_t block_count, block_bytes, block_peak_bytes;
    uint64_t live_edges, index_bytes;
    uint64_t scan_visits, candidate_visits, wait_edge_visits, dependent_edge_visits, enqueue_attempts;
    uint64_t index_live_bytes, index_reserved_bytes;
    uint64_t index_peak_bytes, index_peak_live_bytes, index_peak_reserved_bytes;
    uint64_t delta_attempts, delta_refreshes, delta_nodes, delta_stable_hits, delta_spills;
    uint64_t delta_mask_updates, delta_trigger_adds, delta_trigger_removes;
    uint64_t delta_refresh_edge_links, delta_refresh_edge_unlinks;
    uint64_t delta_refresh_trigger_adds, delta_refresh_trigger_removes;
    uint64_t delta_scratch_bytes, delta_scratch_peak_bytes;
    uint64_t stable_tail_checks, stable_tail_skips, stable_tail_nodes;
    uint64_t destination_attempts, destination_hits;
} rz_heap_stats;
#define RZ_HEAP_STAT(field, op, value) (rz_heap_stats.field op (value))
#else
#define RZ_HEAP_STAT(field, op, value) ((void)0)
#endif

#if RZ_HEAP_SCHEDULER != 0
#include "heap_index.h"
#endif

static inline bool rz_signal_updated(const rz_signal_t *sig)
{
    return sig->updated_epoch != 0 && sig->updated_epoch == rz_heap_epoch;
}

static inline void rz_heap_init(void)
{
#if RZ_HEAP_SCHEDULER != 0
    rz_heap_index_init();
#endif
#ifdef RZ_HEAP_STATS
    memset(&rz_heap_stats, 0, sizeof(rz_heap_stats));
#endif
    rz_heap_head.next = &rz_heap_tail;
    rz_heap_tail.prev = &rz_heap_head;

    rz_heap_base = &rz_heap_head;
    rz_heap_cursor = &rz_heap_tail;
    rz_heap_size = 0;
    rz_heap_epoch = 0;
}

static inline void rz_remove_signal_node(rz_signal_t *sig)
{
    if (sig->prev == NULL)
        return;

#if RZ_HEAP_SCHEDULER != 0
#if RZ_HEAP_SCHEDULER == 4
    rz_heap_block_remove(sig);
#endif
#if RZ_HEAP_SCHEDULER >= 3
    if (sig->queue_pos == RZ_HEAP_UNINDEXED)
        sig->queue_pos = 0;
    else
#endif
    {
#if RZ_HEAP_SCHEDULER != 4
        rz_heap_queue_remove(sig);
#endif
        rz_heap_detach(sig);
    }
#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_retire_source(sig);
#endif
    /* Installed clock references own their source through the Later value. */
    if (sig->dependents != NULL)
        rz_heap_index_disable();
#endif
    sig->prev->next = sig->next;
    sig->next->prev = sig->prev;

    if (rz_heap_cursor == sig)
        rz_heap_cursor = sig->next;
    sig->prev = NULL;
    sig->next = NULL;
    rz_heap_size--;
}

static inline void rz_insert_signal_node(rz_signal_t *sig)
{
    rz_signal_t *prev = rz_heap_cursor->prev;
    rz_signal_t *next = rz_heap_cursor;
#if RZ_HEAP_SCHEDULER == 4
    if (rz_heap_index_available
#if RZ_HEAP_DEFER_BLOCKS
        && rz_heap_transitioning == NULL
#endif
        && !rz_heap_block_insert(sig, prev, next))
        rz_heap_index_disable();
#elif RZ_HEAP_SCHEDULER != 0
    sig->order = rz_heap_insert_order(prev, next);
#endif
    sig->prev = prev;
    sig->next = next;
    next->prev = sig;
    prev->next = sig;
    rz_heap_size++;
#if RZ_HEAP_SCHEDULER != 0
#if RZ_HEAP_SCHEDULER >= 3
    if (rz_heap_transitioning != NULL && rz_heap_index_available)
    {
        sig->queue_pos = RZ_HEAP_UNINDEXED;
        return;
    }
#endif
    rz_heap_attach(sig);
#endif
}

static inline rz_object_t *rz_reuse_signal(rz_object_t *obj, rz_box_t head, rz_box_t tail)
{
#ifdef __RZ_DEBUG_INFO
    if (obj != NULL && obj->header.num_fields < 6)
    {
        /* The old payload was already released by rz_reset_object. */
        rz_free(obj);
        obj = NULL;
    }
#endif
    rz_signal_t *sig = obj == NULL ? rz_malloc(sizeof(*sig)) : (rz_signal_t *)obj;
    *sig = (rz_signal_t){
        ._base = {.num_fields = (sizeof(*sig) - sizeof(rz_object_t)) / sizeof(rz_box_t),
                  .tag = 0, .obj_type = RZ_SIGNAL, .refcount = 1},
        .head = head,
        .tail = tail,
#ifdef __RZ_DEBUG_INFO
        .debug_index = rz_make_int(rz_debug_signal_next_index++),
#endif
    };
    rz_insert_signal_node(sig);
    return (rz_object_t *)sig;
}

/* Insert a new signal immediately before the heap cursor. */
static rz_object_t *rz_signal_ctor(rz_box_t head, rz_box_t tail)
{
    return rz_reuse_signal(NULL, head, tail);
}

static inline rz_box_t rz_make_ptr_sig(rz_object_t *sig)
{
    return (rz_box_t){.kind = RZ_BOX_PTR, .as.obj = sig};
}

#if RZ_HEAP_DESTINATION
/* Only terminal result expressions of a claimed callee may return this marker.
   The root heap advance consumes the slot after the call and its cleanup finish. */
static inline rz_box_t rz_destination_signal(rz_destination_t *dest, rz_box_t head, rz_box_t tail)
{
    if (dest == NULL)
        return rz_make_ptr_sig(rz_signal_ctor(head, tail));
#if defined(RZ_HEAP_STATS) || defined(__RZ_DEBUG_INFO)
    assert(!dest->filled);
#endif
    dest->head = head;
    dest->tail = tail;
    dest->filled = true;
    return rz_make_ptr(NULL);
}

static inline rz_box_t rz_destination_reuse_signal(rz_destination_t *dest, rz_object_t *reset, rz_box_t head, rz_box_t tail)
{
    if (reset != NULL)
        return rz_make_ptr_sig(rz_reuse_signal(reset, head, tail));
    return rz_destination_signal(dest, head, tail);
}
#endif

static inline void rz_signal_free(rz_object_t *obj)
{
    rz_signal_t *sig = (rz_signal_t *)obj;
    rz_remove_signal_node(sig);
    rz_refcount_dec_box(sig->head);
    rz_refcount_dec_box(sig->tail);
    rz_free(sig);
}

static rz_object_t *rz_reset_signal(rz_object_t *obj)
{
    if (obj->header.refcount != 1)
    {
        rz_refcount_dec(obj);
        return NULL;
    }

    rz_signal_t *sig = (rz_signal_t *)obj;
    rz_remove_signal_node(sig);
    rz_refcount_dec_box(sig->head);
    rz_refcount_dec_box(sig->tail);
    sig->head = RZ_UNIT;
    sig->tail = RZ_NEVER;
    sig->updated_epoch = 0;
    return obj;
}

static inline rz_box_t rz_signal_eq(rz_object_t *a, rz_object_t *b) 
{
    if (rz_object_get_type(a) != RZ_SIGNAL || rz_object_get_type(b) != RZ_SIGNAL) 
        return rz_make_ptr(rz_bool_ctor(false));
    
    rz_signal_t *sig_a = (rz_signal_t *)a;
    rz_signal_t *sig_b = (rz_signal_t *)b;

    rz_object_t *heads_equal = rz_unbox_ptr(rz_eq(sig_a->head, sig_b->head));
    rz_object_t *tails_equal = rz_unbox_ptr(rz_eq(sig_a->tail, sig_b->tail));
    bool res = rz_object_tag(heads_equal) == RZ_TAG_BOOL_TRUE 
               && rz_object_tag(tails_equal) == RZ_TAG_BOOL_TRUE;
    return rz_make_ptr(rz_bool_ctor(res));
}

/*   |------------------------------|
     |      REACTIVE SEMANTICS      |
     |      ...                     |
     |------------------------------|
*/

static bool rz_ticked(rz_object_t *later, rz_channel_t chan, rz_box_t v);
static void rz_heap_update(rz_channel_t chan, rz_box_t v);
static rz_box_t rz_advance(rz_object_t *later, rz_channel_t chan, rz_box_t v);
#if RZ_HEAP_DESTINATION
static rz_box_t rz_advance_destination(rz_object_t *later, rz_channel_t chan, rz_box_t v, rz_destination_t *dest);
#endif
static inline rz_box_t rz_advance_delayed(rz_box_t delayed);

#if RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
static bool rz_destination_is_adapter(rz_fun *fn);

/* Forward the root destination through at most one compiler-marked adapter. */
static rz_box_t rz_advance_root_destination(rz_object_t *later, rz_channel_t chan, rz_box_t v, rz_destination_t *dest)
{
    if (rz_object_tag(later) != RZ_TAG_LATER_APP)
        return rz_advance_destination(later, chan, v, dest);

    rz_box_t delayed_fun = rz_object_get_field(later, 0);
    rz_refcount_inc_box(delayed_fun);
    rz_box_t fun = rz_advance_delayed(delayed_fun);
    rz_box_t arg_later = rz_object_get_field(later, 1);
    rz_refcount_inc_box(arg_later);
    rz_refcount_dec(later);
    rz_box_t arg = rz_advance(rz_unbox_ptr(arg_later), chan, v);

    rz_object_t *fun_obj = rz_unbox_ptr(fun);
    rz_function_t *outer = rz_unbox_fun(fun);
    if (rz_object_get_type(fun_obj) == RZ_PARTIAL_APP &&
        rz_function_get_arity(outer) == 2 &&
        outer->_base.header.num_fields == 1 &&
        rz_destination_is_adapter(outer->fun))
    {
        rz_box_t captured = ARGS_OF(outer)->args[0];
        rz_refcount_inc_box(captured);
        rz_refcount_dec(fun_obj);
        return rz_apply1_destination(rz_unbox_ptr(captured), arg, dest);
    }
    return rz_apply1_destination(fun_obj, arg, dest);
}
#endif

#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
static rz_fun *rz_delay_fusion_target(rz_fun *fn);

/* Only certified thunks that return an exact one-capture PAP may skip forcing
   the thunk and allocating that PAP. A failed check leaves the root untouched. */
static bool rz_try_advance_root_delay_fusion(rz_object_t *later, rz_channel_t chan, rz_box_t v,
#if RZ_HEAP_DESTINATION
                                            rz_destination_t *dest,
#endif
                                            rz_box_t *result)
{
    if (rz_object_get_type(later) != RZ_OBJECT ||
        rz_object_tag(later) != RZ_TAG_LATER_APP || later->header.num_fields != 2)
        return false;

    rz_box_t delayed = rz_object_get_field(later, 0);
    if (delayed.kind != RZ_BOX_PTR || delayed.as.obj == NULL)
        return false;
    rz_object_t *delay = rz_unbox_ptr(delayed);
    if (rz_object_get_type(delay) != RZ_OBJECT ||
        rz_object_tag(delay) != RZ_TAG_DELAY || delay->header.num_fields != 1)
        return false;

    rz_box_t thunk_box = rz_object_get_field(delay, 0);
    if (thunk_box.kind != RZ_BOX_PTR || thunk_box.as.obj == NULL)
        return false;
    rz_object_t *thunk_obj = rz_unbox_ptr(thunk_box);
    if (rz_object_get_type(thunk_obj) != RZ_PARTIAL_APP ||
        thunk_obj->header.refcount <= 0 || thunk_obj->header.num_fields != 1)
        return false;
    rz_function_t *thunk = rz_unbox_fun(thunk_box);
    if (rz_function_get_arity(thunk) != 2)
        return false;
    rz_fun *target = rz_delay_fusion_target(thunk->fun);
    if (target == NULL)
        return false;
#if RZ_HEAP_DESTINATION && RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
    if (rz_destination_is_adapter(target))
        return false;
#endif

#ifdef RZ_HEAP_DELAY_FUSION_HIT
    RZ_HEAP_DELAY_FUSION_HIT();
#endif
    /* Match the ownership order of forcing Delay, then advancing the argument.
       The capture replaces the owned capture of the eliminated result PAP. */
    rz_refcount_inc(delay);
    rz_refcount_inc(thunk_obj);
    rz_refcount_dec(delay);
    rz_box_t capture = ARGS_OF(thunk)->args[0];
    rz_refcount_inc_box(capture);
    rz_refcount_dec(thunk_obj);

    rz_box_t arg_later = rz_object_get_field(later, 1);
    rz_refcount_inc_box(arg_later);
    rz_refcount_dec(later);
    rz_box_t arg = rz_advance(rz_unbox_ptr(arg_later), chan, v);
#if RZ_HEAP_DESTINATION
    *result = rz_call_destination(target, 2, (rz_box_t[]){capture, arg}, dest);
#else
    *result = target(2, (rz_box_t[]){capture, arg});
#endif
    return true;
}
#endif

#if RZ_HEAP_DESTINATION && RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)
static rz_fun *rz_tail_replacement_formula(rz_fun *fn);

/* The compiler certifies the exact borrowed Int formula and the unchanged
   tail. Check the live graph before detaching the owner or releasing its head. */
static rz_fun *rz_check_root_tail_replacement(rz_signal_t *sig, rz_box_t args[2])
{
    if (sig->head.kind != RZ_BOX_INT)
        return NULL;
    rz_box_t root = sig->tail;
    if (root.kind != RZ_BOX_PTR || root.as.obj == NULL)
        return NULL;
    rz_object_t *app = root.as.obj;
    if (rz_object_get_type(app) != RZ_OBJECT ||
        rz_object_tag(app) != RZ_TAG_LATER_APP ||
        app->header.num_fields != 2 || app->header.refcount != 1)
        return NULL;
    rz_box_t delay_box = rz_object_get_field(app, 0);
    if (delay_box.kind != RZ_BOX_PTR || delay_box.as.obj == NULL)
        return NULL;
    rz_object_t *delay = delay_box.as.obj;
    if (rz_object_get_type(delay) != RZ_OBJECT ||
        rz_object_tag(delay) != RZ_TAG_DELAY ||
        delay->header.num_fields != 1 || delay->header.refcount != 1)
        return NULL;
    rz_box_t thunk_box = rz_object_get_field(delay, 0);
    if (thunk_box.kind != RZ_BOX_PTR || thunk_box.as.obj == NULL)
        return NULL;
    rz_object_t *thunk_obj = thunk_box.as.obj;
    if (rz_object_get_type(thunk_obj) != RZ_PARTIAL_APP ||
        thunk_obj->header.num_fields != 1 || thunk_obj->header.refcount != 1)
        return NULL;
    rz_function_t *thunk = rz_unbox_fun(thunk_box);
    if (rz_function_get_arity(thunk) != 2)
        return NULL;
    rz_fun *formula = rz_tail_replacement_formula(thunk->fun);
    if (formula == NULL)
        return NULL;
    rz_box_t capture = ARGS_OF(thunk)->args[0];
    if (capture.kind != RZ_BOX_INT)
        return NULL;
    rz_box_t tail_box = rz_object_get_field(app, 1);
    if (tail_box.kind != RZ_BOX_PTR || tail_box.as.obj == NULL)
        return NULL;
    rz_object_t *source_tail = tail_box.as.obj;
    if (rz_object_get_type(source_tail) != RZ_OBJECT ||
        rz_object_tag(source_tail) != RZ_TAG_LATER_TAIL ||
        source_tail->header.num_fields != 1 || source_tail->header.refcount != 1)
        return NULL;
    rz_box_t source_box = rz_object_get_field(source_tail, 0);
    if (source_box.kind != RZ_BOX_PTR || source_box.as.obj == NULL ||
        rz_object_get_type(source_box.as.obj) != RZ_SIGNAL ||
        rz_object_tag(source_box.as.obj) != 0 || source_box.as.obj->header.refcount <= 0)
        return NULL;
    rz_signal_t *source = (rz_signal_t *)source_box.as.obj;
    if (source == sig || source->prev == NULL || source->next == NULL ||
        !rz_signal_updated(source) || source->head.kind != RZ_BOX_INT)
        return NULL;

    args[0] = capture;
    args[1] = source->head;
    return formula;
}
#endif

static void rz_heap_advance_current(rz_channel_t chan, rz_box_t v)
{
#ifdef RZ_HEAP_VISIT
    RZ_HEAP_VISIT();
#endif
    rz_signal_t *sig = rz_heap_cursor;
    rz_object_t *tail = rz_unbox_ptr(sig->tail);
    if (!rz_ticked(tail, chan, v))
        return;

#if RZ_HEAP_DESTINATION && RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)
    rz_box_t replacement_args[2];
    rz_fun *replacement_formula = rz_check_root_tail_replacement(sig, replacement_args);
#endif

#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_transitioning = sig;
#ifdef RZ_HEAP_STATS
    uint64_t previous_delta_changes = rz_heap_delta_changes();
#endif
#elif RZ_HEAP_SCHEDULER != 0
    rz_heap_detach(sig);
#endif
    rz_refcount_dec_box(sig->head);
#if RZ_HEAP_DESTINATION
    rz_destination_t dest = {0};
    RZ_HEAP_STAT(destination_attempts, +=, 1);
#if (RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)) || \
    (RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA))
    rz_box_t result;
#if RZ_HEAP_TAIL_REPLACEMENT && defined(RZ_TAIL_REPLACEMENT_METADATA)
    if (replacement_formula != NULL)
    {
#ifdef RZ_HEAP_TAIL_REPLACEMENT_HIT
        RZ_HEAP_TAIL_REPLACEMENT_HIT();
#endif
        /* Both arguments are immediate. Transfer the existing tail ownership
           to the destination without decrementing or rebuilding the graph. */
        rz_box_t head = replacement_formula(2, replacement_args);
        result = rz_destination_signal(&dest, head, sig->tail);
    }
    else
#endif
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    if (!rz_try_advance_root_delay_fusion(tail, chan, v, &dest, &result))
#endif
#if RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
        result = rz_advance_root_destination(tail, chan, v, &dest);
#else
        result = rz_advance_destination(tail, chan, v, &dest);
#endif
#else
#if RZ_HEAP_DESTINATION_HO && defined(RZ_DESTINATION_HO_ADAPTERS)
    rz_box_t result = rz_advance_root_destination(tail, chan, v, &dest);
#else
    rz_box_t result = rz_advance_destination(tail, chan, v, &dest);
#endif
#endif
#if defined(RZ_HEAP_STATS) || defined(__RZ_DEBUG_INFO)
    assert(dest.filled == (result.kind == RZ_BOX_PTR && rz_unbox_ptr(result) == NULL));
    assert(rz_pending_destination == NULL && rz_pending_destination_fn == NULL);
#endif
    if (dest.filled)
    {
        RZ_HEAP_STAT(destination_hits, +=, 1);
        sig->head = dest.head;
        sig->tail = dest.tail;
        sig->updated_epoch = rz_heap_epoch;
    }
    else
    {
#else
#if RZ_HEAP_DELAY_FUSION && defined(RZ_DELAY_FUSION_METADATA)
    rz_box_t result;
    if (!rz_try_advance_root_delay_fusion(tail, chan, v, &result))
        result = rz_advance(tail, chan, v);
#else
    rz_box_t result = rz_advance(tail, chan, v);
#endif
#endif
    rz_signal_t *advanced = (rz_signal_t *)rz_unbox_ptr(result);
    sig->updated_epoch = rz_heap_epoch;
    rz_refcount_inc_box(advanced->head);
    rz_refcount_inc_box(advanced->tail);
    sig->head = advanced->head;
    sig->tail = advanced->tail;
    rz_refcount_dec_box(result);
#if RZ_HEAP_DESTINATION
    }
#endif

#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_transitioning = NULL;
    rz_heap_delta_update(sig, true);
#ifdef RZ_HEAP_STATS
    if (rz_heap_index_available && previous_delta_changes == rz_heap_delta_changes())
        RZ_HEAP_STAT(delta_stable_hits, +=, 1);
#endif
#elif RZ_HEAP_SCHEDULER != 0
    rz_heap_attach(sig);
#endif
#if RZ_HEAP_SCHEDULER != 0
    rz_heap_notify(sig);
#endif
#if RZ_HEAP_SCHEDULER >= 3
    rz_heap_attach_survivors(sig);
#endif
}

static void rz_heap_scan(rz_channel_t chan, rz_box_t v)
{
    while (rz_heap_cursor != &rz_heap_tail)
    {
        RZ_HEAP_STAT(scan_visits, +=, 1);
        rz_heap_advance_current(chan, v);
        rz_heap_cursor = rz_heap_cursor->next;
    }
}

static void rz_heap_update(rz_channel_t chan, rz_box_t v)
{
    if (rz_heap_updating)
    {
        fprintf(stderr, "Runtime error: nested heap update\n");
        exit(1);
    }
    rz_heap_updating = true;
    if (++rz_heap_epoch == 0)
    {
        for (rz_signal_t *sig = rz_heap_head.next; sig != &rz_heap_tail; sig = sig->next)
        {
            RZ_HEAP_STAT(epoch_reset_visits, +=, 1);
            sig->updated_epoch = 0;
        }
        rz_heap_epoch = 1;
    }

    rz_heap_cursor = rz_heap_head.next;
#if RZ_HEAP_SCHEDULER != 0
    rz_heap_seed(chan);
    for (rz_signal_t *candidate; (candidate = rz_heap_queue_take()) != NULL;)
    {
        rz_heap_cursor = candidate;
        RZ_HEAP_STAT(candidate_visits, +=, 1);
        rz_heap_advance_current(chan, v);
        rz_heap_cursor = rz_heap_cursor->next;
    }
    if (rz_heap_using_candidates)
    {
        rz_heap_using_candidates = false;
        rz_heap_cursor = &rz_heap_tail;
    }
#endif
    rz_heap_scan(chan, v);
    rz_heap_updating = false;
}

/** Checks whether a later value produced a tick on the current time step for the channel [chan]
 *  Takes borrowed references to [later], [chan], and [v]. */
static bool rz_ticked(rz_object_t *later, rz_channel_t chan, rz_box_t v)
{
    switch (rz_object_tag(later))
    {
    case RZ_TAG_LATER_NEVER:
        return false;
    case RZ_TAG_LATER_APP:
    {
        rz_box_t w = rz_object_get_field(later, 1);
        return rz_ticked(w.as.obj, chan, v);
    }
    case RZ_TAG_LATER_WAIT:
    {
        rz_box_t k = rz_object_get_field(later, 0);
        return k.as.i64 == chan;
    }
    case RZ_TAG_LATER_WATCH:
    {
        rz_signal_t *l = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        return rz_signal_updated(l) && RZ_TAG_SOME == rz_object_tag(rz_unbox_ptr(l->head));
    }
    case RZ_TAG_LATER_TAIL:
    {
        rz_signal_t *l = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        return rz_signal_updated(l);
    }
    case RZ_TAG_LATER_SYNC:
    {
        rz_box_t later1 = rz_object_get_field(later, 0);
        rz_box_t later2 = rz_object_get_field(later, 1);
        return rz_ticked(rz_unbox_ptr(later1), chan, v) || rz_ticked(rz_unbox_ptr(later2), chan, v);
    }
    default:
        printf("rz_ticked(%s) - unknown later tag '%d'", __FILE__, rz_object_tag(later));
        exit(1);
    }
}

/** Advances a value of the 'Later' type (watch, wait, tail, sync, laterapp)
 *  which produces a value for that later for the current time step.
 *  Takes an owned reference to [later] and borrowed references to [chan] and [v].
 *  Returns: owned reference to resulting value 
 *  Note: There is no caching of the resulting value. This is a limitation
 */
#if RZ_HEAP_DESTINATION
static rz_box_t rz_advance_destination(rz_object_t *later, rz_channel_t chan, rz_box_t v, rz_destination_t *dest)
#else
static rz_box_t rz_advance(rz_object_t *later, rz_channel_t chan, rz_box_t v)
#endif
{
    switch (rz_object_tag(later))
    {
    case RZ_TAG_LATER_WAIT:
    {
        /* Technically we have already checked (wait k) -> k = chan */
        rz_refcount_inc_box(v);
        rz_refcount_dec(later);
        return v;
    }
    case RZ_TAG_LATER_APP:
    {
        rz_box_t delayed_fun = rz_object_get_field(later, 0);
        rz_refcount_inc_box(delayed_fun);
        rz_box_t fun = rz_advance_delayed(delayed_fun);
        rz_box_t arg_later = rz_object_get_field(later, 1);
        rz_refcount_inc_box(arg_later);
        rz_refcount_dec(later);
        rz_box_t arg = rz_advance(rz_unbox_ptr(arg_later), chan, v);
#if RZ_HEAP_DESTINATION
        return rz_apply1_destination(rz_unbox_ptr(fun), arg, dest);
#else
        return rz_apply1(rz_unbox_ptr(fun), arg);
#endif
    }
    case RZ_TAG_LATER_TAIL:
    {
        rz_box_t l = rz_object_get_field(later, 0);
        rz_refcount_inc_box(l);
        rz_refcount_dec(later);
        return l;
    }
    case RZ_TAG_LATER_WATCH:
    {
        rz_signal_t *l = (rz_signal_t *)rz_unbox_ptr(rz_object_get_field(later, 0));
        rz_object_t *some = rz_unbox_ptr(l->head);
        if (RZ_TAG_SOME != rz_object_tag(some))
        {
            fprintf(stderr, "RUNTIME ERROR: tried to advance signal where head wasn't a SOME");
            exit(1);
        }
        /* assume some -> ctor1(v) */
        rz_box_t v = rz_object_get_field(some, 0);
        rz_refcount_inc_box(v);
        rz_refcount_dec(later);
        return v;
    }
    case RZ_TAG_LATER_SYNC:
    {
        rz_object_t *v1 = rz_unbox_ptr(rz_object_get_field(later, 0));
        rz_object_t *v2 = rz_unbox_ptr(rz_object_get_field(later, 1));
        rz_refcount_inc(v1);
        rz_refcount_inc(v2);
        rz_object_t *ll = rz_reset_object(later);
        bool ticked1 = rz_ticked(v1, chan, v);
        bool ticked2 = rz_ticked(v2, chan, v);
        if (ticked1 && ticked2)
        {
            rz_box_t u1 = rz_advance(v1, chan, v);
            rz_box_t u2 = rz_advance(v2, chan, v);
            rz_object_t *both = rz_reuse_object(ll, RZ_TAG_SYNC_BOTH, 2, (rz_box_t[]){u1, u2});
            return rz_make_ptr(both);
        }
        else if (ticked1)
        {
            rz_refcount_dec(v2);
            rz_box_t u1 = rz_advance(v1, chan, v);
            rz_object_t *left = rz_reuse_object(ll, RZ_TAG_SYNC_LEFT, 1, (rz_box_t[]){u1});
            return rz_make_ptr(left);
        }
        else /* if (ticked2) */
        {
            rz_refcount_dec(v1);
            rz_box_t u2 = rz_advance(v2, chan, v);
            rz_object_t *right = rz_reuse_object(ll, RZ_TAG_SYNC_RIGHT, 1, (rz_box_t[]){u2});
            return rz_make_ptr(right);
        }
    }
    case RZ_TAG_LATER_NEVER: /* never happens*/
    default:
        printf("rz_advance(%s) - unknown later tag '%d'", __FILE__, rz_object_tag(later));
        exit(1);
    }
}

#if RZ_HEAP_DESTINATION
static rz_box_t rz_advance(rz_object_t *later, rz_channel_t chan, rz_box_t v)
{
    return rz_advance_destination(later, chan, v, NULL);
}
#endif

/** Forces a Delayed value (either 'delay' or 'ostar') - NO caching of the resulting values.
 * Takes an owned reference to [delayed]
 */
static inline rz_box_t rz_advance_delayed(rz_box_t delayed) {
    rz_object_t* ptr_delayed = rz_unbox_ptr(delayed);
    switch (rz_object_tag(ptr_delayed)) {
        case RZ_TAG_DELAY: {
            rz_object_t* thunk = rz_unbox_ptr(rz_object_get_field(ptr_delayed, 0));
            rz_refcount_inc(thunk);
            rz_refcount_dec(ptr_delayed);
            return rz_apply1(thunk, RZ_UNIT);
        }
        case RZ_TAG_OSTAR: {
            // typeof OSTAR: Delayed ('a -> 'b) -> Delayed 'a -> Delayed 'b
            rz_box_t operand_left_delay = rz_object_get_field(ptr_delayed, 0);
            rz_box_t operand_right_delay = rz_object_get_field(ptr_delayed, 1);
            rz_refcount_inc_box(operand_left_delay);
            rz_refcount_inc_box(operand_right_delay);
            rz_refcount_dec(ptr_delayed);
            rz_object_t* f =  rz_unbox_ptr(rz_advance_delayed(operand_left_delay));
            rz_box_t operand_right = rz_advance_delayed(operand_right_delay);
            return rz_apply1(f, operand_right);
        }
        default: {
            printf("Unknown delayed tag in 'rz_advance_delayed': %d", rz_object_tag(ptr_delayed));
            exit(1);
        }
    }
    
}

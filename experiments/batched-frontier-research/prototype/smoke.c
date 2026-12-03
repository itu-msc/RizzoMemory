#include <assert.h>
#include "frontier-counts.h"
#include "rizzo.h"

#if RZ_HEAP_SCHEDULER != 4
#error "This probe requires scheduler 4."
#endif

enum { SIGNALS = 1024 };
static rz_signal_t *signals[SIGNALS];
static rz_heap_block_t *blocks[SIGNALS];

static rz_heap_block_t *check_cache(rz_heap_block_t *block)
{
    if (block == NULL)
        return NULL;
    rz_heap_block_t *left = check_cache(block->left);
    rz_heap_block_t *right = check_cache(block->right);
    rz_heap_block_t *expected = left != NULL ? left : block->ready ? block : right;
    assert(block->first_ready == expected);
    return expected;
}

static void check_pops(const bool expected[SIGNALS])
{
    check_cache(rz_heap_block_root);
    for (unsigned i = 0; i < SIGNALS; ++i)
    {
        if (expected[i])
        {
            assert(rz_heap_block_pop() == signals[i]);
            check_cache(rz_heap_block_root);
        }
    }
    assert(rz_heap_block_pop() == NULL);
}

static unsigned signal_index(rz_signal_t *sig)
{
    for (unsigned i = 0; i < SIGNALS; ++i)
        if (signals[i] == sig)
            return i;
    abort();
}

static void check_notify(void)
{
    /* Inject only the target chain for this call. Owners are real linked
       signals; restore the empty target chain before any runtime mutation. */
    bool expected[SIGNALS] = {0};
    size_t block_count = 0;
    for (rz_heap_block_t *b = signals[0]->block; b != NULL; b = b->next)
        blocks[block_count++] = b;
    unsigned gate = rz_heap_block_root->height;
    if (gate < 4)
        gate = 4;
    assert(block_count > gate + 10);
    rz_heap_edge_t edges[SIGNALS];
    unsigned n = 0;
    /* A self WATCH is not eligible, and its integer source head must not
       be unboxed as an Option. */
    edges[n++] = (rz_heap_edge_t){.owner = signals[0], .trigger.mask = RZ_DEP_WATCH};
    for (unsigned i = 0; i < gate; ++i)
        edges[n++] = (rz_heap_edge_t){.owner = blocks[1+i]->signals[0], .trigger.mask = RZ_DEP_TAIL};
    /* Long interval, both ends; then a two-block interval; then a singleton. */
    unsigned pattern[] = {gate+3, gate+2, gate+4, gate+7, gate+8, gate+10, gate+10};
    for (unsigned i = 0; i < sizeof(pattern)/sizeof(*pattern); ++i)
        edges[n++] = (rz_heap_edge_t){
            .owner = blocks[pattern[i]]->signals[0],
            .trigger.mask = RZ_DEP_TAIL | RZ_DEP_WATCH,
        };
    for (unsigned i = 0; i < n; ++i)
    {
        edges[i].next_target = i+1 < n ? &edges[i+1] : NULL;
        if (i != 0)
            expected[signal_index(edges[i].owner)] = true;
    }
    assert(signals[0]->dependents == NULL);
    signals[0]->dependents = edges;
    rz_heap_using_candidates = false;
    rz_heap_notify(signals[0]);
    assert(check_cache(rz_heap_block_root) == NULL);
    rz_heap_using_candidates = true;
    rz_heap_notify(signals[0]);
    signals[0]->dependents = NULL;
    assert(rz_heap_frontier_counts.shortcut_tests == (RZ_HEAP_FRONT_ORDER ? n : 0));
#if RZ_HEAP_INTERVAL_ACTIVATION
    assert(rz_heap_frontier_counts.activation_gate_tests == gate+6);
    assert(rz_heap_frontier_counts.activation_deferred_blocks == 6);
    assert(rz_heap_frontier_counts.activation_interval_flushes == 3);
    assert(rz_heap_frontier_counts.activation_interval_range_repairs == 1);
    assert(rz_heap_frontier_counts.activation_interval_list_visits == 3);
    assert(rz_heap_frontier_counts.activation_interval_visits >= 3);
#else
    assert(rz_heap_frontier_counts.activation_gate_tests == 0);
#endif
    check_pops(expected);

    /* Non-first source: an earlier WATCH with the same integer head must
       be rejected by the ordinary order test before the tag read. */
    rz_heap_edge_t earlier = {.owner = signals[0], .trigger.mask = RZ_DEP_WATCH};
    signals[100]->dependents = &earlier;
    uint64_t shortcut_tests = rz_heap_frontier_counts.shortcut_tests;
    rz_heap_notify(signals[100]);
    signals[100]->dependents = NULL;
    assert(rz_heap_frontier_counts.shortcut_tests == shortcut_tests);
    assert(check_cache(rz_heap_block_root) == NULL);
    rz_heap_notify(signals[100]); /* empty target list */
    rz_heap_using_candidates = false;
}

int main(void)
{
    rz_heap_init();
    rz_channel_t channel = rz_channel_alloc();
    bool expected[SIGNALS];
    for (unsigned i = 0; i < SIGNALS; ++i)
    {
        signals[i] = (rz_signal_t *)rz_unbox_ptr(
            rz_builtin_make_channel_signal(channel, rz_make_int(i)));
        expected[i] = true;
    }
    check_notify();
    uint64_t repairs = rz_heap_frontier_counts.activation_interval_range_repairs;
    rz_heap_seed(channel);
#if RZ_HEAP_INTERVAL_ACTIVATION
    assert(rz_heap_frontier_counts.activation_interval_range_repairs > repairs);
#endif
    check_pops(expected);

    /* Clear and fallback occur only after the batch has repaired its caches. */
    rz_heap_seed(channel);
    rz_heap_index_disable();
    assert(!rz_heap_using_candidates && !rz_heap_index_available);
    assert(rz_heap_block_root == NULL);
    for (unsigned i = 0; i < SIGNALS; ++i)
        rz_refcount_dec((rz_object_t *)signals[i]);
    assert(rz_heap_size == 0);
    puts("Directed activation, order, seed, pop and fallback smoke passed.");
    return 0;
}

#pragma once

/* The block list and the tree's in-order traversal both follow the heap list. */
enum
{
    RZ_HEAP_BLOCK_CAPACITY = 32,
    RZ_HEAP_BLOCK_MIN = RZ_HEAP_BLOCK_CAPACITY / 4,
    RZ_HEAP_BLOCK_MERGE_LIMIT = 3 * RZ_HEAP_BLOCK_CAPACITY / 4,
};

struct rz_heap_block
{
    rz_heap_block_t *prev, *next;
    rz_heap_block_t *parent, *left, *right;
    rz_heap_block_t *first_ready;
    size_t subtree_count;
    unsigned height, count;
    uint32_t ready;
    rz_signal_t *signals[RZ_HEAP_BLOCK_CAPACITY];
};

static rz_heap_block_t *rz_heap_block_root;

static inline size_t rz_heap_block_subtree_count(const rz_heap_block_t *block)
{
    return block == NULL ? 0 : block->subtree_count;
}

static inline unsigned rz_heap_block_height(const rz_heap_block_t *block)
{
    return block == NULL ? 0 : block->height;
}

static inline rz_heap_block_t *rz_heap_block_first_ready(rz_heap_block_t *block)
{
    if (block->left != NULL && block->left->first_ready != NULL)
        return block->left->first_ready;
    if (block->ready != 0)
        return block;
    return block->right == NULL ? NULL : block->right->first_ready;
}

static void rz_heap_block_refresh_ready(rz_heap_block_t *block)
{
    for (; block != NULL; block = block->parent)
    {
        RZ_HEAP_STAT(tree_steps, +=, 1);
        rz_heap_block_t *first = rz_heap_block_first_ready(block);
        if (block->first_ready == first)
            break;
        block->first_ready = first;
    }
}

static void rz_heap_block_refresh(rz_heap_block_t *block)
{
    RZ_HEAP_STAT(tree_steps, +=, 1);
    block->subtree_count = 1 + rz_heap_block_subtree_count(block->left)
                             + rz_heap_block_subtree_count(block->right);
    unsigned left_height = rz_heap_block_height(block->left);
    unsigned right_height = rz_heap_block_height(block->right);
    block->height = 1 + (left_height > right_height ? left_height : right_height);
    block->first_ready = rz_heap_block_first_ready(block);
}

static void rz_heap_block_replace(rz_heap_block_t *block, rz_heap_block_t *replacement)
{
    rz_heap_block_t *parent = block->parent;
    if (parent == NULL)
        rz_heap_block_root = replacement;
    else if (parent->left == block)
        parent->left = replacement;
    else
        parent->right = replacement;
    if (replacement != NULL)
        replacement->parent = parent;
}

static rz_heap_block_t *rz_heap_block_rotate_left(rz_heap_block_t *block)
{
    rz_heap_block_t *right = block->right;
    rz_heap_block_replace(block, right);
    block->right = right->left;
    if (block->right != NULL)
        block->right->parent = block;
    right->left = block;
    block->parent = right;
    rz_heap_block_refresh(block);
    rz_heap_block_refresh(right);
    return right;
}

static rz_heap_block_t *rz_heap_block_rotate_right(rz_heap_block_t *block)
{
    rz_heap_block_t *left = block->left;
    rz_heap_block_replace(block, left);
    block->left = left->right;
    if (block->left != NULL)
        block->left->parent = block;
    left->right = block;
    block->parent = left;
    rz_heap_block_refresh(block);
    rz_heap_block_refresh(left);
    return left;
}

static void rz_heap_block_rebalance(rz_heap_block_t *block)
{
    for (; block != NULL; block = block->parent)
    {
        rz_heap_block_refresh(block);
        unsigned left_height = rz_heap_block_height(block->left);
        unsigned right_height = rz_heap_block_height(block->right);
        if (left_height > right_height + 1)
        {
            rz_heap_block_t *left = block->left;
            if (rz_heap_block_height(left->right) > rz_heap_block_height(left->left))
                rz_heap_block_rotate_left(left);
            block = rz_heap_block_rotate_right(block);
        }
        else if (right_height > left_height + 1)
        {
            rz_heap_block_t *right = block->right;
            if (rz_heap_block_height(right->left) > rz_heap_block_height(right->right))
                rz_heap_block_rotate_right(right);
            block = rz_heap_block_rotate_left(block);
        }
    }
}

static rz_heap_block_t *rz_heap_block_allocate(void)
{
    rz_heap_block_t *block = rz_malloc(sizeof(*block));
    if (block == NULL)
        return NULL;
    *block = (rz_heap_block_t){0};
    rz_heap_account_index_memory(sizeof(*block), 0, false);
    RZ_HEAP_STAT(block_count, +=, 1);
    RZ_HEAP_STAT(block_bytes, +=, sizeof(*block));
#ifdef RZ_HEAP_STATS
    if (rz_heap_stats.block_bytes > rz_heap_stats.block_peak_bytes)
        rz_heap_stats.block_peak_bytes = rz_heap_stats.block_bytes;
#endif
    return block;
}

static void rz_heap_block_free(rz_heap_block_t *block)
{
    rz_heap_account_index_memory(0, sizeof(*block), false);
    RZ_HEAP_STAT(block_count, -=, 1);
    RZ_HEAP_STAT(block_bytes, -=, sizeof(*block));
    rz_free(block);
}

/* A new block is either the first block or the right half of a split. */
static void rz_heap_block_link(rz_heap_block_t *block, rz_heap_block_t *prev)
{
    rz_heap_block_refresh(block);
    if (prev == NULL)
    {
        rz_heap_block_root = block;
        return;
    }

    rz_heap_block_t *next = prev->next;
    block->prev = prev;
    block->next = next;
    prev->next = block;
    if (next != NULL)
        next->prev = block;

    if (prev->right == NULL)
    {
        prev->right = block;
        block->parent = prev;
    }
    else
    {
        /* Here the successor is the leftmost block in prev's right subtree. */
        next->left = block;
        block->parent = next;
    }
    rz_heap_block_rebalance(block->parent);
}

static void rz_heap_block_unlink(rz_heap_block_t *block)
{
    rz_heap_block_t *next = block->next;
    if (block->prev != NULL)
        block->prev->next = next;
    if (next != NULL)
        next->prev = block->prev;

    rz_heap_block_t *repair = block->parent;
    if (block->left == NULL || block->right == NULL)
    {
        rz_heap_block_replace(block, block->left == NULL ? block->right : block->left);
    }
    else
    {
        /* Move the successor node so signal references stay attached to it. */
        repair = next;
        if (next->parent != block)
        {
            repair = next->parent;
            rz_heap_block_replace(next, next->right);
            next->right = block->right;
            next->right->parent = next;
        }
        rz_heap_block_replace(block, next);
        next->left = block->left;
        next->left->parent = next;
    }
    rz_heap_block_rebalance(repair);
    rz_heap_block_free(block);
}

static inline uint32_t rz_heap_block_low_bits(unsigned count)
{
    return count == RZ_HEAP_BLOCK_CAPACITY ? UINT32_MAX : (UINT32_C(1) << count) - 1;
}

static inline void rz_heap_block_set(rz_heap_block_t *block, unsigned slot, rz_signal_t *sig)
{
    block->signals[slot] = sig;
    sig->block = block;
    sig->block_slot = slot + 1;
}

static void rz_heap_block_place(rz_heap_block_t *block, unsigned slot, rz_signal_t *sig)
{
    uint32_t low = rz_heap_block_low_bits(slot);
    block->ready = (block->ready & low) | ((block->ready & ~low) << 1);
    for (unsigned i = block->count; i > slot; i--)
        rz_heap_block_set(block, i, block->signals[i - 1]);
    RZ_HEAP_STAT(block_moves, +=, block->count - slot);
    rz_heap_block_set(block, slot, sig);
    block->count++;
}

/* Resize the left prefix of two consecutive blocks and move its boundary. */
static void rz_heap_block_move_boundary(rz_heap_block_t *left, rz_heap_block_t *right,
                                       unsigned left_count)
{
    unsigned right_count = left->count + right->count - left_count;
    if (left_count < left->count)
    {
        unsigned shift = left->count - left_count;
        for (unsigned i = right->count; i > 0; i--)
            rz_heap_block_set(right, i + shift - 1, right->signals[i - 1]);
        for (unsigned i = 0; i < shift; i++)
        {
            rz_heap_block_set(right, i, left->signals[left_count + i]);
            left->signals[left_count + i] = NULL;
        }
        right->ready = (right->ready << shift) | (left->ready >> left_count);
        left->ready &= rz_heap_block_low_bits(left_count);
        RZ_HEAP_STAT(block_moves, +=, right_count);
    }
    else
    {
        unsigned shift = left_count - left->count;
        for (unsigned i = 0; i < shift; i++)
            rz_heap_block_set(left, left->count + i, right->signals[i]);
        for (unsigned i = 0; i < right_count; i++)
            rz_heap_block_set(right, i, right->signals[i + shift]);
        for (unsigned i = right_count; i < right->count; i++)
            right->signals[i] = NULL;
        left->ready |= (right->ready & rz_heap_block_low_bits(shift)) << left->count;
        right->ready = right_count == 0 ? 0 : right->ready >> shift;
        RZ_HEAP_STAT(block_moves, +=, shift + right_count);
    }
    left->count = left_count;
    right->count = right_count;
}

/* prev and next bound the insertion in the indexed heap order. */
static bool rz_heap_block_insert(rz_signal_t *sig, rz_signal_t *prev, rz_signal_t *next)
{
    rz_heap_block_t *block = prev->block;
    unsigned slot = prev->block_slot;
    if (block == NULL || (block->count == RZ_HEAP_BLOCK_CAPACITY && next->block != NULL
                          && next->block->count < RZ_HEAP_BLOCK_CAPACITY))
    {
        block = next->block;
        if (block != NULL)
            slot = next->block_slot - 1;
    }
    if (block == NULL)
    {
        if (rz_heap_block_root != NULL)
            return false;
        block = rz_heap_block_allocate();
        if (block == NULL)
            return false;
        rz_heap_block_place(block, 0, sig);
        rz_heap_block_link(block, NULL);
        return true;
    }
    if (block->count < RZ_HEAP_BLOCK_CAPACITY)
    {
        rz_heap_block_place(block, slot, sig);
        return true;
    }

    rz_heap_block_t *right = rz_heap_block_allocate();
    if (right == NULL)
        return false;
    unsigned split = RZ_HEAP_BLOCK_CAPACITY / 2;
    /* Leave more room on the side where repeated end insertions can grow. */
    if (slot == 0)
        split = RZ_HEAP_BLOCK_MIN;
    else if (slot == RZ_HEAP_BLOCK_CAPACITY)
        split = RZ_HEAP_BLOCK_MERGE_LIMIT;
    rz_heap_block_move_boundary(block, right, split);
    if (slot < split)
        rz_heap_block_place(block, slot, sig);
    else
        rz_heap_block_place(right, slot - split, sig);
    rz_heap_block_link(right, block);
    RZ_HEAP_STAT(block_splits, +=, 1);
    return true;
}

static void rz_heap_block_remove(rz_signal_t *sig)
{
    rz_heap_block_t *block = sig->block;
    if (block == NULL)
        return;

    unsigned slot = sig->block_slot - 1;
    bool was_ready = block->ready != 0;
    uint32_t low = rz_heap_block_low_bits(slot);
    block->ready = (block->ready & low) | ((block->ready >> 1) & ~low);
    block->count--;
    for (unsigned i = slot; i < block->count; i++)
        rz_heap_block_set(block, i, block->signals[i + 1]);
    RZ_HEAP_STAT(block_moves, +=, block->count - slot);
    block->signals[block->count] = NULL;
    sig->block = NULL;
    sig->block_slot = 0;

    if (block->count == 0)
    {
        rz_heap_block_unlink(block);
        return;
    }
    if (block->count >= RZ_HEAP_BLOCK_MIN || (block->prev == NULL && block->next == NULL))
    {
        if (was_ready && block->ready == 0)
            rz_heap_block_refresh_ready(block);
        return;
    }

    rz_heap_block_t *left = block;
    rz_heap_block_t *right = block->next;
    if (right == NULL || (block->prev != NULL && block->prev->count < right->count))
    {
        left = block->prev;
        right = block;
    }
    unsigned total = left->count + right->count;
    if (total <= RZ_HEAP_BLOCK_MERGE_LIMIT)
    {
        rz_heap_block_move_boundary(left, right, total);
        rz_heap_block_refresh_ready(left);
        rz_heap_block_unlink(right);
        RZ_HEAP_STAT(block_merges, +=, 1);
    }
    else
    {
        rz_heap_block_move_boundary(left, right, total / 2);
        rz_heap_block_refresh_ready(left);
        rz_heap_block_refresh_ready(right);
        RZ_HEAP_STAT(block_redistributions, +=, 1);
    }
}

static size_t rz_heap_block_rank(const rz_heap_block_t *block)
{
    size_t rank = rz_heap_block_subtree_count(block->left);
    while (block->parent != NULL)
    {
        RZ_HEAP_STAT(order_steps, +=, 1);
        const rz_heap_block_t *parent = block->parent;
        if (parent->right == block)
            rank += 1 + rz_heap_block_subtree_count(parent->left);
        block = parent;
    }
    return rank;
}

static bool rz_heap_block_before(const rz_signal_t *a, const rz_signal_t *b)
{
    RZ_HEAP_STAT(order_steps, +=, 1);
    if (a->block == b->block)
        return a->block_slot < b->block_slot;
    if (a->block->next == b->block)
        return true;
    if (b->block->next == a->block)
        return false;
    return rz_heap_block_rank(a->block) < rz_heap_block_rank(b->block);
}

static void rz_heap_block_enqueue(rz_signal_t *sig)
{
    rz_heap_block_t *block = sig->block;
    if (block == NULL)
        return;
    uint32_t bit = UINT32_C(1) << (sig->block_slot - 1);
    uint32_t previous = block->ready;
    if ((previous & bit) != 0)
        return;
    block->ready = previous | bit;
    RZ_HEAP_STAT(enqueues, +=, 1);
    if (previous == 0)
    {
        RZ_HEAP_STAT(block_activations, +=, 1);
        rz_heap_block_refresh_ready(block);
    }
}

static void rz_heap_block_dequeue(rz_signal_t *sig)
{
    rz_heap_block_t *block = sig->block;
    if (block == NULL)
        return;
    uint32_t previous = block->ready;
    block->ready &= ~(UINT32_C(1) << (sig->block_slot - 1));
    if (previous != 0 && block->ready == 0)
        rz_heap_block_refresh_ready(block);
}

static rz_signal_t *rz_heap_block_pop(void)
{
    rz_heap_block_t *block = rz_heap_block_root == NULL ? NULL : rz_heap_block_root->first_ready;
    if (block == NULL)
        return NULL;
    RZ_HEAP_STAT(block_visits, +=, 1);
    rz_signal_t *sig = block->signals[__builtin_ctz(block->ready)];
    rz_heap_block_dequeue(sig);
    return sig;
}

static void rz_heap_block_clear(void)
{
    if (rz_heap_block_root == NULL)
        return;
    rz_heap_block_t *block;
    while ((block = rz_heap_block_root->first_ready) != NULL)
    {
        RZ_HEAP_STAT(block_visits, +=, 1);
        RZ_HEAP_STAT(discarded_candidates, +=, __builtin_popcount(block->ready));
        block->ready = 0;
        rz_heap_block_refresh_ready(block);
    }
}

static void rz_heap_block_release(void)
{
    rz_heap_block_t *block = rz_heap_block_root;
    if (block == NULL)
        return;
    while (block->left != NULL)
        block = block->left;
    rz_heap_block_root = NULL;
    while (block != NULL)
    {
        rz_heap_block_t *next = block->next;
        for (unsigned i = 0; i < block->count; i++)
        {
            block->signals[i]->block = NULL;
            block->signals[i]->block_slot = 0;
        }
        rz_heap_block_free(block);
        block = next;
    }
}

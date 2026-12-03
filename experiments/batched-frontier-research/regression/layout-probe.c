/* Compare persistent layout under identical ready4 configuration flags. */
#include <stddef.h>
#define RZ_HEAP_STATS 1
#include "rizzo.h"
int main(void)
{
    printf("block=%zu signal=%zu edge=%zu stats=%zu\n",
           sizeof(rz_heap_block_t), sizeof(rz_signal_t), sizeof(rz_heap_edge_t), sizeof(rz_heap_stats));
    printf("block offsets: count=%zu ready=%zu first_ready=%zu signals=%zu\n",
           offsetof(rz_heap_block_t, count), offsetof(rz_heap_block_t, ready),
           offsetof(rz_heap_block_t, first_ready), offsetof(rz_heap_block_t, signals));
    printf("signal offsets: head=%zu tail=%zu block=%zu block_slot=%zu\n",
           offsetof(rz_signal_t, head), offsetof(rz_signal_t, tail),
           offsetof(rz_signal_t, block), offsetof(rz_signal_t, block_slot));
}

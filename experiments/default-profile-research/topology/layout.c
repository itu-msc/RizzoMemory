#include "rizzo.h"

int main(void)
{
    printf("{\"pointer_bytes\":%zu,\"box_bytes\":%zu,\"signal_bytes\":%zu,"
           "\"edge_bytes\":%zu,\"block_bytes\":%zu}\n",
           sizeof(void *), sizeof(rz_box_t), sizeof(rz_signal_t),
#if RZ_HEAP_SCHEDULER == 4
           sizeof(rz_heap_edge_t), sizeof(rz_heap_block_t)
#else
           (size_t)0, (size_t)0
#endif
    );
    return 0;
}

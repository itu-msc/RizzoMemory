#include "host.c"
uint64_t destination_attempts(void) { return rz_heap_stats.destination_attempts; }
uint64_t destination_hits(void) { return rz_heap_stats.destination_hits; }
int32_t scheduler_mode(void) { return RZ_HEAP_SCHEDULER; }
int32_t destination_mode(void) { return RZ_HEAP_DESTINATION; }

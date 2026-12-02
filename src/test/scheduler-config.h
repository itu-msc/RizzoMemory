#pragma once

/* Run before the generated model initializes any runtime state. */
static bool print_scheduler_configuration(int argc, char **argv)
{
    if (argc != 2 || strcmp(argv[1], "--configuration") != 0)
        return false;
    printf("%d %d %d %d %d %d\n", RZ_HEAP_SCHEDULER, RZ_HEAP_DESTINATION,
           RZ_HEAP_DEFER_BLOCKS, RZ_HEAP_STABLE_TAIL, RZ_HEAP_CHANNEL_HEADS, RZ_HEAP_SCAN_BUDGET);
    return true;
}

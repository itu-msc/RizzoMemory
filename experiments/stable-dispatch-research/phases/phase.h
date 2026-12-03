#pragma once
#include <signal.h>
#include <stdint.h>
enum { OTHER, QUEUE, NOTIFY, DISPATCH, FORMULA, REFRESH, PHASES };
#ifndef PHASE_MODE
#define PHASE_MODE 0
#endif
static volatile sig_atomic_t phase_current = OTHER;
static uint64_t phase_counts[PHASES];
#if PHASE_MODE
static inline int phase_enter(int phase) {
    int prev = phase_current;
#if PHASE_MODE == 2
    ++phase_counts[phase];
#endif
    phase_current = phase;
    return prev;
}
static inline void phase_leave(int *prev) { phase_current = *prev; }
#define PHASE_SCOPE(p) int phase_previous __attribute__((cleanup(phase_leave))) = phase_enter(p)
#else
#define PHASE_SCOPE(p) ((void)0)
#endif

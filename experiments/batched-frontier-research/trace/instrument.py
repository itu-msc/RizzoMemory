#!/usr/bin/env python3
"""Instrument a scratch extraction of the original B counted archive only."""
import sys
from pathlib import Path
s = Path(sys.argv[1])
def edit(name, changes):
    p=s/name
    t=p.read_text()
    for old,new in changes:
        assert t.count(old)==1, (name,old,t.count(old))
        t=t.replace(old,new)
    p.write_text(t)
edit('src/runtime/heap_blocks.h', [
('    uint32_t ready;', '    uint32_t ready;\n    unsigned trace_id;'),
('static rz_heap_block_t *rz_heap_block_root;', '''static rz_heap_block_t *rz_heap_block_root;
static unsigned trace_next_id;
static bool trace_enabled;
#define T(...) do { if (trace_enabled) fprintf(stderr, __VA_ARGS__); } while (0)
#define ID(b) ((b) ? (b)->trace_id : 0)
static void trace_topology(void) {
    if (!trace_enabled) return;
    rz_heap_block_t *b = rz_heap_block_root;
    if (b) while (b->left) b = b->left;
    T("S %u\\n", ID(rz_heap_block_root));
    for (; b; b=b->next)
        T("N %u %u %08x %u %u %u %u\\n", ID(b), b->count, b->ready,
          ID(b->parent), ID(b->left), ID(b->right), ID(b->first_ready));
    T("Z\\n");
}
static void trace_counters(const char *tag) {
    T("%s %llu %llu %llu %llu %llu %llu %llu %llu\\n", tag,
      (unsigned long long)rz_heap_stats.order_steps,
      (unsigned long long)rz_heap_stats.tree_steps,
      (unsigned long long)rz_heap_stats.block_activations,
      (unsigned long long)rz_heap_stats.block_deactivations,
      (unsigned long long)rz_heap_stats.block_splits,
      (unsigned long long)rz_heap_stats.block_merges,
      (unsigned long long)rz_heap_stats.block_redistributions,
      (unsigned long long)rz_heap_stats.block_moves);
}'''),
('        if (block->first_ready == first)', '        T("R %u %u %u\\n", ID(block), ID(block->first_ready), ID(first));\n        if (block->first_ready == first)'),
('    block->first_ready = rz_heap_block_first_ready(block);','    block->first_ready = rz_heap_block_first_ready(block);\n    T("T %u %u %u %u %u\\n", ID(block), ID(block->parent), ID(block->left), ID(block->right), ID(block->first_ready));'),
('    *block = (rz_heap_block_t){0};','    *block = (rz_heap_block_t){0};\n    block->trace_id = ++trace_next_id;\n    T("A %u\\n", ID(block));'),
('    rz_heap_account_index_memory(0, sizeof(*block), false);','    T("F %u\\n", ID(block));\n    rz_heap_account_index_memory(0, sizeof(*block), false);'),
('        rz_heap_block_root = block;\n        return;', '        rz_heap_block_root = block;\n        trace_topology();\n        return;'),
('    rz_heap_block_rebalance(block->parent);','    rz_heap_block_rebalance(block->parent);\n    trace_topology();'),
('    rz_heap_block_free(block);\n}', '    rz_heap_block_free(block);\n    trace_topology();\n}'),
('    block->count++;','    block->count++;\n    T("I %u %u %u %08x\\n", ID(block), slot, block->count, block->ready);'),
('    right->count = right_count;', '    right->count = right_count;\n    T("M %u %u %u %08x %u %08x\\n", ID(left), ID(right), left->count, left->ready, right->count, right->ready);'),
('    sig->block_slot = 0;\n\n    if (block->count == 0)', '    sig->block_slot = 0;\n    T("D %u %u %u %08x\\n", ID(block), slot, block->count, block->ready);\n\n    if (block->count == 0)'),
('    RZ_HEAP_STAT(order_steps, +=, 1);\n    if (a->block == b->block)', '    RZ_HEAP_STAT(order_steps, +=, 1);\n    T("O %u %u %u %u\\n", ID(a->block), a->block_slot-1, ID(b->block), b->block_slot-1);\n    if (a->block == b->block)'),
('    block->ready = previous | bit;', '    block->ready = previous | bit;\n    T("E %u %u %08x %08x\\n", ID(block), sig->block_slot-1, previous, block->ready);'),
('    if (previous != 0 && block->ready == 0)', '    if (previous != block->ready) T("C %u %u %08x %08x\\n", ID(block), sig->block_slot-1, previous, block->ready);\n    if (previous != 0 && block->ready == 0)'),
('    rz_heap_block_dequeue(sig);\n    return sig;', '    T("P %u %u\\n", ID(block), sig->block_slot-1);\n    rz_heap_block_dequeue(sig);\n    return sig;'),
('        block->ready = 0;','        T("X %u %08x\\n", ID(block), block->ready);\n        block->ready = 0;'),
])
edit('src/runtime/heap.h', [
('    RZ_HEAP_STAT(heap_updates, +=, 1);', '    T("H %llu\\n", (unsigned long long)rz_heap_stats.heap_updates+1);\n    RZ_HEAP_STAT(heap_updates, +=, 1);'),
('    rz_heap_updating = false;\n}', '    rz_heap_updating = false;\n    trace_counters("J");\n}'),
])
edit('web/spreadsheet-host.c', [
('        bool changed = code == SET_ATTACHMENT', '        T("U %d %d %d %d\\n", i, code, row, value);\n        bool changed = code == SET_ATTACHMENT'),
('        if (changed) {\n            ++effective;', '        T("V %d\\n", changed);\n        if (changed) {\n            ++effective;'),
])
edit('driver.c', [
('    write_record(0, rows);', '    trace_enabled = true;\n    trace_topology();\n    trace_counters("K");\n    write_record(0, rows);'),
('        write_record(sheet_apply(n),rows);', '        T("B %d\\n", n);\n        write_record(sheet_apply(n),rows);\n        trace_counters("Q");'),
('    sheet_dispose();', '    trace_enabled = false;\n    sheet_dispose();'),
])

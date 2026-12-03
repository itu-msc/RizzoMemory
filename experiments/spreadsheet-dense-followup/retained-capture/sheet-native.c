#include "spreadsheet-host.c"

int main(void) {
    int rows, n;
    if (scanf("%d", &rows) != 1 || !sheet_start(rows)) return 1;
    while (scanf("%d", &n) == 1) {
        if (n < 0 || n > MAX_ACTIONS) return 2;
        for (int i = 0; i < n; ++i)
            if (scanf("%d %d %d", &actions[i][0], &actions[i][1], &actions[i][2]) != 3) return 3;
        int32_t effective = sheet_apply(n);
        if (effective < 0) return 4;
        int32_t *cells = sheet_collect(0, rows);
        if (fwrite(&effective, sizeof(effective), 1, stdout) != 1 ||
            fwrite(cells, sizeof(*cells), rows * COLUMN_COUNT, stdout) != (size_t)(rows * COLUMN_COUNT)) return 5;
    }
    sheet_dispose();
    if (rz_heap_size || rz_heap_stats.live_edges) return 6;
    return 0;
}

#include "wrap_index.h"

static size_t lower_bound(const size_t *values, size_t count, size_t key) {
    size_t lo = 0;
    size_t hi = count;
    while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (values[mid] < key)
            lo = mid + 1;
        else
            hi = mid;
    }
    return lo;
}

static size_t upper_bound(const size_t *values, size_t count, size_t key) {
    size_t lo = 0;
    size_t hi = count;
    while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (values[mid] <= key)
            lo = mid + 1;
        else
            hi = mid;
    }
    return lo;
}

static size_t logical_line_start(const size_t *newlines, size_t line) {
    return line == 0 ? 0 : newlines[line - 1] + 1;
}

static size_t visual_line_start_index(const size_t *newlines,
                                      const size_t *wraps,
                                      size_t wrap_count,
                                      size_t logical_line) {
    size_t start = logical_line_start(newlines, logical_line);
    return logical_line + lower_bound(wraps, wrap_count, start);
}

size_t wrap_index_visual_line_at(const size_t *newlines, size_t newline_count,
                                 const size_t *wraps, size_t wrap_count,
                                 size_t char_pos) {
    size_t logical_line = lower_bound(newlines, newline_count, char_pos);
    /* A wrap position is the beginning of its visual row, so a point exactly
     * at that position belongs to the new row. */
    return logical_line + upper_bound(wraps, wrap_count, char_pos);
}

size_t wrap_index_line_start(const size_t *newlines, size_t newline_count,
                             const size_t *wraps, size_t wrap_count,
                             size_t visual_line) {
    const size_t logical_line_count = newline_count + 1;
    const size_t total_visual_lines = logical_line_count + wrap_count;
    if (visual_line >= total_visual_lines)
        visual_line = total_visual_lines - 1;

    /* Select the last logical-line start whose cumulative visual index does
     * not exceed VISUAL_LINE.  This is O(log logical lines + log wraps), even
     * for a buffer with millions of rows. */
    size_t lo = 0;
    size_t hi = logical_line_count;
    while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (visual_line_start_index(newlines, wraps,
                                    wrap_count, mid) <= visual_line)
            lo = mid + 1;
        else
            hi = mid;
    }
    size_t logical_line = lo == 0 ? 0 : lo - 1;
    size_t line_start = logical_line_start(newlines, logical_line);
    size_t wrap_begin = lower_bound(wraps, wrap_count, line_start);
    size_t row_in_line = visual_line -
        visual_line_start_index(newlines, wraps,
                                wrap_count, logical_line);
    if (row_in_line == 0) return line_start;
    return wraps[wrap_begin + row_in_line - 1];
}

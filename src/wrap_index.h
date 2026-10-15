#pragma once

#include <stddef.h>

/* Map positions between the buffer's sorted newline and soft-wrap indexes.
 * Newline positions name the newline character; wrap positions name the
 * first character on the continuation row. */
size_t wrap_index_visual_line_at(const size_t *newlines, size_t newline_count,
                                 const size_t *wraps, size_t wrap_count,
                                 size_t char_pos);
size_t wrap_index_line_start(const size_t *newlines, size_t newline_count,
                             const size_t *wraps, size_t wrap_count,
                             size_t visual_line);

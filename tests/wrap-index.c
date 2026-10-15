#include "wrap_index.h"

#include <assert.h>
#include <stdio.h>

int main(void) {
    const size_t newlines[] = {5, 12};
    const size_t wraps[] = {3, 8, 10, 15};
    const size_t expected_starts[] = {0, 3, 6, 8, 10, 13, 15};

    for (size_t visual = 0;
         visual < sizeof(expected_starts) / sizeof(expected_starts[0]);
         visual++) {
        assert(wrap_index_line_start(newlines, 2, wraps, 4, visual) ==
               expected_starts[visual]);
    }
    assert(wrap_index_line_start(newlines, 2, wraps, 4, 100) == 15);

    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 0) == 0);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 3) == 1);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 5) == 1);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 6) == 2);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 8) == 3);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 13) == 5);
    assert(wrap_index_visual_line_at(newlines, 2, wraps, 4, 15) == 6);

    const size_t plain_newlines[] = {2, 5};
    assert(wrap_index_line_start(plain_newlines, 2, NULL, 0, 0) == 0);
    assert(wrap_index_line_start(plain_newlines, 2, NULL, 0, 1) == 3);
    assert(wrap_index_line_start(plain_newlines, 2, NULL, 0, 2) == 6);
    assert(wrap_index_visual_line_at(plain_newlines, 2, NULL, 0, 3) == 1);

    puts("ok: visual line index merges newline and wrap cache boundaries");
    return 0;
}

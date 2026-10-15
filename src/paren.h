#pragma once

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct Buffer Buffer;

/* Register the C-backed matching-parenthesis command. */
void init_paren_bindings(void);
void run_show_paren_native(void);
void clear_show_paren_native(void);
bool show_paren_native_enabled(void);
void update_show_paren_native(void);
void show_paren_native_tick(void);
void show_paren_reset_profile(void);
uint64_t show_paren_fast_skips(void);
bool paren_delimiter_near_point(Buffer *buffer, size_t point,
                                size_t *delimiter_pos);
bool paren_select_matching_delimiter(Buffer *buffer, size_t point);
bool paren_handle_delimiter_click(Buffer *buffer, size_t point,
                                  double monotonic_time);

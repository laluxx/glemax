#pragma once

#include <stdbool.h>
#include <stddef.h>

typedef struct Buffer Buffer;
#include "obsidian.h"
typedef struct Window Window;

/* Where the text of WINDOW is: between the fringes, right of the line numbers
 * if `display-line-numbers' asks for them. */
void line_numbers_init(void);
float window_text_left(const Window *window);
float window_text_width(const Window *window);

/* The numbers of a window while it is being drawn from its top down. */
typedef struct LineNumbers {
  bool due;       // The line that comes next has not been drawn
  int digits;     // 0 without numbers
  bool relative;
  size_t line;    // The next one, counted from 1
  size_t current; // The one point is on
} LineNumbers;

LineNumbers line_numbers_begin(const Window *window, size_t start);
void line_numbers_next(LineNumbers *numbers);
/* Draw the number of the current line left of TEXT_X. */
void line_numbers_draw(LineNumbers *numbers, Font *font, float text_x, float y);

#include "line_numbers.h"

#include "buffer.h"
#include "faces.h"

#include "frame.h"
#include "lisp.h"
#include "wm.h"

#include <stdio.h>
#include <string.h>

/* The value of `display-line-numbers' where WINDOW is: borrowed, or NULL. */
static bool shown(const Window *window, bool *relative) {
  static Lisp symbol;
  if (!window || !window->buffer || window->is_minibuffer)
    return false;
  Lisp value = buffer_local_value(
      lisp_cached_symbol(&symbol, "display-line-numbers"), window->buffer);
  bool on = lisp_is_true(value);
  if (relative) {
    const char *name = lisp_is_symbol(value) ? lisp_symbol_name(value) : NULL;
    *relative = name && (strcmp(name, "relative") == 0 ||
                         strcmp(name, "visual") == 0);
  }
  lisp_drop(&value);
  return on;
}

/* The digits of the last line, so that scrolling does not move the text.  (In
 * Emacs that takes `display-line-numbers-width-start'.) */
static int digits_of(const Buffer *buffer) {
  int digits = 1;
  for (size_t lines = buffer_line_count((Buffer *)buffer); lines >= 10;
       lines /= 10)
    digits++;
  int least = (int)lisp_get_size_t("display-line-numbers-width", 0);
  return digits > least ? digits : least;
}

/* One column on either side of the number. */
static float numbers_width(const Window *window) {
  if (!shown(window, NULL))
    return 0;
  Font *font = get_buffer_face_font(window->buffer, get_face(FACE_DEFAULT));
  return font ? (float)(digits_of(window->buffer) + 2) *
                    character_width(font, ' ')
              : 0;
}

float window_text_left(const Window *window) {
  return window->x + (float)selected_frame->left_fringe_width +
         numbers_width(window);
}

float window_text_width(const Window *window) {
  return window->width -
         (float)(selected_frame->left_fringe_width +
                 selected_frame->right_fringe_width) -
         numbers_width(window);
}

LineNumbers line_numbers_begin(const Window *window, size_t start) {
  LineNumbers numbers = {0};
  if (!shown(window, &numbers.relative))
    return numbers;
  Buffer *buffer = window->buffer;
  size_t first = line_index_at_pos(buffer, buffer->narrow_start);
  numbers.digits = digits_of(buffer);
  numbers.line = line_index_at_pos(buffer, start) - first + 1;
  numbers.current = line_index_at_pos(buffer, window->point) - first + 1;
  numbers.due = start == buffer->narrow_start ||
                rope_char_at(buffer->rope, start - 1) == '\n';
  return numbers;
}

void line_numbers_next(LineNumbers *numbers) {
  numbers->line++;
  numbers->due = numbers->digits > 0;
}

void line_numbers_draw(LineNumbers *numbers, Font *font, float text_x,
                       float y) {
  bool current = numbers->line == numbers->current;
  size_t number = numbers->line;
  if (numbers->relative && !current)
    number = number > numbers->current ? number - numbers->current
                                       : numbers->current - number;
  char text[32];
  int length = snprintf(text, sizeof(text), "%*zu ", numbers->digits, number);
  Face *face = get_face(face_id_from_name(current ? "line-number-current-line"
                                                  : "line-number"));
  if (!face)
    face = get_face(FACE_DEFAULT);
  float column = character_width(font, ' ');
  float x = text_x - (float)length * column;
  if (!color_equals(face->bg, get_face(FACE_DEFAULT)->bg))
    quad2D((vec2){x - column, y - font->descent * 2},
           (vec2){(float)(length + 1) * column, font->ascent + font->descent},
           face->bg);
  for (const char *c = text; *c; c++, x += column)
    if (*c != ' ')
      character_ex(font, (uint32_t)*c, x, y, face->fg, NULL);
  numbers->due = false;
}

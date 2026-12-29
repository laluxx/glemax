#include "isearch.h"
#include "marker.h"
#include "buffer.h"
#include "line_numbers.h"
#include "edit.h"
#include "frame.h"
#include "lisp.h"
#include "rope.h"
#include "textprop.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <wctype.h>

/* A literal string prepared for Knuth-Morris-Pratt search, reversed to scan
 * towards the start of the buffer. */
typedef struct Pattern {
  uint32_t *text;
  size_t *border; // Longest proper border of each prefix
  size_t length;
  bool fold;
  bool backward;
} Pattern;

static inline uint32_t fold_character(uint32_t c) {
  if (c < 128)
    return c - 'A' < 26u ? c + ('a' - 'A') : c;
  return (uint32_t)towlower((wint_t)c);
}

static void pattern_free(Pattern *pattern) {
  free(pattern->text);
  free(pattern->border);
}

static bool pattern_init(Pattern *pattern, Lisp string, bool backward,
                         bool fold) {
  *pattern = (Pattern){.fold = fold, .backward = backward};
  char *utf8 = lisp_to_locale_string(string);
  rope_t *rope = utf8 ? rope_new_from_str(utf8, strlen(utf8)) : NULL;
  free(utf8);
  size_t length = rope ? rope_char_length(rope) : 0;
  pattern->text = malloc((length + 1) * sizeof(*pattern->text));
  pattern->border = malloc((length + 1) * sizeof(*pattern->border));
  if (!length || !pattern->text || !pattern->border) {
    rope_free(rope);
    pattern_free(pattern);
    return false;
  }
  pattern->length = length;
  for (size_t i = 0; i < length; i++) {
    uint32_t c = rope_char_at(rope, i);
    pattern->text[backward ? length - 1 - i : i] = fold ? fold_character(c) : c;
  }
  rope_free(rope);

  pattern->border[0] = 0;
  for (size_t i = 1, matched = 0; i < length; i++) {
    while (matched && pattern->text[i] != pattern->text[matched])
      matched = pattern->border[matched - 1];
    if (pattern->text[i] == pattern->text[matched])
      matched++;
    pattern->border[i] = matched;
  }
  return true;
}

/* The match nearest to FROM that lies between FROM and LIMIT.  Returns its
 * start, or SIZE_MAX. */
static size_t pattern_find(const Pattern *pattern, const rope_t *rope,
                           size_t from, size_t limit) {
  rope_iter_t iterator;
  rope_iter_init(&iterator, rope, from);
  size_t position = from, matched = 0, found = SIZE_MAX;
  uint32_t c;
  while (position != limit &&
         (pattern->backward ? rope_iter_prev_char(&iterator, &c)
                            : rope_iter_next_char(&iterator, &c))) {
    position += pattern->backward ? (size_t)-1 : 1;
    if (pattern->fold)
      c = fold_character(c);
    while (matched && c != pattern->text[matched])
      matched = pattern->border[matched - 1];
    if (c == pattern->text[matched] && ++matched == pattern->length) {
      found = pattern->backward ? position : position - pattern->length;
      break;
    }
  }
  rope_iter_destroy(&iterator);
  return found;
}

static size_t buffer_position(const char *who, int argument, Lisp value) {
  int64_t position = integer_or_marker(who, argument, value);
  size_t end = buffer_end(current_buffer);
  size_t begin = buffer_begin(current_buffer);
  return position < (int64_t)begin ? begin : (size_t)position > end ? end : (size_t)position;
}

/* (isearch--find STRING FROM LIMIT FOLD): start of the match of STRING nearest
 * to FROM, all of it between FROM and LIMIT, or nil.  A LIMIT before FROM
 * searches backward. */
static Lisp lisp_isearch_find(Lisp string, Lisp from, Lisp limit, Lisp fold) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("isearch--find", 1, string);
  size_t start = buffer_position("isearch--find", 2, from);
  size_t end = buffer_position("isearch--find", 3, limit);
  Pattern pattern;
  if (!pattern_init(&pattern, string, end < start, lisp_is_true(fold)))
    return lisp_own(LISP_NIL);
  size_t found = pattern_find(&pattern, current_buffer->rope, start, end);
  pattern_free(&pattern);
  return found == SIZE_MAX ? lisp_own(LISP_NIL) : lisp_from_size_t(found);
}

/* Text that redisplay may bring into view with point where it is. */
static void nearby_text(size_t *start, size_t *end) {
  const Window *window = selected_frame->wm.selected;
  Rows rows = rows_of_buffer(current_buffer, window_text_width(window));
  size_t height = (size_t)(window->height / rows.height) + 1;
  size_t row = row_at_position(&rows, current_buffer->pt);
  *start = row_start(&rows, row > height ? row - height : 0);
  *end = row + height + 1 < rows_count(&rows)
             ? row_start(&rows, row + height + 1)
             : rope_char_length(current_buffer->rope);
}

/* (isearch--nearby): the range (START . END) of that text. */
static Lisp lisp_isearch_nearby(void) {
  size_t start = 0, end = 0;
  if (selected_frame)
    nearby_text(&start, &end);
  return lisp_cons(lisp_from_size_t(start), lisp_from_size_t(end));
}

/* (isearch--lazy-highlight STRING FOLD CURRENT): show the matches around point
 * except the one at CURRENT.  Returns the range covered, (START . END). */
static Lisp lisp_isearch_lazy_highlight(Lisp string, Lisp fold, Lisp current) {
  size_t start = 0, end = 0;
  Pattern pattern;
  if (lisp_is_string(string) && selected_frame &&
      pattern_init(&pattern, string, false, lisp_is_true(fold))) {
    nearby_text(&start, &end);
    size_t skip = lisp_is_integer(current) ? lisp_to_size_t(current) : SIZE_MAX;
    Lisp face = lisp_from_locale_symbol("lazy-highlight");
    for (size_t at = start;
         (at = pattern_find(&pattern, current_buffer->rope, at, end)) !=
         SIZE_MAX;
         at += pattern.length)
      if (at != skip)
        textprop_add_face(current_buffer, at, at + pattern.length, face);
    pattern_free(&pattern);
  }
  return lisp_cons(lisp_from_size_t(start), lisp_from_size_t(end));
}

void init_isearch_bindings(void) {
  lisp_c_define_gsubr("isearch--find", 4, 0, 0, lisp_isearch_find);
  lisp_c_define_gsubr("isearch--nearby", 0, 0, 0, lisp_isearch_nearby);
  lisp_c_define_gsubr("isearch--lazy-highlight", 3, 0, 0,
                      lisp_isearch_lazy_highlight);
}

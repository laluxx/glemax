#include "electric.h"

#include "buffer.h"
#include "buffer_edit.h"
#include "edit.h"
#include "indent.h"
#include "lisp.h"
#include "marks.h"
#include "rope.h"
#include "syntax.h"

#include <stdlib.h>
#include <string.h>

/// Pairs

static uint32_t closing_of(uint32_t c) {
  switch (c) {
  case '(': return ')';
  case '[': return ']';
  case '{': return '}';
  case 0x2018: return 0x2019; /* Quotation marks pair in any mode */
  case 0x201c: return 0x201d;
  default: return 0;
  }
}

static uint32_t opening_of(uint32_t c) {
  switch (c) {
  case ')': return '(';
  case ']': return '[';
  case '}': return '{';
  case 0x2019: return 0x2018;
  case 0x201d: return 0x201c;
  default: return 0;
  }
}

typedef struct {
  Class class;        // OPEN, CLOSE or STRING; else it pairs with nothing
  uint32_t pair;
  bool unconditional; // Whatever the balance
} Delimiter;

/// Reading the buffer

/* A copy of the text, as every character of it is looked at. */
typedef struct {
  Syntax syntax;
  uint32_t *text;
  size_t length;
} Text;

static bool text_read(Text *text, Buffer *buffer) {
  text->syntax = syntax_of(buffer);
  text->length = text->syntax.end - text->syntax.start;
  text->text = malloc((text->length + 4) * sizeof(*text->text));
  if (!text->text)
    return false;
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, text->syntax.start);
  size_t i = 0;
  while (i < text->length && rope_iter_next_char(&iter, &text->text[i]))
    i++;
  rope_iter_destroy(&iter);
  text->length = i;
  memset(text->text + i, 0, 4 * sizeof(*text->text));
  return true;
}

typedef enum { CODE, IN_STRING, IN_COMMENT } Where;

typedef struct {
  Where where;
  size_t start;       // Of the inside of that string or comment
  uint32_t delimiter; // Of the string
  bool block;
} State;

typedef struct {
  uint32_t *items;
  size_t count, capacity;
} Stack;

static void push(Stack *stack, uint32_t c) {
  if (stack->count == stack->capacity) {
    size_t capacity = stack->capacity ? stack->capacity * 2 : 32;
    uint32_t *items = realloc(stack->items, capacity * sizeof(*items));
    if (!items)
      return;
    stack->items = items;
    stack->capacity = capacity;
  }
  stack->items[stack->count++] = c;
}

static bool line_comment(const Syntax *syntax, const uint32_t *at) {
  return syntax_class(syntax, *at) == COMMENT ||
         (syntax->language == C_LIKE && at[0] == '/' && at[1] == '/');
}

/* The length of a Monad character such as '(' at AT, or 0. */
static size_t character_length(const Syntax *syntax, const uint32_t *at) {
  if (!syntax->monad || *at != '\'')
    return 0;
  if (at[1] && at[1] != '\\' && at[1] != '\'' && at[2] == '\'')
    return 3;
  return at[1] == '\\' && at[2] && at[3] == '\'' ? 4 : 0;
}

/* Go from FROM to TO in STATE.  What is still open there ends up in OPEN, and
 * what closes something before FROM in CLOSED. */
static State scan(const Text *text, const Syntax *syntax, size_t from,
                  size_t to, State state, Stack *open, Stack *closed) {
  for (size_t i = from; i < to; i++) {
    const uint32_t *at = text->text + i;
    if (state.where == IN_STRING) {
      if (*at == '\\')
        i++;
      else if (*at == state.delimiter)
        state = (State){0};
      continue;
    }
    if (state.where == IN_COMMENT) {
      if (state.block ? at[0] == '*' && at[1] == '/' : *at == '\n') {
        i += state.block;
        state = (State){0};
      }
      continue;
    }
    Class class = syntax_class(syntax, *at);
    size_t character = character_length(syntax, at);
    if (character) {
      i += character - 1;
    } else if (line_comment(syntax, at)) {
      state = (State){.where = IN_COMMENT, .start = i + 1};
    } else if (syntax->language == C_LIKE && at[0] == '/' && at[1] == '*') {
      state = (State){.where = IN_COMMENT, .start = i + 2, .block = true};
      i++;
    } else if (class == ESCAPE) {
      i++;
    } else if (class == STRING) {
      state =
          (State){.where = IN_STRING, .start = i + 1, .delimiter = *at};
    } else if (class == OPEN && open) {
      push(open, *at);
    } else if (class == CLOSE && open) {
      if (open->count)
        open->count--;
      else if (closed)
        push(closed, *at);
    }
  }
  return state;
}

/// Balance

/* What is around a position. */
typedef struct {
  Text text;
  size_t at;
  State state;
  Syntax syntax;   // Prose in strings and comments
  size_t from, to; // Where a delimiter at AT can have its pair
  Stack open, closed;
  State inner; // In a comment, that of its own text
} Around;

static size_t inside_end(const Text *text, State state) {
  size_t i = state.start;
  for (; i < text->length; i++) {
    const uint32_t *at = text->text + i;
    if (state.where == IN_STRING) {
      if (*at == '\\')
        i++;
      else if (*at == state.delimiter)
        break;
    } else if (state.block ? at[0] == '*' && at[1] == '/' : *at == '\n') {
      break;
    }
  }
  return i < text->length ? i : text->length;
}

static bool around(Around *a, size_t position) {
  *a = (Around){0};
  if (!text_read(&a->text, current_buffer))
    return false;
  a->at = position - a->text.syntax.start;
  a->state = scan(&a->text, &a->text.syntax, 0, a->at, (State){0}, &a->open,
                  NULL);
  a->syntax = a->text.syntax;
  a->to = a->text.length;
  Stack rest = {0};
  if (a->state.where != CODE) {
    a->syntax = (Syntax){.language = STANDARD};
    a->from = a->state.start < a->at ? a->state.start : a->at;
    a->to = inside_end(&a->text, a->state);
    a->open.count = 0;
    a->inner =
        scan(&a->text, &a->syntax, a->from, a->at, (State){0}, &a->open, NULL);
  }
  scan(&a->text, &a->syntax, a->at, a->to, (State){0}, &rest, &a->closed);
  free(rest.items);
  return true;
}

static void around_end(Around *a) {
  free(a->text.text);
  free(a->open.items);
  free(a->closed.items);
}

/* The Nth list out of point: is it one from AT back, and does it match? */
static bool matched(const Around *a, size_t n) {
  return n < a->open.count && n < a->closed.count &&
         closing_of(a->open.items[a->open.count - 1 - n]) ==
             a->closed.items[n];
}

/* Something further on waits for an opening delimiter with this PAIR. */
static bool lacks_opening(const Around *a, uint32_t pair) {
  for (size_t n = 0; n < a->closed.count; n++)
    if (!matched(a, n))
      return a->closed.items[n] == pair;
  return false;
}

/* Nothing before waits for the closing delimiter whose pair is PAIR. */
static bool closed_already(const Around *a, uint32_t pair) {
  size_t n = 0;
  while (n < a->open.count && matched(a, n))
    n++;
  if (n == a->open.count)
    return true;
  return n > 0 && a->open.items[a->open.count - 1 - n] != pair;
}

static bool string_unbalanced(const Around *a, uint32_t c) {
  bool comment = a->state.where == IN_COMMENT;
  State end = scan(&a->text, comment ? &a->syntax : &a->text.syntax,
                   comment ? a->from : 0, comment ? a->to : a->text.length,
                   (State){0}, NULL, NULL);
  return end.where == IN_STRING && end.delimiter == c;
}

static bool inside_string(const Around *a, uint32_t c) {
  State state = a->state.where == IN_COMMENT ? a->inner : a->state;
  return state.where == IN_STRING && state.delimiter == c;
}

static bool text_mode(void) {
  Lisp symbol = lisp_symbol("major-mode");
  Lisp mode = buffer_local_value(symbol, current_buffer);
  bool text =
      lisp_is_symbol(mode) && strcmp(lisp_symbol_name(mode), "text-mode") == 0;
  lisp_drop(&symbol);
  lisp_drop(&mode);
  return text;
}

/* What `electric-pair-text-pairs' says of C, besides the pairs known here. */
static Delimiter text_pair(uint32_t c) {
  static Lisp name;
  Delimiter found = {.class = PUNCTUATION};
  Lisp pairs = buffer_local_value(
      lisp_cached_symbol(&name, "electric-pair-text-pairs"), current_buffer);
  for (Lisp at = pairs; lisp_is_pair(at); at = lisp_cdr_borrowed(at)) {
    Lisp pair = lisp_car_borrowed(at);
    if (!lisp_is_pair(pair) || !lisp_is_int(lisp_car_borrowed(pair)) ||
        !lisp_is_int(lisp_cdr_borrowed(pair)))
      continue;
    uint32_t open = (uint32_t)lisp_c_int(lisp_car_borrowed(pair));
    uint32_t close = (uint32_t)lisp_c_int(lisp_cdr_borrowed(pair));
    if (open != close && (c == open || c == close)) {
      found = (Delimiter){c == open ? OPEN : CLOSE, c == open ? close : open,
                          true};
      break;
    }
  }
  lisp_drop(&pairs);
  return found;
}

/* What C is, typed inside a string or comment if INSIDE. */
static Delimiter delimiter(const Syntax *syntax, uint32_t c, bool inside) {
  static const Syntax prose = {.language = STANDARD};
  if (inside && !closing_of(c) && !opening_of(c)) {
    Delimiter found = text_pair(c);
    if (found.class != PUNCTUATION)
      return found;
  }
  Class class = syntax_class(inside ? &prose : syntax, c);
  if (class == STRING)
    return (Delimiter){STRING, c, c == '"' && !inside && text_mode()};
  if (c >= 0x80 && (closing_of(c) || opening_of(c)))
    return closing_of(c) ? (Delimiter){OPEN, closing_of(c), true}
                         : (Delimiter){CLOSE, opening_of(c), true};
  if (class == OPEN)
    return (Delimiter){OPEN, closing_of(c), false};
  if (class == CLOSE)
    return (Delimiter){CLOSE, opening_of(c), false};
  return (Delimiter){.class = PUNCTUATION};
}

/// Typing

static void encode(uint32_t c, char text[5]) {
  int n = 0;
  if (c < 0x80) {
    text[n++] = (char)c;
  } else if (c < 0x800) {
    text[n++] = (char)(0xc0 | c >> 6);
    text[n++] = (char)(0x80 | (c & 0x3f));
  } else {
    text[n++] = (char)(0xe0 | c >> 12);
    text[n++] = (char)(0x80 | (c >> 6 & 0x3f));
    text[n++] = (char)(0x80 | (c & 0x3f));
  }
  text[n] = '\0';
}

static void insert_at(size_t position, const char *text, int times) {
  set_point(position);
  insert_times(text, times);
}

/* As in Emacs point stays outside the text unless C opens before it. */
static void wrap_region(Class class, const char *text, const char *pair,
                        int times) {
  size_t point = current_buffer->pt;
  size_t mark = (size_t)current_buffer->region.mark;
  size_t typed = (size_t)times;
  buffer_edit_transaction_begin(current_buffer);
  if (class == STRING || (class == CLOSE ? point >= mark : mark >= point)) {
    if (mark >= point) {
      insert_at(mark, pair, times);
      insert_at(point, text, times);
      set_point(point + typed);
    } else {
      insert_at(point, text, times);
      insert_at(mark, pair, times);
      set_point(point + 2 * typed);
    }
  } else if (mark < point) {
    insert_at(point, pair, times);
    insert_at(mark, text, times);
    set_point(mark + typed);
  } else {
    insert_at(mark, text, times);
    insert_at(point, pair, times);
    set_point(mark + 2 * typed);
  }
  buffer_edit_transaction_end(current_buffer);
  deactivate_mark();
}

/* Where C is after blanks from point on in the same context, or SIZE_MAX. */
static size_t next_same(const Around *a, uint32_t c, bool over_blanks) {
  size_t i = a->at;
  while (over_blanks && i < a->to && strchr(" \t\n", (int)a->text.text[i]) &&
         a->text.text[i] && a->text.text[i] < 0x80)
    i++;
  /* The end of a string is itself one of what may be skipped. */
  return i < a->text.length && a->text.text[i] == c
             ? i + a->text.syntax.start
             : SIZE_MAX;
}

bool electric_pair_insert(uint32_t c, const char *text, int times) {
  if (c != '\'' && c != '"' && c != '`' && !closing_of(c) && !opening_of(c))
    return false;
  Buffer *buffer = current_buffer;
  size_t point = buffer->pt;
  Around a;
  if (!around(&a, point))
    return false;
  bool leaves = a.state.where == IN_STRING && c == a.state.delimiter;
  Delimiter d = delimiter(&a.text.syntax, c, a.state.where != CODE && !leaves);
  bool special = d.class == OPEN || d.class == CLOSE || d.class == STRING;
  bool done = false;
  char pair[5];
  encode(d.pair, pair);

  if (!special) {
  } else if (buffer->region.active && buffer->region.mark >= 0 &&
             (size_t)buffer->region.mark != point) {
    wrap_region(d.class, text, pair, times);
    done = true;
  } else if (syntax_quoted(&a.text.syntax, point)) {
  } else {
    size_t there = SIZE_MAX;
    if (d.class != OPEN &&
        (d.unconditional || (d.class == CLOSE ? closed_already(&a, d.pair)
                                              : inside_string(&a, c))))
      there = next_same(&a, c, !(d.unconditional && d.class == STRING));
    if (there != SIZE_MAX) {
      if (a.text.syntax.language == LISP_LIKE && there > point) {
        buffer_edit_delete(buffer, point, there - point, USER_EDIT_FLAGS);
        there = point;
      }
      set_point(there + (size_t)times < buffer_end(buffer)
                    ? there + (size_t)times
                    : buffer_end(buffer));
      done = true;
    } else if (d.class != CLOSE && !buffer->overwrite &&
               (d.unconditional ||
                !(d.class == OPEN ? lacks_opening(&a, d.pair)
                                  : string_unbalanced(&a, c)))) {
      insert_times(text, times);
      size_t between = buffer->pt;
      if (between > point) {
        insert_times(pair, times);
        set_point(between);
      }
      done = true;
    }
  }
  around_end(&a);
  return done;
}

bool electric_pair_around_point(void) {
  Buffer *buffer = current_buffer;
  if (buffer->pt <= buffer_begin(buffer) || buffer->pt >= buffer_end(buffer))
    return false;
  uint32_t before = rope_char_at(buffer->rope, buffer->pt - 1);
  uint32_t after = rope_char_at(buffer->rope, buffer->pt);
  if (closing_of(before))
    return closing_of(before) == after;
  Syntax syntax = syntax_of(buffer);
  return before == after && syntax_class(&syntax, before) == STRING;
}

void electric_pair_open_line(void) {
  Buffer *buffer = current_buffer;
  size_t point = buffer->pt, before = point;
  if (point >= buffer_end(buffer))
    return;
  while (before > buffer_begin(buffer)) {
    uint32_t c = rope_char_at(buffer->rope, before - 1);
    if (c != ' ' && c != '\t')
      break;
    before--;
  }
  if (before < buffer_begin(buffer) + 2 ||
      rope_char_at(buffer->rope, before - 1) != '\n')
    return;
  uint32_t open = rope_char_at(buffer->rope, before - 2);
  if (syntax_of(buffer).language == LISP_LIKE || !closing_of(open) ||
      closing_of(open) != rope_char_at(buffer->rope, point))
    return;
  insert_times("\n", 1);
  indent_line_for_mode();
  set_point(point);
}

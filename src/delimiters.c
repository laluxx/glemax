/* Rainbow delimiters.
 *
 * The depth of a delimiter depends on every one before it, but redisplay only
 * asks about those in a window.  STATE therefore lists the delimiters up to
 * some byte, extends the list when a later position is asked for, and cuts it
 * where an edit has changed the syntax tree. */
#include "buffer.h"
#include "faces.h"
#include "treesit.h"
#include "trace.h"
#include <stdlib.h>
#include <string.h>

/* How far to look beyond a requested position. */
enum { LOOKAHEAD = 4096 };

static int depth_face(size_t depth) {
  static const int faces[] = {
      FACE_RAINBOW_DELIMITERS_DEPTH_1, FACE_RAINBOW_DELIMITERS_DEPTH_2,
      FACE_RAINBOW_DELIMITERS_DEPTH_3, FACE_RAINBOW_DELIMITERS_DEPTH_4,
      FACE_RAINBOW_DELIMITERS_DEPTH_5, FACE_RAINBOW_DELIMITERS_DEPTH_6,
      FACE_RAINBOW_DELIMITERS_DEPTH_7, FACE_RAINBOW_DELIMITERS_DEPTH_8,
      FACE_RAINBOW_DELIMITERS_DEPTH_9,
  };
  return depth ? faces[(depth - 1) % (sizeof(faces) / sizeof(*faces))]
               : FACE_RAINBOW_DELIMITERS_UNMATCHED;
}

static char closing_of(uint32_t character) {
  return character == '(' ? ')' : character == '[' ? ']' : '}';
}

static bool is_opening(uint32_t character) {
  return character == '(' || character == '[' || character == '{';
}

static bool is_closing(uint32_t character) {
  return character == ')' || character == ']' || character == '}';
}

static bool push(TreeSitterState *state, char closing) {
  if (state->delimiter_depth == state->delimiter_stack_capacity) {
    size_t capacity = state->delimiter_stack_capacity * 2 + 32;
    char *grown = realloc(state->delimiter_stack, capacity);
    if (!grown)
      return false;
    state->delimiter_stack = grown;
    state->delimiter_stack_capacity = capacity;
  }
  state->delimiter_stack[state->delimiter_depth++] = closing;
  return true;
}

static bool append(TreeSitterState *state, TSDelimiter delimiter) {
  if (state->delimiter_count == state->delimiter_capacity) {
    size_t capacity = state->delimiter_capacity * 2 + 64;
    TSDelimiter *grown =
        realloc(state->delimiters, capacity * sizeof(*grown));
    if (!grown)
      return false;
    state->delimiters = grown;
    state->delimiter_capacity = capacity;
  }
  state->delimiters[state->delimiter_count++] = delimiter;
  return true;
}

/* Add the delimiter CHARACTER at the end of the list. */
static bool add(TreeSitterState *state, uint32_t character, size_t char_pos,
                size_t byte_pos) {
  size_t depth = 0;
  char closing = 0;
  if (is_opening(character)) {
    closing = closing_of(character);
    if (!push(state, closing))
      return false;
    depth = state->delimiter_depth;
  } else if (state->delimiter_depth &&
             state->delimiter_stack[state->delimiter_depth - 1] ==
                 (char)character) {
    depth = state->delimiter_depth--;
  }
  return append(state, (TSDelimiter){.char_pos = char_pos,
                                     .byte_pos = byte_pos,
                                     .depth = (uint32_t)depth,
                                     .open = (uint32_t)state->delimiter_depth,
                                     .closing = closing});
}

/* List the delimiters before the byte END too. */
static void extend(Buffer *buffer, size_t end) {
  TRACE_SCOPE(TRACE_TREESIT_DELIMITER);
  TreeSitterState *state = buffer->ts_state;
  size_t start = state->delimiters_end;
  ts_query_cursor_set_byte_range(state->delimiter_cursor, (uint32_t)start,
                                 (uint32_t)end);
  ts_query_cursor_exec(state->delimiter_cursor, state->delimiter_query,
                       ts_tree_root_node(state->tree));
  rope_iter_t text;
  rope_iter_init(&text, buffer->rope, state->delimiters_end_char);
  uint32_t character = 0;
  TSQueryMatch match;
  uint32_t index;
  bool ok = true;
  while (ok && ts_query_cursor_next_capture(state->delimiter_cursor, &match,
                                            &index)) {
    size_t at = ts_node_start_byte(match.captures[index].node);
    /* The range includes nodes that only touch it, and text after a missing
     * delimiter may be anything. */
    if (at < text.byte_pos || at >= end)
      continue;
    while (text.byte_pos < at && rope_iter_next_char(&text, &character))
      ;
    size_t char_pos = text.char_pos;
    if (text.byte_pos == at && rope_iter_next_char(&text, &character) &&
        (is_opening(character) || is_closing(character)))
      ok = add(state, character, char_pos, at);
  }
  while (text.byte_pos < end && rope_iter_next_char(&text, &character))
    ;
  state->delimiters_end = text.byte_pos;
  state->delimiters_end_char = text.char_pos;
  rope_iter_destroy(&text);
}

void treesit_forget_delimiters(TreeSitterState *state, size_t byte_pos) {
  if (byte_pos >= state->delimiters_end)
    return;
  size_t count = state->delimiter_count;
  while (count && state->delimiters[count - 1].byte_pos >= byte_pos)
    count--;
  state->delimiter_count = count;
  const TSDelimiter *last = count ? &state->delimiters[count - 1] : NULL;
  state->delimiters_end = last ? last->byte_pos + 1 : 0;
  state->delimiters_end_char = last ? last->char_pos + 1 : 0;

  /* What was open there: for each depth, the last opening one. */
  size_t depth = state->delimiter_depth = last ? last->open : 0;
  for (size_t i = count; i-- > 0 && depth;)
    if (state->delimiters[i].closing && state->delimiters[i].depth == depth)
      state->delimiter_stack[--depth] = state->delimiters[i].closing;
}

/* The index of the first delimiter at or after POSITION, having looked at the
 * text around it, or the number of them. */
static size_t find(Buffer *buffer, size_t position) {
  TreeSitterState *state = buffer->ts_state;
  if (position >= state->delimiters_end_char && !state->needs_reparse &&
      state->tree && state->delimiter_query && state->delimiter_cursor) {
    size_t total = rope_byte_length(buffer->rope);
    if (state->delimiters_end < total &&
        position < rope_char_length(buffer->rope)) {
      size_t end = rope_char_to_byte(buffer->rope, position) + LOOKAHEAD;
      extend(buffer, end < total ? end : total);
    }
  }
  size_t low = 0, high = state->delimiter_count;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    if (state->delimiters[middle].char_pos < position)
      low = middle + 1;
    else
      high = middle;
  }
  return low;
}

int treesit_delimiter_face_at(Buffer *buffer, size_t position) {
  if (!buffer || !buffer->rainbow_delimiters_enabled || !buffer->ts_state)
    return -1;
  size_t index = find(buffer, position);
  const TreeSitterState *state = buffer->ts_state;
  return index < state->delimiter_count &&
                 state->delimiters[index].char_pos == position
             ? depth_face(state->delimiters[index].depth)
             : -1;
}

size_t treesit_next_delimiter_face(Buffer *buffer, size_t position) {
  if (!buffer || !buffer->rainbow_delimiters_enabled || !buffer->ts_state)
    return SIZE_MAX;
  size_t index = find(buffer, position);
  const TreeSitterState *state = buffer->ts_state;
  if (index < state->delimiter_count)
    return state->delimiters[index].char_pos;
  /* Nothing is known of what follows the listed part. */
  return position < state->delimiters_end_char &&
                 state->delimiters_end < rope_byte_length(buffer->rope)
             ? state->delimiters_end_char
             : SIZE_MAX;
}

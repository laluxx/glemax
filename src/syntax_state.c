#include "syntax_state.h"
#include "lisp.h"
#include "syntax.h"
#include "treesit.h"
#include <string.h>

/// From the syntax tree

static bool node_named(TSNode node, const char *part) {
  const char *type = ts_node_type(node);
  return type && strstr(type, part);
}

static SyntaxState state_in_tree(Buffer *buffer, size_t position) {
  SyntaxState state = {.open = -1, .start = -1};
  uint32_t byte = (uint32_t)treesit_char_to_byte(buffer, position);
  TSNode root = ts_tree_root_node(buffer->ts_state->tree);
  /* The text before POSITION decides. */
  TSNode node =
      ts_node_descendant_for_byte_range(root, byte ? byte - 1 : 0, byte);
  for (; !ts_node_is_null(node); node = ts_node_parent(node)) {
    uint32_t start = ts_node_start_byte(node), end = ts_node_end_byte(node);
    if (start >= byte)
      continue;
    if (!state.comment && !state.string && node_named(node, "comment")) {
      uint32_t c = rope_char_at(
          buffer->rope, treesit_byte_to_char(buffer, start) + 1);
      bool block = c == '*' || c == '|';
      if (byte < end || (!block && byte == end)) {
        state.comment = true;
        state.block = block;
        state.start = (long)treesit_byte_to_char(buffer, start);
      }
    } else if (!state.comment && !state.string && byte < end &&
               (node_named(node, "string") || node_named(node, "char_lit"))) {
      state.start = (long)treesit_byte_to_char(buffer, start);
      state.string = rope_char_at(buffer->rope, (size_t)state.start);
    } else if (byte < end && ts_node_child_count(node)) {
      uint32_t c = rope_char_at(buffer->rope,
                                treesit_byte_to_char(buffer, start));
      if (c == '(' || c == '[' || c == '{') {
        state.depth++;
        if (state.open < 0)
          state.open = (long)treesit_byte_to_char(buffer, start);
      }
    }
  }
  return state;
}

/// From the text

/* The last state that was computed: often the next one is just after it. */
static struct {
  Buffer *buffer;
  uint64_t generation, serial;
  size_t position;
  SyntaxState state;
} last;

static SyntaxState state_in_text(Buffer *buffer, size_t position) {
  Syntax syntax = syntax_of(buffer);
  SyntaxState state = {.open = -1, .start = -1};
  size_t at = syntax.start;
  if (syntax.language == STANDARD)
    return state;
  if (last.buffer == buffer && last.generation == buffer->foreign_generation &&
      last.serial == buffer->edit_serial && last.position <= position &&
      last.position >= at) {
    at = last.position;
    state = last.state;
  }
  while (at < position) {
    uint32_t c = syntax_at(&syntax, at);
    if (state.comment) {
      bool ends = state.block ? c == '*' && syntax_at(&syntax, at + 1) == '/' &&
                                    at + 2 <= position
                              : c == '\n';
      at += ends && state.block ? 2 : 1;
      if (ends) {
        state.comment = state.block = false;
        state.start = -1;
      }
      continue;
    }
    if (state.string) {
      if (c == '\\') {
        at += 2;
        continue;
      }
      if (c == state.string) {
        state.string = 0;
        state.start = -1;
      }
      at++;
      continue;
    }
    size_t character = syntax_character_at(&syntax, at);
    if (character && at + character <= position) {
      at += character;
      continue;
    }
    bool block = syntax_block_comment_at(&syntax, at);
    if (block || syntax_line_comment_at(&syntax, at)) {
      size_t width = block || c == '/' ? 2 : 1;
      if (at + width > position)
        break;
      state.comment = true;
      state.block = block;
      state.start = (long)at;
      at += width;
      continue;
    }
    switch (syntax_class(&syntax, c)) {
    case STRING:
      state.string = c;
      state.start = (long)at;
      break;
    case ESCAPE:
      at++;
      break;
    case OPEN:
      state.depth++;
      state.open = (long)at;
      break;
    case CLOSE:
      state.depth--;
      state.open = -1; /* The one around it is not remembered */
      break;
    default:
      break;
    }
    at++;
  }
  if (at == position) {
    last.buffer = buffer;
    last.generation = buffer->foreign_generation;
    last.serial = buffer->edit_serial;
    last.position = position;
    last.state = state;
  }
  return state;
}

SyntaxState syntax_state_at(Buffer *buffer, size_t position) {
  if (buffer->ts_state) {
    treesit_reparse_if_needed(buffer);
    if (buffer->ts_state->tree)
      return state_in_tree(buffer, position);
  }
  return state_in_text(buffer, position);
}

/// Lisp

static Lisp position_or_nil(long position) {
  return position < 0 ? lisp_own(LISP_NIL) : lisp_from_long(position);
}

/* (syntax-ppss &optional POSITION), a list as `parse-partial-sexp' returns */
static Lisp syntax_ppss(Lisp position) {
  size_t length = rope_char_length(current_buffer->rope);
  size_t at = position && lisp_is_int(position) && lisp_c_int(position) >= 0
                  ? lisp_to_size_t(position)
                  : current_buffer->pt;
  SyntaxState state = syntax_state_at(current_buffer, at < length ? at : length);
  Lisp values[] = {lisp_from_long(state.depth),
                   position_or_nil(state.open),
                   lisp_own(LISP_NIL),
                   state.string ? lisp_from_uint32(state.string)
                                : lisp_own(LISP_NIL),
                   lisp_bool(state.comment),
                   lisp_own(LISP_NIL),
                   lisp_from_long(0),
                   lisp_own(LISP_NIL),
                   position_or_nil(state.start),
                   lisp_own(LISP_NIL)};
  Lisp list = lisp_own(LISP_NIL);
  for (size_t i = sizeof(values) / sizeof(*values); i-- > 0;) {
    Lisp longer = lisp_cons(values[i], list);
    lisp_drop(&values[i]);
    lisp_drop(&list);
    list = longer;
  }
  return list;
}

void init_syntax_state_bindings(void) {
  lisp_c_define_gsubr("syntax-ppss", 0, 1, 0, syntax_ppss);
}

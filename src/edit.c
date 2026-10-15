#include "edit.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "faces.h"
#include "fileio.h"
#include "frame.h"
#include "keychords.h"
#include "lisp.h"
#include "minibuf.h"
#include "trace.h"
#include <ctype.h>
#include <stdlib.h>
#include <string.h>

const char *last_notation = NULL;

/* Monad symbols are reference-counted values.  Calling
 * lisp_from_utf8_symbol() in a command-loop helper therefore does real
 * interning and retain work (and, historically, leaked the returned
 * reference).  These variables are part of the editor's stable ABI and are
 * read on nearly every command, so retain one canonical host reference for
 * the lifetime of the editor. */
static Lisp temporary_goal_column_symbol;
static Lisp goal_column_symbol;
static Lisp line_move_visual_goal_x_symbol;
static uint64_t goal_cache_fast_update_count;

void edit_reset_hotpath_profile(void) { goal_cache_fast_update_count = 0; }

uint64_t edit_goal_cache_fast_updates(void) {
  return goal_cache_fast_update_count;
}

static Lisp edit_symbol(Lisp *slot, const char *name) {
  if (!*slot)
    *slot = lisp_from_utf8_symbol(name);
  return *slot;
}

#define USER_EDIT_FLAGS                                                        \
  (BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY |                     \
   BUFFER_EDIT_VISUAL_EVENT)

void read_only_mode() {
  current_buffer->read_only = !current_buffer->read_only;
}

static void run_post_self_insert_hook() {
  run_scheme_hook("post-self-insert-hook");
}

static void hide_cursor_if_available(void) {
  if (obs_window_glfw(obs_current_event_window()))
    hideCursor();
}

/* Number of UTF-8 characters in the first `len` bytes of `str`. */
static size_t utf8_char_count_in(const char *str, size_t len) {
  size_t count = 0;
  for (size_t i = 0; i < len;) {
    size_t bytes_read;
    utf8_decode(&str[i], len - i, &bytes_read);
    if (bytes_read == 0)
      break;
    i += bytes_read;
    count++;
  }
  return count;
}

typedef struct {
  char *text;
  size_t char_count;
  TextPropSpan *spans;
  size_t span_count;
} InternalKill;

static InternalKill internal_kill;

static void internal_kill_clear(void) {
  free(internal_kill.text);
  textprop_free_spans(internal_kill.spans, internal_kill.span_count);
  memset(&internal_kill, 0, sizeof(internal_kill));
}

static void internal_kill_install(char *text, size_t char_count,
                                  TextPropSpan *spans, size_t span_count) {
  TRACE_SCOPE(TRACE_KILL_INSTALL);
  internal_kill_clear();
  internal_kill.text = text;
  internal_kill.char_count = char_count;
  internal_kill.spans = spans;
  internal_kill.span_count = span_count;
  setClipboardString(text);
}

/* Build a kill-ring entry before the source range is removed. The internal
 * entry carries all text properties; the system clipboard receives plain text.
 */
static bool build_kill_payload(size_t start, size_t end, bool prepend,
                               char **out_text, size_t *out_chars,
                               TextPropSpan **out_spans, size_t *out_count) {
  TRACE_SCOPE(TRACE_KILL_PAYLOAD);
  size_t length = end - start;
  size_t buffer_size = length * 4 + 1;
  char *new_text = malloc(buffer_size);
  if (!new_text)
    return false;

  size_t copied = rope_copy_chars(current_buffer->rope, start, length, new_text,
                                  buffer_size - 1);
  new_text[copied] = '\0';
  size_t new_chars = utf8_char_count_in(new_text, copied);

  TextPropSpan *new_spans = NULL;
  size_t new_span_count = 0;
  if (!textprop_copy_range(current_buffer, start, end, &new_spans,
                           &new_span_count)) {
    free(new_text);
    return false;
  }

  const char *old_text = NULL;
  size_t old_chars = 0;
  const TextPropSpan *old_spans = NULL;
  size_t old_span_count = 0;
  if (last_command_was_kill) {
    old_text = internal_kill.text ? internal_kill.text : getClipboardString();
    if (old_text)
      old_chars = utf8_char_count_in(old_text, strlen(old_text));
    if (internal_kill.text) {
      old_spans = internal_kill.spans;
      old_span_count = internal_kill.span_count;
    }
  }

  if (!old_text || !*old_text) {
    *out_text = new_text;
    *out_chars = new_chars;
    *out_spans = new_spans;
    *out_count = new_span_count;
    return true;
  }

  size_t old_bytes = strlen(old_text);
  char *combined_text = malloc(old_bytes + copied + 1);
  size_t combined_count = old_span_count + new_span_count;
  TextPropSpan *combined_spans = NULL;
  if (combined_count &&
      !(combined_spans = calloc(combined_count, sizeof(*combined_spans)))) {
    free(new_text);
    textprop_free_spans(new_spans, new_span_count);
    return false;
  }
  if (!combined_text) {
    free(new_text);
    textprop_free_spans(new_spans, new_span_count);
    free(combined_spans);
    return false;
  }

  TextPropSpan *old_copy = NULL, *new_copy = NULL;
  if (old_span_count &&
      !textprop_clone_spans(old_spans, old_span_count, &old_copy)) {
    free(new_text);
    free(combined_text);
    free(combined_spans);
    textprop_free_spans(new_spans, new_span_count);
    return false;
  }
  if (new_span_count &&
      !textprop_clone_spans(new_spans, new_span_count, &new_copy)) {
    free(new_text);
    free(combined_text);
    free(combined_spans);
    textprop_free_spans(new_spans, new_span_count);
    textprop_free_spans(old_copy, old_span_count);
    return false;
  }

  if (prepend) {
    memcpy(combined_text, new_text, copied);
    memcpy(combined_text + copied, old_text, old_bytes + 1);
    for (size_t i = 0; i < new_span_count; i++)
      combined_spans[i] = new_copy[i];
    for (size_t i = 0; i < old_span_count; i++) {
      combined_spans[new_span_count + i] = old_copy[i];
      combined_spans[new_span_count + i].start += new_chars;
      combined_spans[new_span_count + i].end += new_chars;
    }
  } else {
    memcpy(combined_text, old_text, old_bytes);
    memcpy(combined_text + old_bytes, new_text, copied + 1);
    for (size_t i = 0; i < old_span_count; i++)
      combined_spans[i] = old_copy[i];
    for (size_t i = 0; i < new_span_count; i++) {
      combined_spans[old_span_count + i] = new_copy[i];
      combined_spans[old_span_count + i].start += old_chars;
      combined_spans[old_span_count + i].end += old_chars;
    }
  }

  free(old_copy);
  free(new_copy);
  free(new_text);
  textprop_free_spans(new_spans, new_span_count);
  *out_text = combined_text;
  *out_chars = old_chars + new_chars;
  *out_spans = combined_spans;
  *out_count = combined_count;
  return true;
}

static void insert_repeated(const char *text, int insert_count) {
  if (!text || insert_count <= 0)
    return;
  size_t len = strlen(text);
  if (!len)
    return;

  size_t insert_pos = current_buffer->pt;
  undo_record_position(current_buffer, current_buffer->pt);

  const char *payload = text;
  char *owned_payload = NULL;
  size_t payload_bytes = len;
  if (insert_count > 1) {
    if ((size_t)insert_count > SIZE_MAX / len) {
      message("Insertion is too large");
      return;
    }
    payload_bytes = len * (size_t)insert_count;
    owned_payload = malloc(payload_bytes);
    if (!owned_payload)
      return;
    for (int i = 0; i < insert_count; i++)
      memcpy(owned_payload + (size_t)i * len, text, len);
    payload = owned_payload;
  }

  size_t inserted_chars = 0;
  bool changed =
      buffer_edit_insert(current_buffer, insert_pos, payload, payload_bytes,
                         USER_EDIT_FLAGS, &inserted_chars);
  free(owned_payload);
  if (!changed || !inserted_chars)
    return;

  run_post_self_insert_hook();
  set_point(insert_pos + inserted_chars);
  update_goal_column();
}

void insert(const char *text) {
  /* `insert' is a Lisp primitive, not an interactive command: an ambient
   * prefix argument must never multiply its input.  Repetition belongs to
   * `self-insert-command' (and to the handful of commands that explicitly
   * define prefix repetition). */
  insert_repeated(text, 1);
}

bool quoted_insert_pending = false;
static int quoted_insert_arg = 1;

void quoted_insert() {
  int arg = get_prefix_arg();
  quoted_insert_arg = (arg == 0 || arg == 1) ? 1 : abs(arg);
  quoted_insert_pending = true;
  message("C-q-");
}

bool quoted_insert_interceptor(int key, int action, int mods) {
  if (!quoted_insert_pending)
    return false;
  if (action != PRESS && action != REPEAT)
    return false;
  quoted_insert_pending = false;
  const char *notation = key_to_notation(key, mods);
  const char *literal = notation_to_literal(notation);
  for (int i = 0; i < quoted_insert_arg; i++) {
    insert(literal);
  }
  quoted_insert_arg = 1;
  return true;
}

// Add this function in main.c or edit.c
// Helper function to check if there are unmatched closing characters of a
// specific type after point
static bool has_unmatched_closing_after(Buffer *buffer, size_t point,
                                        char opening, char closing) {
  size_t buf_len = rope_char_length(buffer->rope);
  if (point >= buf_len)
    return false;

  int balance = 0;

  // Scan from beginning to current point to get initial balance
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, 0);
  uint32_t ch;

  while (iter.char_pos < point) {
    if (!rope_iter_next_char(&iter, &ch))
      break;

    if (ch == (uint32_t)opening) {
      balance++;
    } else if (ch == (uint32_t)closing) {
      balance--;
    }
  }

  // Now scan from point to end, checking if balance ever goes negative
  while (iter.char_pos < buf_len) {
    if (!rope_iter_next_char(&iter, &ch))
      break;

    if (ch == (uint32_t)opening) {
      balance++;
    } else if (ch == (uint32_t)closing) {
      balance--;
      // If balance goes negative, we found an unmatched closing char
      if (balance < 0) {
        rope_iter_destroy(&iter);
        return true;
      }
    }
  }

  rope_iter_destroy(&iter);
  return false;
}

// TODO OBSIDIAN Capslock doesn't work
// CAPS j notation should come as J
void self_insert_command() {
  bool delete_selection_mode =
      lisp_hot_bool(LISP_HOT_BOOL_DELETE_SELECTION_MODE);
  if (delete_selection_mode && current_buffer->region.active) {
    delete_active_region();
  } else {
    deactivate_mark(); // TODO Replace region if...
  }

  clear_minibuffer_message();

  int arg = get_prefix_arg();
  int repeat = arg == 0 ? 0 : abs(arg);
  if (repeat == 0)
    return;

  // Translate special key notations to actual characters
  const char *text_to_insert = last_notation;
  char special_char[2] = {0};

  if (strcmp(last_notation, "SPC") == 0 || strcmp(last_notation, " ") == 0) {
    special_char[0] = ' ';
    text_to_insert = special_char;
  } else if (strcmp(last_notation, "TAB") == 0) {
    special_char[0] = '\t';
    text_to_insert = special_char;
  }

  bool electric_pair_mode = lisp_hot_bool(LISP_HOT_BOOL_ELECTRIC_PAIR_MODE);

  // Handle electric pairing (only for single-byte characters)
  if (electric_pair_mode && text_to_insert[1] == '\0') {
    char ch = text_to_insert[0];
    char closing_char = 0;
    bool should_pair = false;
    bool is_closing = false;

    switch (ch) {
    case '(':
      closing_char = ')';
      should_pair = true;
      break;
    case '[':
      closing_char = ']';
      should_pair = true;
      break;
    case '{':
      closing_char = '}';
      should_pair = true;
      break;
    case '<':
      closing_char = '>';
      should_pair = true;
      break;
    case '"':
      closing_char = '"';
      should_pair = true;
      break;
    case '\'':
      closing_char = '\'';
      should_pair = true;
      break;
    case '`':
      closing_char = '`';
      should_pair = true;
      break;

    case ')':
    case ']':
    case '}':
    case '>':
      is_closing = true;
      break;
    }

    // If we typed a closing character, check if it matches the next character
    if (is_closing) {
      size_t buf_len = rope_char_length(current_buffer->rope);
      if (current_buffer->pt < buf_len) {
        uint32_t next_char =
            rope_char_at(current_buffer->rope, current_buffer->pt);

        if (next_char == (uint32_t)ch) {
          set_point(current_buffer->pt + 1);

          if (lisp_hot_bool(LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE) &&
              lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE)) {
            hide_cursor_if_available();
            lisp_c_define("pointer-visible", LISP_NIL);
          }
          return;
        }
      }
    }

    if (should_pair) {
      bool has_unmatched = has_unmatched_closing_after(
          current_buffer, current_buffer->pt, ch, closing_char);

      if (has_unmatched) {
        insert_repeated(text_to_insert, repeat);

        if (lisp_hot_bool(LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE) &&
            lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE)) {
          hide_cursor_if_available();
          lisp_c_define("pointer-visible", LISP_NIL);
        }
        return;
      }

      // Insert both characters at once
      char pair_str[3] = {ch, closing_char, '\0'};
      insert_repeated(pair_str, repeat);

      // Move point back one position (between the pair)
      set_point(current_buffer->pt - 1);

      if (lisp_hot_bool(LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE) &&
          lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE)) {
        hide_cursor_if_available();
        lisp_c_define("pointer-visible", LISP_NIL);
      }
      return;
    }
  }

  // Normal insertion - insert the (possibly translated) text
  insert_repeated(text_to_insert, repeat);

  if (lisp_hot_bool(LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE) &&
      lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE)) {
    hide_cursor_if_available();
    lisp_c_define("pointer-visible", LISP_NIL);
  }
}

// Returned by delete_impl() when the delete was refused because the text is
// read-only.  Buffer positions are always < rope length, so SIZE_MAX is
// unambiguous as a failure sentinel.
#define DELETE_FAILED SIZE_MAX

// Deletes `count` characters at `pos`, returning the position text collapsed
// to, or DELETE_FAILED if a read-only guard refused the operation.
//
// Read-only refusal used to unwind via longjmp, which forced every caller to
// install a setjmp and left all their locals indeterminate across the jump.
// Propagating a status code instead is both cheaper and correct.
static size_t delete_impl(size_t pos, size_t count) {
  size_t text_len = rope_char_length(current_buffer->rope);
  if (count == 0) {
    if (pos == 0)
      message("Beginning of buffer");
    else if (pos >= text_len)
      message("End of buffer");
    return pos;
  }
  if (pos >= text_len) {
    message("End of buffer");
    return pos;
  }
  if (count > text_len - pos)
    count = text_len - pos;
  if (!count)
    return pos;

  undo_record_position(current_buffer, current_buffer->pt);
  if (!buffer_edit_delete(current_buffer, pos, count,
                          BUFFER_EDIT_RECORD_UNDO |
                              BUFFER_EDIT_CHECK_READ_ONLY |
                              BUFFER_EDIT_VISUAL_EVENT))
    return DELETE_FAILED;
  return pos;
}

// Aborts the enclosing command when the delete is refused, so the cursor is
// left untouched when nothing was actually deleted.
#define delete(pos, count)                                                     \
  do {                                                                         \
    if (delete_impl((pos), (count)) == DELETE_FAILED) {                        \
      return;                                                                  \
    }                                                                          \
  } while (0)

bool is_pair(uint32_t left, uint32_t right) {
  return (left == '(' && right == ')') || (left == '[' && right == ']') ||
         (left == '{' && right == '}') || (left == '<' && right == '>') ||
         (left == '"' && right == '"') || (left == '\'' && right == '\'') ||
         (left == '`' && right == '`');
}

void delete_backward_char() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  if (current_buffer->region.active) {
    delete_active_region();
    return;
  }

  bool electric_pair_mode = lisp_get_bool("electric-pair-mode", false);
  int count = abs(arg);

  if (arg > 0) {
    // Delete backward
    if ((size_t)count > current_buffer->pt) {
      count = current_buffer->pt;
    }

    // Check for pairs to delete
    if (electric_pair_mode) {
      size_t buffer_len = rope_char_length(current_buffer->rope);
      int pairs_deleted = 0;

      for (int i = 0; i < count; i++) {
        size_t pos = current_buffer->pt - i - 1 - pairs_deleted;

        // Check if we can look at both chars
        if (pos < buffer_len && pos + 1 < buffer_len) {
          uint32_t char_before = rope_char_at(current_buffer->rope, pos);
          uint32_t char_after = rope_char_at(current_buffer->rope, pos + 1);

          if (is_pair(char_before, char_after)) {
            pairs_deleted++;
          }
        }
      }

      // Delete the characters plus the paired closing ones
      delete(current_buffer->pt - count, count + pairs_deleted);
      set_point(current_buffer->pt - count);
    } else {
      delete(current_buffer->pt - count, count);
      set_point(current_buffer->pt - count);
    }
  } else {
    // Negative arg: delete forward
    delete(current_buffer->pt, count);
  }
}

void save_buffer() {
  if (!current_buffer)
    return;

  char err[512];
  if (!fileio_save_buffer(current_buffer, err, sizeof(err))) {
    message("%s", err[0] ? err : "Unable to save buffer");
    return;
  }

  current_buffer->modified = false;
  message("Wrote %s", current_buffer->filename);
}

void delete_char() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int count = abs(arg);
  if (arg > 0) {
    // Delete forward
    delete(current_buffer->pt, count);
  } else {
    // Delete backward
    if ((size_t)count > current_buffer->pt) {
      count = current_buffer->pt;
    }
    delete(current_buffer->pt - count, count);
    set_point(current_buffer->pt - count);
  }
}

void newline() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  if (arg < 0) {
    message("Repetition argument has to be non-negative");
    return;
  }

  for (int i = 0; i < arg; i++) {
    insert("\n");
  }
}

void open_line() {
  size_t start_pt = current_buffer->pt;
  newline();
  set_point(start_pt);
}

void split_line() {
  size_t text_len = rope_char_length(current_buffer->rope);

  // Skip forward over spaces and tabs
  while (current_buffer->pt < text_len) {
    uint32_t ch = rope_char_at(current_buffer->rope, current_buffer->pt);
    if (ch != ' ' && ch != '\t')
      break;
    set_point(current_buffer->pt + 1);
  }

  size_t col = current_column();
  size_t pos = current_buffer->pt;

  insert("\n");

  for (size_t i = 0; i < col; i++) {
    insert(" ");
  }

  // Go back
  set_point(pos);
}

void forward_char() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;
  move_point(arg);
}

void backward_char() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;
  move_point(-arg);
}

// Check if two positions have different field values
static bool different_fields(size_t pos1, size_t pos2) {
  Lisp field1 = get_text_property_field(current_buffer, pos1);
  Lisp field2 = get_text_property_field(current_buffer, pos2);

  // Both have no field - same field
  if (lisp_is_false(field1) && lisp_is_false(field2)) {
    return false;
  }

  // One has field, other doesn't - different fields
  if (lisp_is_false(field1) || lisp_is_false(field2)) {
    return true;
  }

  // Both have fields - compare values
  return lisp_is_false(lisp_equal_p(field1, field2));
}

// Constrain target position to not cross field boundaries
static size_t constrain_to_field(size_t target_pos, size_t original_pos) {
  if (target_pos == original_pos) {
    return target_pos;
  }

  size_t text_len = rope_char_length(current_buffer->rope);
  bool moving_backward = target_pos < original_pos;

  if (moving_backward) {
    // Scan from target to original, stop at first field boundary
    for (size_t pos = target_pos; pos < original_pos; pos++) {
      if (different_fields(pos, pos + 1)) {
        // Found boundary - return position after it
        return pos + 1;
      }
    }
  } else {
    // Moving forward - scan from original to target
    for (size_t pos = original_pos; pos < target_pos && pos < text_len; pos++) {
      if (different_fields(pos, pos + 1)) {
        // Found boundary - return position before it
        return pos + 1;
      }
    }
  }

  return target_pos;
}

/* Resolve the 0-based line that a forward/backward line motion with prefix
 * argument `n` lands on, clamped to the buffer's line range. Shared by
 * line_beginning_position() and line_end_position(). */
static size_t line_motion_target_line(int n) {
  Buffer *buf = current_buffer;
  long cur = (long)line_index_at_pos(buf, buf->pt);
  long lines = (long)buffer_line_count(buf);

  long target = cur + (n > 0 ? n - 1 : n);
  if (target < 0)
    target = 0;
  if (target > lines - 1)
    target = lines - 1;
  return (size_t)target;
}

size_t line_beginning_position(int n) {
  return line_start_for_line(current_buffer, line_motion_target_line(n));
}

size_t line_end_position(int n) {
  Buffer *buf = current_buffer;
  size_t target = line_motion_target_line(n);

  // The last line has no terminating newline, so it ends at the buffer end.
  if (target + 1 >= buffer_line_count(buf))
    return rope_char_length(buf->rope);
  return line_start_for_line(buf, target + 1) - 1;
}

size_t current_column() {
  size_t line_start = line_beginning_position(1);
  return current_buffer->pt - line_start;
}

// Freeze the current column in `goal-column' so vertical motion keeps it
// (get_effective_goal_column below reads it).  An explicit prefix argument N
// freezes column N instead.  dired uses this after moving point to the
// filename column, so up/down stay aligned with the names.
void set_goal_column() {
  if (argument_manually_set) {
    Lisp sym = edit_symbol(&goal_column_symbol, "goal-column");
    lisp_setq_impl(sym, lisp_from_int(get_prefix_arg()));
    argument_manually_set = false;
    set_raw_prefix_arg(false);
    return;
  }
  Lisp sym = edit_symbol(&goal_column_symbol, "goal-column");
  lisp_setq_impl(sym, lisp_from_size_t(current_column()));
}

static size_t get_effective_goal_column() {
  // First check if goal-column is set (semipermanent)
  Lisp goal_col_sym = edit_symbol(&goal_column_symbol, "goal-column");
  Lisp goal_col_val = buffer_local_value(goal_col_sym, current_buffer);

  if (lisp_is_true(goal_col_val) && lisp_is_integer(goal_col_val)) {
    return lisp_to_size_t(goal_col_val);
  }

  // Fall back to temporary-goal-column
  Lisp temp_sym =
      edit_symbol(&temporary_goal_column_symbol, "temporary-goal-column");
  Lisp temp_val = buffer_local_value(temp_sym, current_buffer);
  if (lisp_is_integer(temp_val)) {
    return lisp_to_size_t(temp_val);
  }

  return 0;
}

static void set_temporary_goal_column(size_t column) {
  if (!current_buffer)
    return;
  if (current_buffer->temporary_goal_column_valid &&
      current_buffer->temporary_goal_point == current_buffer->pt &&
      current_buffer->temporary_goal_edit_serial == current_buffer->edit_serial)
    return;
  current_buffer->temporary_goal_column = column;
  current_buffer->temporary_goal_column_valid = true;
  current_buffer->temporary_goal_point = current_buffer->pt;
  current_buffer->temporary_goal_edit_serial = current_buffer->edit_serial;
  goal_cache_fast_update_count++;
}

void update_goal_column() { set_temporary_goal_column(current_column()); }

void clear_line_move_visual_goal_x(void) {
  if (current_buffer) {
    current_buffer->line_move_visual_goal_x_valid = false;
    current_buffer->line_move_visual_goal_x_host_override = true;
  }
}

// MAYBE TODO in emacs it check if `goal-column' is set to decide whether to use
// visual movement, i don't think it makes much sense to disable visual movement
// if `goal-column' is set, I'll not do it for now..
void line_move() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  // Check if goal-column is set (overrides line-move-visual)
  Lisp goal_col_sym = edit_symbol(&goal_column_symbol, "goal-column");
  Lisp goal_col_val = buffer_local_value(goal_col_sym, current_buffer);
  bool has_goal_column = lisp_is_true(goal_col_val);

  // Check if we should use visual line movement
  bool line_move_visual_enabled = lisp_get_bool("line-move-visual", true);

  // Check truncate-lines using buffer-local value
  Lisp truncate_lines_sym = lisp_from_utf8_symbol("truncate-lines");
  Lisp truncate_lines_val =
      buffer_local_value(truncate_lines_sym, current_buffer);
  bool truncate_lines = lisp_is_true(truncate_lines_val);

  // Determine if we should use visual movement
  // goal-column overrides line-move-visual
  bool use_visual =
      !has_goal_column && line_move_visual_enabled && !truncate_lines;

  if (use_visual) {
    line_move_visual();
  } else {
    line_move_logical();
  }
}

void line_move_logical() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t text_len = rope_char_length(current_buffer->rope);
  size_t starting_pt = current_buffer->pt;

  for (int i = 0; i < count; i++) {
    if (direction > 0) {
      // Move down
      size_t pos = current_buffer->pt;
      while (pos < text_len &&
             rope_char_at(current_buffer->rope, pos) != '\n') {
        pos++;
      }

      if (pos >= text_len) {
        // Can't move any further - we're at the last line
        bool add_newlines = lisp_get_bool("next-line-add-newlines", false);

        if (add_newlines) {
          set_point(text_len);
          insert("\n");
          text_len++;
        } else {
          end_of_buffer();
          message("End of buffer");
        }
        return;
      }

      pos++; // Move past newline

      size_t line_start = pos;
      size_t line_end = pos;
      while (line_end < text_len &&
             rope_char_at(current_buffer->rope, line_end) != '\n') {
        line_end++;
      }

      size_t line_length = line_end - line_start;
      if (get_effective_goal_column() <= line_length) {
        set_point(line_start + get_effective_goal_column());
      } else {
        set_point(line_end);
      }
    } else {
      // Move up
      size_t pos = current_buffer->pt;
      while (pos > 0 && rope_char_at(current_buffer->rope, pos - 1) != '\n') {
        pos--;
      }

      if (pos == 0) {
        if (current_buffer->pt == starting_pt) {
          message("Beginning of buffer");
        }
        return;
      }

      pos--; // Move before newline

      size_t line_start = pos;
      while (line_start > 0 &&
             rope_char_at(current_buffer->rope, line_start - 1) != '\n') {
        line_start--;
      }

      size_t line_length = pos - line_start;
      if (get_effective_goal_column() <= line_length) {
        set_point(line_start + get_effective_goal_column());
      } else {
        set_point(pos);
      }
    }
  }
}

static float get_char_advance(Buffer *buffer, size_t i, uint32_t ch,
                              Font *char_font, float current_x,
                              float line_start_x) {
  if (ch == '\t') {
    Lisp tab_width_sym = lisp_from_utf8_symbol("tab-width");
    Lisp tab_width_val = buffer_local_value(tab_width_sym, buffer);
    int tab_width = lisp_to_int(tab_width_val);
    float tab_pixel_width = tab_width * selected_frame->column_width;

    Lisp display_prop =
        get_text_property(buffer, i, lisp_from_utf8_symbol("display"));
    if (lisp_is_pair(display_prop) && lisp_is_symbol(lisp_car(display_prop))) {
      char *head_str =
          lisp_to_locale_string(lisp_symbol_to_string(lisp_car(display_prop)));
      bool is_space_spec = strcmp(head_str, "space") == 0;
      free(head_str);

      if (is_space_spec) {
        Lisp plist = lisp_cdr(display_prop);
        while (lisp_is_pair(plist) && lisp_is_pair(lisp_cdr(plist))) {
          Lisp key = lisp_car(plist);
          Lisp val = lisp_cadr(plist);
          if (lisp_is_symbol(key)) {
            char *key_str = lisp_to_locale_string(lisp_symbol_to_string(key));
            if (strcmp(key_str, ":align-to") == 0 && lisp_is_number(val)) {
              free(key_str);
              float target_x = line_start_x + (float)lisp_to_double(val);
              float advance = target_x - current_x;
              return advance < 0 ? 0 : advance;
            } else if (strcmp(key_str, ":width") == 0 && lisp_is_number(val)) {
              free(key_str);
              return (float)lisp_to_double(val) * selected_frame->column_width;
            }
            free(key_str);
          }
          plist = lisp_cddr(plist);
        }
      }
    }
    return tab_pixel_width;
  }

  Character *char_info = font_get_character(char_font, ch);
  return char_info ? char_info->ax : character_width(char_font, ch);
}

void line_move_visual() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  Window *win = selected_frame->wm.selected;
  if (!win) {
    line_move_logical();
    return;
  }

  Face *default_face = get_face(FACE_DEFAULT);
  Font *default_font = default_face ? get_face_font(default_face) : NULL;
  if (!default_font) {
    line_move_logical();
    return;
  }

  float start_x = win->x + selected_frame->left_fringe_width;
  float max_x = start_x + (win->width - (selected_frame->left_fringe_width +
                                         selected_frame->right_fringe_width));
  float window_width = max_x - start_x;

  wrap_cache_ensure(current_buffer, window_width, max_x - start_x);
  WrapCache *wcache = &current_buffer->wrap_cache;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t text_len = rope_char_length(current_buffer->rope);

  // --- Goal x management ---
  // We store the visual goal x position as a buffer-local float.
  // This is what Emacs does internally for line-move-visual.
  Lisp visual_goal_sym =
      edit_symbol(&line_move_visual_goal_x_symbol, "line-move-visual-goal-x");
  Lisp visual_goal_val = buffer_local_value(visual_goal_sym, current_buffer);

  float goal_x;
  bool have_visual_goal = lisp_is_true(lisp_real_p(visual_goal_val)) ||
                          lisp_is_true(lisp_integer_p(visual_goal_val));

  if (!have_visual_goal) {
    size_t pos = current_buffer->pt;

    // Find start of current visual line via wrap cache — O(log n)
    size_t visual_line_start = pos;
    if (wcache->count > 0) {
      size_t lo = 0, hi = wcache->count;
      while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (wcache->wrap_positions[mid] < pos)
          lo = mid + 1;
        else
          hi = mid;
      }
      // lo = first wrap >= pos; the wrap before it (lo-1) is the start of our
      // visual line
      visual_line_start = (lo > 0) ? wcache->wrap_positions[lo - 1] : 0;
      // but only if it's on the same logical line
      size_t log_start = line_at_char(current_buffer, pos);
      if (visual_line_start < log_start)
        visual_line_start = log_start;
    } else {
      visual_line_start = line_at_char(current_buffer, pos);
    }

    // Walk only from visual line start to pos — O(visual line width)
    float x = start_x;
    rope_iter_t rit;
    rope_iter_init(&rit, current_buffer->rope, visual_line_start);
    uint32_t ch;
    size_t i = visual_line_start;
    while (i < pos && rope_iter_next_char(&rit, &ch)) {
      int face_id = get_text_property_face(current_buffer, i);
      Face *face = face_for_id(face_id, default_face);
      // Memoise the font per face run: get_face_font() otherwise walks
      // the font registry for every character on the visual line.
      static int memo_face_id = -1;
      static Font *memo_font = NULL;
      if (face_id != memo_face_id) {
        memo_face_id = face_id;
        memo_font = get_face_font(face);
        if (!memo_font)
          memo_font = default_font;
      }
      x += get_char_advance(current_buffer, i, ch, memo_font, x, start_x);
      i++;
    }
    rope_iter_destroy(&rit);
    goal_x = x;

    lisp_setq_impl(visual_goal_sym, lisp_from_double((double)goal_x));
  } else {
    goal_x = (float)lisp_to_double(visual_goal_val);
  }

  for (int iter = 0; iter < count; iter++) {
    size_t pos = current_buffer->pt;

    // Use wrap cache to find current visual line bounds — O(log n)
    // Binary search for the largest wrap_position <= pos
    size_t vis_line_start, vis_line_end;
    {
      size_t lo = 0, hi = wcache->count;
      while (lo < hi) {
        size_t mid = lo + (hi - lo) / 2;
        if (wcache->wrap_positions[mid] <= pos)
          lo = mid + 1;
        else
          hi = mid;
      }
      // lo-1 is index of last wrap <= pos (that's our visual line start)
      // lo   is index of first wrap > pos (that's our visual line end)
      size_t log_start = line_at_char(current_buffer, pos);
      size_t log_end = next_line_at_char(current_buffer, pos);
      // log_end points past the '\n', we want the '\n' position
      if (log_end > 0 && log_end <= text_len &&
          rope_char_at(current_buffer->rope, log_end - 1) == '\n')
        log_end--;

      vis_line_start = (lo > 0 && wcache->wrap_positions[lo - 1] >= log_start)
                           ? wcache->wrap_positions[lo - 1]
                           : log_start;
      vis_line_end =
          (lo < wcache->count && wcache->wrap_positions[lo] <= log_end)
              ? wcache->wrap_positions[lo]
              : log_end;
    }

#define FIND_POS_AT_GOAL_X_ITER(seg_start, seg_end, out_pos)                   \
  do {                                                                         \
    float _x = start_x;                                                        \
    size_t _p = (seg_start);                                                   \
    rope_iter_t _rit;                                                          \
    rope_iter_init(&_rit, current_buffer->rope, _p);                           \
    uint32_t _ch;                                                              \
    while (_p < (seg_end) && rope_iter_next_char(&_rit, &_ch)) {               \
      int _fid = get_text_property_face(current_buffer, _p);                   \
      Face *_face = (_fid == FACE_DEFAULT) ? default_face : get_face(_fid);    \
      if (!_face)                                                              \
        _face = default_face;                                                  \
      Font *_font = get_face_font(_face);                                      \
      if (!_font)                                                              \
        _font = default_font;                                                  \
      float _cw =                                                              \
          get_char_advance(current_buffer, _p, _ch, _font, _x, start_x);       \
      if (_x + _cw * 0.5f >= goal_x)                                           \
        break;                                                                 \
      _x += _cw;                                                               \
      _p++;                                                                    \
    }                                                                          \
    rope_iter_destroy(&_rit);                                                  \
    (out_pos) = _p;                                                            \
  } while (0)

    if (direction > 0) {
      if (vis_line_end < text_len &&
          rope_char_at(current_buffer->rope, vis_line_end) != '\n') {
        // Next visual line is a wrap within the same logical line
        size_t next_vis_start = vis_line_end;
        // Find its end: next wrap after next_vis_start
        size_t lo2 = 0, hi2 = wcache->count;
        while (lo2 < hi2) {
          size_t mid = lo2 + (hi2 - lo2) / 2;
          if (wcache->wrap_positions[mid] <= next_vis_start)
            lo2 = mid + 1;
          else
            hi2 = mid;
        }
        size_t log_end2 = next_line_at_char(current_buffer, next_vis_start);
        if (log_end2 > 0 && log_end2 <= text_len &&
            rope_char_at(current_buffer->rope, log_end2 - 1) == '\n')
          log_end2--;
        size_t next_vis_end =
            (lo2 < wcache->count && wcache->wrap_positions[lo2] <= log_end2)
                ? wcache->wrap_positions[lo2]
                : log_end2;
        size_t target_pos;
        FIND_POS_AT_GOAL_X_ITER(next_vis_start, next_vis_end, target_pos);
        set_point(target_pos);
      } else {
        // Move to next logical line
        size_t log_end = next_line_at_char(current_buffer, pos);
        if (log_end >= text_len) {
          bool add_newlines = lisp_get_bool("next-line-add-newlines", false);
          if (add_newlines) {
            set_point(text_len);
            insert("\n");
          } else {
            end_of_buffer();
            message("End of buffer");
          }
          return;
        }
        // log_end is start of next logical line
        // Find its first visual line end via wrap cache
        size_t lo2 = 0, hi2 = wcache->count;
        while (lo2 < hi2) {
          size_t mid = lo2 + (hi2 - lo2) / 2;
          if (wcache->wrap_positions[mid] <= log_end)
            lo2 = mid + 1;
          else
            hi2 = mid;
        }
        size_t next_log_end = next_line_at_char(current_buffer, log_end);
        if (next_log_end > 0 && next_log_end <= text_len &&
            rope_char_at(current_buffer->rope, next_log_end - 1) == '\n')
          next_log_end--;
        size_t first_vis_end =
            (lo2 < wcache->count && wcache->wrap_positions[lo2] <= next_log_end)
                ? wcache->wrap_positions[lo2]
                : next_log_end;
        size_t target_pos;
        FIND_POS_AT_GOAL_X_ITER(log_end, first_vis_end, target_pos);
        set_point(target_pos);
      }
    } else {
      if (pos == 0) {
        message("Beginning of buffer");
        return;
      }
      if (vis_line_start > line_at_char(current_buffer, pos)) {
        // Previous visual line is a wrap within the same logical line
        size_t prev_vis_end = vis_line_start;
        // Find its start: largest wrap < prev_vis_end
        size_t lo2 = 0, hi2 = wcache->count;
        while (lo2 < hi2) {
          size_t mid = lo2 + (hi2 - lo2) / 2;
          if (wcache->wrap_positions[mid] < prev_vis_end)
            lo2 = mid + 1;
          else
            hi2 = mid;
        }
        size_t log_start2 = line_at_char(current_buffer, prev_vis_end);
        size_t prev_vis_start =
            (lo2 > 0 && wcache->wrap_positions[lo2 - 1] >= log_start2)
                ? wcache->wrap_positions[lo2 - 1]
                : log_start2;
        size_t target_pos;
        FIND_POS_AT_GOAL_X_ITER(prev_vis_start, prev_vis_end, target_pos);
        set_point(target_pos);
      } else {
        // Move to previous logical line
        size_t log_start = line_at_char(current_buffer, pos);
        if (log_start == 0) {
          message("Beginning of buffer");
          return;
        }
        size_t prev_log_end = log_start - 1; // the '\n'
        size_t prev_log_start = line_at_char(current_buffer, prev_log_end);
        // Find last visual line of previous logical line
        size_t lo2 = 0, hi2 = wcache->count;
        while (lo2 < hi2) {
          size_t mid = lo2 + (hi2 - lo2) / 2;
          if (wcache->wrap_positions[mid] < prev_log_end)
            lo2 = mid + 1;
          else
            hi2 = mid;
        }
        size_t last_vis_start =
            (lo2 > 0 && wcache->wrap_positions[lo2 - 1] >= prev_log_start)
                ? wcache->wrap_positions[lo2 - 1]
                : prev_log_start;
        size_t target_pos;
        FIND_POS_AT_GOAL_X_ITER(last_vis_start, prev_log_end, target_pos);
        set_point(target_pos);
      }
    }

#undef FIND_POS_AT_GOAL_X_ITER
  }
}

void next_line() { line_move(); }

void previous_line() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  line_move();
}

void next_logical_line() { line_move_logical(); }

void previous_logical_line() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  line_move_logical();
}

void beginning_of_line() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  size_t orig = current_buffer->pt;
  size_t target = line_beginning_position(arg);

  // Constrain to field boundaries (only for beginning-of-line)
  target = constrain_to_field(target, orig);

  set_point(target);
}

void end_of_line() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  // end-of-line doesn't respect field property
  size_t target = line_end_position(arg);
  set_point(target);
}

/* Bounds of the logical line containing pos, via the newline cache. */
static void logical_line_bounds(size_t pos, size_t *start_out,
                                size_t *end_out) {
  Buffer *buf = current_buffer;
  size_t line = line_index_at_pos(buf, pos);
  *start_out = line_start_for_line(buf, line);
  if (line + 1 < buffer_line_count(buf))
    *end_out = line_start_for_line(buf, line + 1) - 1;
  else
    *end_out = rope_char_length(buf->rope);
}

/* Characters that fit on one visual line of the selected window. Matches the
 * per-character `x += char_width` accumulation done while drawing, so visual
 * line starts fall at logical_start + k * columns. */
static size_t visual_line_columns() {
  Window *win = selected_frame->wm.selected;
  if (!win)
    return 1;
  float start_x = win->x + selected_frame->left_fringe_width;
  float max_x = start_x + (win->width - (selected_frame->left_fringe_width +
                                         selected_frame->right_fringe_width));
  float char_width = selected_frame->column_width;
  if (char_width <= 0.0f)
    return 1;
  float usable = max_x - start_x - char_width;
  if (usable < 0.0f)
    return 1;
  return (size_t)(usable / char_width) + 1;
}

/* Resolve the start of the visual line containing pos, or its end when
 * `forward` is set. Wrap points only exist inside the logical line, so pos is
 * first clamped to it. */
static void visual_line_motion(size_t pos, bool forward, size_t *out) {
  size_t logical_start, logical_end;
  logical_line_bounds(pos, &logical_start, &logical_end);

  if (logical_end <= logical_start) {
    *out = logical_start;
    return;
  } /* empty line */
  if (pos >= logical_end)
    pos = logical_end - 1;

  size_t columns = visual_line_columns();
  size_t start = logical_start + (pos - logical_start) / columns * columns;
  if (!forward) {
    *out = start;
    return;
  }

  size_t next = start + columns;
  *out = next < logical_end ? next - 1 : logical_end;
}

void beginning_of_visual_line() {
  size_t target;
  visual_line_motion(current_buffer->pt, false, &target);
  set_point(target);
}

void end_of_visual_line() {
  size_t target;
  visual_line_motion(current_buffer->pt, true, &target);
  set_point(target);
}

// TODO Support ARG
void beginning_of_buffer() { set_point(0); }

// TODO Support ARG
void end_of_buffer() {
  size_t text_len = rope_char_length(current_buffer->rope); // O(1) cached!
  set_point(text_len);
}

// Helper function to check if a line is blank (only whitespace or empty)
static bool is_line_blank(Buffer *buffer, size_t line_start, size_t line_end) {
  for (size_t i = line_start; i < line_end; i++) {
    uint32_t ch = rope_char_at(buffer->rope, i);
    if (ch != ' ' && ch != '\t') {
      return false;
    }
  }
  return true;
}

void delete_blank_lines() {
  size_t text_len = rope_char_length(current_buffer->rope);
  if (text_len == 0)
    return;

  size_t line_start = line_beginning_position(1);
  size_t line_end = line_end_position(1);
  bool current_blank = is_line_blank(current_buffer, line_start, line_end);

  // Case 1: On nonblank line - delete following blank lines
  if (!current_blank) {
    size_t pos = line_end;
    if (pos < text_len && rope_char_at(current_buffer->rope, pos) == '\n')
      pos++;

    size_t delete_start = pos;
    while (pos < text_len) {
      size_t next_start = pos;
      size_t next_end = pos;
      while (next_end < text_len &&
             rope_char_at(current_buffer->rope, next_end) != '\n') {
        next_end++;
      }

      if (!is_line_blank(current_buffer, next_start, next_end))
        break;

      pos = next_end;
      if (pos < text_len && rope_char_at(current_buffer->rope, pos) == '\n')
        pos++;
    }

    if (pos > delete_start) {
      delete(delete_start, pos - delete_start);
    }
    return;
  }

  // Current line is blank - find the blank region boundaries
  size_t region_start = line_start;
  size_t pos = line_start;

  // Scan upward for blank lines
  while (pos > 0) {
    size_t prev_end = pos - 1;
    size_t prev_start = prev_end;
    while (prev_start > 0 &&
           rope_char_at(current_buffer->rope, prev_start - 1) != '\n') {
      prev_start--;
    }

    if (!is_line_blank(current_buffer, prev_start, prev_end))
      break;

    region_start = prev_start;
    pos = prev_start;
  }

  // Scan downward for blank lines
  pos = line_end;
  if (pos < text_len && rope_char_at(current_buffer->rope, pos) == '\n')
    pos++;

  size_t region_end = pos;
  while (pos < text_len) {
    size_t next_start = pos;
    size_t next_end = pos;
    while (next_end < text_len &&
           rope_char_at(current_buffer->rope, next_end) != '\n') {
      next_end++;
    }

    if (!is_line_blank(current_buffer, next_start, next_end))
      break;

    region_end = next_end;
    if (region_end < text_len &&
        rope_char_at(current_buffer->rope, region_end) == '\n') {
      region_end++;
    }
    pos = region_end;
  }

  // Check if isolated (no blank lines before or after)
  bool isolated =
      (region_start == line_start &&
       region_end ==
           line_end + (line_end < text_len && rope_char_at(current_buffer->rope,
                                                           line_end) == '\n'
                           ? 1
                           : 0));

  if (isolated) {
    // Case 2: Isolated blank line - delete it
    size_t delete_end = line_end;
    if (delete_end < text_len &&
        rope_char_at(current_buffer->rope, delete_end) == '\n') {
      delete_end++;
    }
    delete(line_start, delete_end - line_start);
    set_point(line_start);
  } else {
    // Case 3: Surrounded by blank lines - delete all, keep one
    delete(region_start, region_end - region_start);
    set_point(region_start);
    insert("\n");
    set_point(region_start);
  }
}

void back_to_indentation() {
  beginning_of_line();
  size_t text_len = rope_char_length(current_buffer->rope);

  // Skip forward over spaces and tabs
  while (current_buffer->pt < text_len) {
    uint32_t ch = rope_char_at(current_buffer->rope, current_buffer->pt);
    if (ch != ' ' && ch != '\t') {
      break;
    }
    set_point(current_buffer->pt + 1);
  }

  update_goal_column();
}

void delete_indentation() {
  int arg = get_prefix_arg();
  bool has_prefix = (arg != 0); // Check if user provided explicit prefix

  // Check if region is active and no prefix arg was given
  if (current_buffer->region.active && !has_prefix) {
    // Join all lines in region
    size_t start, end;
    region_bounds(&start, &end);

    if (start == end) {
      current_buffer->region.active = false;
      return;
    }

    // Move to start of region
    set_point(start);

    // Find the start of the first line in region
    size_t first_line_start = line_beginning_position(1);

    // Find the end of the last line in region
    size_t saved_pt = current_buffer->pt;
    set_point(end);
    size_t last_line_end = line_end_position(1);
    set_point(saved_pt);

    // Move to beginning of first line
    set_point(first_line_start);

    // Keep joining lines until we've covered the region
    while (current_buffer->pt < last_line_end) {
      size_t line_end = line_end_position(1);
      size_t text_len = rope_char_length(current_buffer->rope);

      // If at end of buffer, stop
      if (line_end >= text_len)
        break;

      // Check if there's a newline after this line
      if (rope_char_at(current_buffer->rope, line_end) != '\n')
        break;

      // Move to end of line
      set_point(line_end);

      // Perform the join (same as single line join below)
      size_t join_pos = current_buffer->pt;

      // Delete the newline
      if (join_pos < text_len &&
          rope_char_at(current_buffer->rope, join_pos) == '\n') {
        delete(join_pos, 1);
        text_len--;
        last_line_end--; // Adjust end position
      }

      // Delete whitespace at beginning of next line
      while (join_pos < text_len) {
        uint32_t ch = rope_char_at(current_buffer->rope, join_pos);
        if (ch != ' ' && ch != '\t')
          break;
        delete(join_pos, 1);
        text_len--;
        last_line_end--; // Adjust end position
      }

      // Delete whitespace before the join point
      while (join_pos > 0) {
        uint32_t ch = rope_char_at(current_buffer->rope, join_pos - 1);
        if (ch != ' ' && ch != '\t')
          break;
        join_pos--;
        delete(join_pos, 1);
        text_len--;
        last_line_end--; // Adjust end position
        set_point(join_pos);
      }

      // Insert a single space (unless we're at beginning of buffer or after
      // opening paren)
      bool need_space = true;
      if (current_buffer->pt == 0) {
        need_space = false;
      } else if (current_buffer->pt > 0) {
        uint32_t prev_ch =
            rope_char_at(current_buffer->rope, current_buffer->pt - 1);
        // Don't add space after opening parens/brackets
        if (prev_ch == '(' || prev_ch == '[' || prev_ch == '{') {
          need_space = false;
        }
      }

      // Check if next char is closing paren
      if (need_space && current_buffer->pt < text_len) {
        uint32_t next_ch =
            rope_char_at(current_buffer->rope, current_buffer->pt);
        if (next_ch == ')' || next_ch == ']' || next_ch == '}') {
          need_space = false;
        }
      }

      if (need_space) {
        insert(" ");
        last_line_end++; // Adjust end position
      }
    }

    current_buffer->region.active = false;
    return;
  }

  // Single line join (with or without prefix arg)
  size_t next_line_was_empty = false;

  if (has_prefix && arg > 0) {
    // With prefix arg: join current line to FOLLOWING line
    size_t line_end = line_end_position(1);
    size_t text_len = rope_char_length(current_buffer->rope);

    // Check if we're at last line
    if (line_end >= text_len) {
      return;
    }

    // Check if there's a newline
    if (rope_char_at(current_buffer->rope, line_end) != '\n') {
      return;
    }

    // Check if next line is empty (only whitespace)
    size_t check_pos = line_end + 1;
    next_line_was_empty = true;
    while (check_pos < text_len) {
      uint32_t ch = rope_char_at(current_buffer->rope, check_pos);
      if (ch == '\n')
        break;
      if (ch != ' ' && ch != '\t') {
        next_line_was_empty = false;
        break;
      }
      check_pos++;
    }

    // Move to end of line
    set_point(line_end);
  } else {
    // No prefix arg: join current line to PREVIOUS line
    size_t line_start = line_beginning_position(1);

    // Check if we're at first line
    if (line_start == 0) {
      return;
    }

    // Check if current line is empty (only whitespace)
    size_t line_end = line_end_position(1);
    next_line_was_empty = true;
    for (size_t check_pos = line_start; check_pos < line_end; check_pos++) {
      uint32_t ch = rope_char_at(current_buffer->rope, check_pos);
      if (ch != ' ' && ch != '\t') {
        next_line_was_empty = false;
        break;
      }
    }

    // Move to end of previous line (before the newline)
    set_point(line_start - 1);
  }

  size_t join_pos = current_buffer->pt;
  size_t text_len = rope_char_length(current_buffer->rope);

  // Delete the newline at join point
  if (join_pos < text_len &&
      rope_char_at(current_buffer->rope, join_pos) == '\n') {
    delete(join_pos, 1);
    text_len--;
  }

  // Delete whitespace at beginning of next line (what was after newline)
  while (join_pos < text_len) {
    uint32_t ch = rope_char_at(current_buffer->rope, join_pos);
    if (ch != ' ' && ch != '\t')
      break;
    delete(join_pos, 1);
    text_len--;
  }

  // Delete trailing whitespace from previous line (before join point)
  while (join_pos > 0) {
    uint32_t ch = rope_char_at(current_buffer->rope, join_pos - 1);
    if (ch != ' ' && ch != '\t')
      break;
    join_pos--;
    delete(join_pos, 1);
    text_len--;
    set_point(join_pos);
  }

  // Insert exactly one space at the join point (unless at buffer start or
  // special cases)
  bool need_space = true;

  // Don't add space if the line we joined was empty (only whitespace)
  if (next_line_was_empty) {
    need_space = false;
  } else if (current_buffer->pt == 0) {
    need_space = false;
  } else if (current_buffer->pt > 0) {
    uint32_t prev_ch =
        rope_char_at(current_buffer->rope, current_buffer->pt - 1);
    // Don't add space after opening parens/brackets
    if (prev_ch == '(' || prev_ch == '[' || prev_ch == '{') {
      need_space = false;
    }
  }

  // Check if next char is closing paren
  if (need_space && current_buffer->pt < text_len) {
    uint32_t next_ch = rope_char_at(current_buffer->rope, current_buffer->pt);
    if (next_ch == ')' || next_ch == ']' || next_ch == '}') {
      need_space = false;
    }
  }

  if (need_space) {
    insert(" ");
  }
}

/// REGION

bool transient_mark_mode_should_be_disabled = false;

/* A small per-buffer local mark ring.  The native Buffer only needs the
 * current mark for ordinary region operations; keep the history here so
 * C-u C-SPC can pop exactly the positions set by C-SPC without making every
 * buffer carry a large allocation. */
typedef struct LocalMarkHistory {
  Buffer *buffer;
  size_t positions[16];
  size_t count;
  struct LocalMarkHistory *next;
} LocalMarkHistory;

static LocalMarkHistory *local_mark_histories;

static LocalMarkHistory *local_mark_history(Buffer *buffer) {
  for (LocalMarkHistory *it = local_mark_histories; it; it = it->next)
    if (it->buffer == buffer)
      return it;
  LocalMarkHistory *history = calloc(1, sizeof(*history));
  if (!history)
    return NULL;
  history->buffer = buffer;
  history->next = local_mark_histories;
  local_mark_histories = history;
  return history;
}

static void local_mark_push(Buffer *buffer, size_t position) {
  LocalMarkHistory *history = local_mark_history(buffer);
  if (!history)
    return;
  if (history->count < 16)
    history->count++;
  memmove(history->positions + 1, history->positions,
          (history->count - 1) * sizeof(*history->positions));
  history->positions[0] = position;
}

void set_mark_command(bool explicit_prefix) {
  bool transient_mark_mode = lisp_get_bool("transient-mark-mode", false);

  if (explicit_prefix && current_buffer->region.mark >= 0) {
    LocalMarkHistory *history = local_mark_history(current_buffer);
    size_t old_point = current_buffer->pt;
    size_t destination = (history && history->count > 0)
                             ? history->positions[0]
                             : (size_t)current_buffer->region.mark;
    if (history && history->count > 0) {
      memmove(history->positions, history->positions + 1,
              (history->count - 1) * sizeof(*history->positions));
      history->count--;
    }
    current_buffer->region.mark = (ssize_t)old_point;
    set_point(destination);
    activate_mark();
    message("Mark popped");
    return;
  }

  if (current_buffer->region.mark >= 0)
    local_mark_push(current_buffer, (size_t)current_buffer->region.mark);
  current_buffer->region.mark = current_buffer->pt;
  message("Mark set");
  if (transient_mark_mode) {
    current_buffer->region.active = true;
  } else if (lisp_is_proc_named(last_command, "set-mark-command")) {
    activate_mark();
  }
}

void set_mark(size_t pos) {
  current_buffer->region.mark = pos;
  bool transient_mark_mode = lisp_get_bool("transient-mark-mode", false);
  if (transient_mark_mode)
    activate_mark();
}

void activate_mark() {
  bool transient_mark_mode = lisp_get_bool("transient-mark-mode", false);
  if (!transient_mark_mode) {
    transient_mark_mode_should_be_disabled = true;
    Lisp var = lisp_c_lookup("transient-mark-mode");
    lisp_variable_set_x(var, lisp_from_bool(true));
  }
  current_buffer->region.active = true;
  message("Mark activated");
}

void deactivate_mark() {
  if (transient_mark_mode_should_be_disabled) {
    Lisp var = lisp_c_lookup("transient-mark-mode");
    lisp_variable_set_x(var, lisp_from_bool(false));
    transient_mark_mode_should_be_disabled = false;
  }
  current_buffer->region.active = false;
}

void exchange_point_and_mark() {
  if (current_buffer->region.mark < 0) {
    message("No mark set in this buffer");
    return;
  }
  size_t temp = current_buffer->pt;
  set_point(current_buffer->region.mark);
  current_buffer->region.mark = temp;
}

// Get the bounds of the region (always returns min, max order)
void region_bounds(size_t *start, size_t *end) {
  if (current_buffer->region.mark >= 0 &&
      (size_t)current_buffer->region.mark < current_buffer->pt) {
    *start = current_buffer->region.mark;
    *end = current_buffer->pt;
  } else {
    *start = current_buffer->pt;
    *end = current_buffer->region.mark;
  }
}

void delete_region_range(size_t start, size_t end) {
  if (start > end) {
    size_t tmp = start;
    start = end;
    end = tmp;
  }
  if (start == end)
    return;

  size_t old_point = current_buffer->pt;
  size_t length = end - start;
  if (delete_impl(start, length) == DELETE_FAILED)
    return;

  /* Buffer positions in the public API behave like Emacs markers across a
   * deletion: positions before the deleted interval stay put, positions in
   * it collapse to START, and positions after it shift left. */
  if (old_point > end)
    set_point(old_point - length);
  else if (old_point > start)
    set_point(start);
  else
    set_point(old_point);
}

void delete_active_region() {
  if (current_buffer->region.mark < 0) {
    message("The mark is not set now, so there is no region");
    return;
  }

  size_t start, end;
  region_bounds(&start, &end);
  delete_region_range(start, end);
  current_buffer->region.active = false;
}

void copy_region_as_kill() {
  if (current_buffer->region.mark < 0) {
    message("The mark is not set now, so there is no region");
    return;
  }

  size_t start, end;
  region_bounds(&start, &end);

  if (start == end) {
    current_buffer->region.active = false;
    return;
  }

  char *text = NULL;
  size_t chars = 0, span_count = 0;
  TextPropSpan *spans = NULL;
  if (!build_kill_payload(start, end, false, &text, &chars, &spans,
                          &span_count))
    return;
  internal_kill_install(text, chars, spans, span_count);
  deactivate_mark();
}

// Kills [start, end) into the kill ring, then removes it from the buffer.
// Returns false if the removal was refused (read-only), so the caller can
// abort without having moved point.
static bool rkill_impl(size_t start, size_t end, bool prepend) {
  if (start >= end)
    return true;

  char *text = NULL;
  size_t chars = 0, span_count = 0;
  TextPropSpan *spans = NULL;
  if (!build_kill_payload(start, end, prepend, &text, &chars, &spans,
                          &span_count))
    return true;

  size_t length = end - start;
  bool removed = delete_impl(start, length) != DELETE_FAILED;
  if (removed)
    internal_kill_install(text, chars, spans, span_count);
  else {
    free(text);
    textprop_free_spans(spans, span_count);
  }
  return removed;
}

// Aborts the enclosing command when the kill could not remove its text.
#define rkill(start, end, prepend)                                             \
  do {                                                                         \
    if (!rkill_impl((start), (end), (prepend)))                                \
      return;                                                                  \
  } while (0)

void kill_line() {
  size_t text_len = rope_char_length(current_buffer->rope);

  int arg = get_prefix_arg();
  if (arg == 0) {
    // Kill backwards from point to beginning of line
    size_t line_start = line_beginning_position(1);
    size_t start = line_start;
    size_t end = current_buffer->pt;

    if (start < end) {
      rkill(start, end, true); // Prepend to kill ring
      set_point(start);
    }
    return;
  }

  if (arg == 1) {
    // No prefix arg: default behavior
    size_t line_end = line_end_position(1);
    size_t start = current_buffer->pt;
    size_t end;

    // Check if we're at end of buffer
    if (current_buffer->pt >= text_len) {
      return;
    }

    // Check if rest of line is empty (only whitespace or already at end)
    bool rest_is_empty = (current_buffer->pt == line_end);
    if (!rest_is_empty) {
      rest_is_empty = true;
      for (size_t i = current_buffer->pt; i < line_end; i++) {
        uint32_t ch = rope_char_at(current_buffer->rope, i);
        if (ch != ' ' && ch != '\t') {
          rest_is_empty = false;
          break;
        }
      }
    }

    bool kill_whole_line = lisp_get_bool("kill-whole-line", false);

    // Special case: kill_whole_line and at beginning of line
    if (kill_whole_line && current_buffer->pt == line_beginning_position(1)) {
      end = line_end;
      if (end < text_len && rope_char_at(current_buffer->rope, end) == '\n') {
        end++;
      }
    }
    // If rest of line is empty/whitespace, kill through newline
    else if (rest_is_empty) {
      end = line_end;
      if (end < text_len && rope_char_at(current_buffer->rope, end) == '\n') {
        end++;
      }
    }
    // Otherwise just kill to end of line (not including newline)
    else {
      end = line_end;
    }

    if (start < end) {
      rkill(start, end, false);
    }
    return;
  }

  if (arg > 1) {
    // Positive arg > 1: kill arg lines forward (always including newlines)
    // This is equivalent to forward-line arg times
    size_t start = current_buffer->pt;
    size_t pos = start;

    for (int i = 0; i < arg; i++) {
      // Move to end of current line
      while (pos < text_len &&
             rope_char_at(current_buffer->rope, pos) != '\n') {
        pos++;
      }

      // Include the newline
      if (pos < text_len && rope_char_at(current_buffer->rope, pos) == '\n') {
        pos++;
      }

      // If we're at end of buffer, stop
      if (pos >= text_len) {
        break;
      }
    }

    if (start < pos) {
      rkill(start, pos, false); // Append to kill ring
    }
    return;
  }

  // arg < 0: Kill backwards arg lines
  // Move backwards |arg| lines
  size_t end = current_buffer->pt;
  size_t pos = end;

  for (int i = 0; i < -arg; i++) {
    // Move to beginning of current line
    while (pos > 0 && rope_char_at(current_buffer->rope, pos - 1) != '\n') {
      pos--;
    }

    // Move to previous line (past the newline)
    if (pos > 0) {
      pos--;
    }
  }

  // Now pos is at the beginning of the line we want to start killing from
  // We need to move back to the beginning of that line
  while (pos > 0 && rope_char_at(current_buffer->rope, pos - 1) != '\n') {
    pos--;
  }

  if (pos < end) {
    rkill(pos, end, true); // Prepend to kill ring
    set_point(pos);
  }
}

void kill_region_range(size_t start, size_t end) {
  if (start > end) {
    size_t tmp = start;
    start = end;
    end = tmp;
  }
  if (start == end)
    return;

  size_t old_point = current_buffer->pt;
  size_t length = end - start;
  if (!rkill_impl(start, end, false))
    return;

  if (old_point > end)
    set_point(old_point - length);
  else if (old_point > start)
    set_point(start);
  else
    set_point(old_point);

  deactivate_mark();
}

void kill_active_region() {
  if (current_buffer->region.mark < 0) {
    message("The mark is not set now, so there is no region");
    return;
  }

  size_t start, end;
  region_bounds(&start, &end);
  kill_region_range(start, end);
}

void yank() {
  const char *clipboard_text =
      internal_kill.text ? internal_kill.text : getClipboardString();
  if (!clipboard_text || !*clipboard_text) {
    message("Kill ring is empty");
    return;
  }
  size_t len = strlen(clipboard_text);
  if (!len)
    return;

  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();
  int yank_count = (!raw_prefix_arg && arg != 0) ? abs(arg) : 1;
  if (yank_count <= 0)
    yank_count = 1;

  if ((size_t)yank_count > SIZE_MAX / len) {
    message("Yank is too large");
    return;
  }

  size_t payload_bytes = len * (size_t)yank_count;
  const char *payload = clipboard_text;
  char *owned_payload = NULL;
  if (yank_count > 1) {
    owned_payload = malloc(payload_bytes);
    if (!owned_payload)
      return;
    for (int i = 0; i < yank_count; i++)
      memcpy(owned_payload + (size_t)i * len, clipboard_text, len);
    payload = owned_payload;
  }

  size_t insert_pos = current_buffer->pt;
  undo_record_position(current_buffer, insert_pos);
  current_buffer->region.mark = (ssize_t)insert_pos;

  size_t inserted_chars = 0;
  bool changed =
      buffer_edit_insert(current_buffer, insert_pos, payload, payload_bytes,
                         USER_EDIT_FLAGS, &inserted_chars);
  free(owned_payload);
  if (!changed || !inserted_chars)
    return;

  // The canonical insertion path moves existing spans, but a yank also
  // needs to clone the saved spans carried by the kill entry itself.
  if (internal_kill.text && internal_kill.spans && internal_kill.char_count) {
    for (int i = 0; i < yank_count; i++)
      textprop_apply_spans(current_buffer,
                           insert_pos + (size_t)i * internal_kill.char_count,
                           internal_kill.spans, internal_kill.span_count);
  }

  set_point(insert_pos + inserted_chars);
  if (raw_prefix_arg)
    exchange_point_and_mark();
  update_goal_column();
}

void duplicate_line() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;
  int count = abs(arg);

  // Find start and end of current line
  size_t line_start = line_beginning_position(1);
  size_t line_end = line_end_position(1);
  size_t line_len = line_end - line_start;

  // Remember original column
  size_t original_col = current_buffer->pt - line_start;
  if (original_col > line_len)
    original_col = line_len;

  // Extract the line text
  char *line_text = malloc(line_len * 4 + 1);
  if (!line_text)
    return;
  size_t copied = rope_copy_chars(current_buffer->rope, line_start, line_len,
                                  line_text, line_len * 4);
  line_text[copied] = '\0';

  // Move point to line_end and insert "\n" + line_text, count times.
  // `insert' itself deliberately ignores prefix arguments.
  set_point(line_end);
  for (int i = 0; i < count; i++) {
    insert("\n");
    insert(line_text);
  }

  free(line_text);

  // Where to move point based on duplicate-line-final-position
  int final_pos = lisp_get_int("duplicate-line-final-position", 0);

  size_t text_len = rope_char_length(current_buffer->rope);

  if (final_pos == 0) {
    // Back to original line, same column
    set_point(line_start + original_col);
  } else if (final_pos > 0) {
    // First duplicated line: original line_end + 1 + original_col
    size_t first_dup_start = line_end + 1;
    size_t target = first_dup_start + original_col;
    if (target > text_len)
      target = text_len;
    set_point(target);
  } else {
    // Last duplicated line
    size_t chunk_len = 1 + line_len;
    size_t last_dup_start = line_end + 1 + (count - 1) * chunk_len;
    size_t target = last_dup_start + original_col;
    if (target > text_len)
      target = text_len;
    set_point(target);
  }
}

void duplicate_region() {
  if (!current_buffer->region.active || current_buffer->region.mark < 0) {
    message("No region active");
    return;
  }

  int arg = get_prefix_arg();
  if (arg == 0)
    return;
  int count = abs(arg);

  size_t region_start = (size_t)current_buffer->region.mark;
  size_t region_end = current_buffer->pt;
  if (region_start > region_end) {
    size_t tmp = region_start;
    region_start = region_end;
    region_end = tmp;
  }

  size_t region_len = region_end - region_start;
  if (region_len == 0)
    return;

  // Extract region text
  char *region_text = malloc(region_len * 4 + 1);
  if (!region_text)
    return;
  size_t copied = rope_copy_chars(current_buffer->rope, region_start,
                                  region_len, region_text, region_len * 4);
  region_text[copied] = '\0';

  // Insert count copies right after region_end.  `insert' does not consume
  // or interpret the caller's prefix argument.
  set_point(region_end);
  for (int i = 0; i < count; i++)
    insert(region_text);

  free(region_text);

  // After insertion, the duplicated text occupies:
  // first copy:  [region_end,              region_end + region_len)
  // last copy:   [region_end + (count-1)*region_len, region_end +
  // count*region_len)
  size_t first_copy_start = region_end;
  size_t last_copy_end = region_end + count * region_len;

  int final_pos = lisp_get_int("duplicate-region-final-position", 0);

  if (final_pos == 0) {
    // Leave point at original region end, mark at original region start
    current_buffer->region.mark = (ssize_t)region_start;
    set_point(region_end);
  } else if (final_pos > 0) {
    // Move to start of first copy — set mark there, point at end of first copy
    // (like yank: mark at beginning, point at end)
    current_buffer->region.mark = (ssize_t)first_copy_start;
    set_point(first_copy_start + region_len);
  } else {
    // final_pos == -1: move to last copy
    // mark at start of last copy, point at end of last copy
    size_t last_copy_start = region_end + (count - 1) * region_len;
    current_buffer->region.mark = (ssize_t)last_copy_start;
    set_point(last_copy_end);
  }
}

void duplicate_dwim() {
  if (current_buffer->region.active && current_buffer->region.mark >= 0) {
    duplicate_region();
  } else {
    duplicate_line();
  }
}

/// WORD

bool isWordChar(uint32_t c) {
  if (c >= 128)
    return false;
  return isalnum((unsigned char)c);
}

size_t end_of_word(Buffer *buffer, size_t pos) {
  size_t text_len = rope_char_length(buffer->rope);
  if (pos >= text_len)
    return text_len;

  /* `forward-word' first crosses non-word syntax and then exactly one word.
   * Use a sequential rope iterator so the scan stays O(distance) even when
   * the rope is highly fragmented.  The boundary is captured *before* a
   * consumed delimiter; the old implementation accidentally returned eob
   * for a final word followed by punctuation. */
  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, pos);
  uint32_t ch = 0;
  bool found_word = false;

  while (rope_iter_next_char(&iter, &ch)) {
    if (isWordChar(ch)) {
      found_word = true;
      break;
    }
  }

  if (!found_word) {
    rope_iter_destroy(&iter);
    return text_len;
  }

  while (rope_iter_next_char(&iter, &ch)) {
    if (!isWordChar(ch)) {
      size_t boundary = iter.char_pos - 1;
      rope_iter_destroy(&iter);
      return boundary;
    }
  }

  rope_iter_destroy(&iter);
  return text_len;
}

size_t beginning_of_word(Buffer *buffer, size_t pos) {
  size_t text_len = rope_char_length(buffer->rope);
  if (pos > text_len)
    pos = text_len;
  if (pos == 0)
    return 0;

  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, pos);
  uint32_t ch = 0;
  bool found_word = false;
  size_t boundary = 0;

  /* Skip delimiters immediately before point, then walk the preceding word. */
  while (rope_iter_prev_char(&iter, &ch)) {
    if (isWordChar(ch)) {
      found_word = true;
      boundary = iter.char_pos;
      break;
    }
  }

  if (!found_word) {
    rope_iter_destroy(&iter);
    return 0;
  }

  while (rope_iter_prev_char(&iter, &ch)) {
    if (!isWordChar(ch)) {
      boundary = iter.char_pos + 1;
      rope_iter_destroy(&iter);
      return boundary;
    }
    boundary = iter.char_pos;
  }

  rope_iter_destroy(&iter);
  return boundary;
}

void forward_word() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  while (count-- > 0) {
    if (direction > 0) {
      set_point(end_of_word(current_buffer, current_buffer->pt));
    } else {
      set_point(beginning_of_word(current_buffer, current_buffer->pt));
    }
  }
}

void backward_word() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  forward_word();
}

void kill_word() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t start = current_buffer->pt;
  size_t end = start;

  for (int i = 0; i < count; i++) {
    if (direction > 0) {
      end = end_of_word(current_buffer, end);
    } else {
      end = beginning_of_word(current_buffer, end);
    }
  }

  if (start == end)
    return;

  if (start < end) {
    rkill(start, end, false);
  } else {
    rkill(end, start, true);
    set_point(end);
  }
}

void backward_kill_word() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  kill_word();
}

void capitalize_word() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t original_point = current_buffer->pt;
  buffer_edit_transaction_begin(current_buffer);

  for (int i = 0; i < count; i++) {
    size_t start_pos = current_buffer->pt;
    size_t word_end;

    if (direction > 0) {
      // Moving forward: capitalize from point to end of word
      word_end = end_of_word(current_buffer, start_pos);
    } else {
      // Moving backward: find previous word
      if (start_pos == 0)
        break;
      size_t word_start = beginning_of_word(current_buffer, start_pos);
      if (word_start == start_pos && start_pos > 0) {
        word_start = beginning_of_word(current_buffer, start_pos - 1);
      }
      start_pos = word_start;
      word_end = end_of_word(current_buffer, word_start);
    }

    if (start_pos >= word_end)
      continue;

    // Extract the text we're going to capitalize
    size_t word_len = word_end - start_pos;
    char *text = malloc(word_len * 4 + 1);
    if (!text)
      continue;

    size_t bytes = rope_copy_chars(current_buffer->rope, start_pos, word_len,
                                   text, word_len * 4);
    text[bytes] = '\0';

    // Capitalize: first letter upper, rest lower
    bool found_first = false;
    size_t text_pos = 0;

    while (text_pos < bytes) {
      uint32_t codepoint;
      size_t char_len;

      // Decode UTF-8
      unsigned char first = (unsigned char)text[text_pos];
      if (first < 0x80) {
        codepoint = first;
        char_len = 1;
      } else if ((first & 0xE0) == 0xC0) {
        codepoint = ((first & 0x1F) << 6) | (text[text_pos + 1] & 0x3F);
        char_len = 2;
      } else if ((first & 0xF0) == 0xE0) {
        codepoint = ((first & 0x0F) << 12) |
                    ((text[text_pos + 1] & 0x3F) << 6) |
                    (text[text_pos + 2] & 0x3F);
        char_len = 3;
      } else if ((first & 0xF8) == 0xF0) {
        codepoint =
            ((first & 0x07) << 18) | ((text[text_pos + 1] & 0x3F) << 12) |
            ((text[text_pos + 2] & 0x3F) << 6) | (text[text_pos + 3] & 0x3F);
        char_len = 4;
      } else {
        text_pos++;
        continue;
      }

      if (codepoint < 128 && isalpha(codepoint)) {
        if (!found_first) {
          text[text_pos] = toupper(codepoint);
          found_first = true;
        } else {
          text[text_pos] = tolower(codepoint);
        }
      }

      text_pos += char_len;
    }

    // Replace through the canonical mutation path.  Case conversion must
    // preserve syntax/fontification properties attached to the word.
    size_t inserted_chars = 0;
    bool changed = buffer_edit_replace(
        current_buffer, start_pos, word_len, text, bytes,
        BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY |
            BUFFER_EDIT_VISUAL_EVENT | BUFFER_EDIT_PRESERVE_PROPERTIES,
        NULL, &inserted_chars);
    free(text);
    if (!changed) {
      buffer_edit_transaction_end(current_buffer);
      return;
    }
    word_end = start_pos + inserted_chars;

    // Move point appropriately
    if (direction > 0) {
      set_point(word_end);
    } else {
      // For backward, move to the beginning of the word we just processed
      // so the next iteration will find the previous word
      set_point(start_pos);
    }
  }

  // When going backward, return to original point at the end
  if (direction < 0) {
    set_point(original_point);
  }
  buffer_edit_transaction_end(current_buffer);
}

// Shared implementation for upcase-word / downcase-word.  The two commands are
// identical apart from the direction of the ASCII case mapping, so they live in
// one function to keep the point/word-motion logic in a single place.
static void case_word(bool up) {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t original_point = current_buffer->pt;
  buffer_edit_transaction_begin(current_buffer);

  for (int i = 0; i < count; i++) {
    size_t start_pos = current_buffer->pt;
    size_t word_end;

    if (direction > 0) {
      // Moving forward: re-case from point to end of word
      word_end = end_of_word(current_buffer, start_pos);
    } else {
      // Moving backward: find previous word
      if (start_pos == 0)
        break;
      size_t word_start = beginning_of_word(current_buffer, start_pos);
      if (word_start == start_pos && start_pos > 0) {
        word_start = beginning_of_word(current_buffer, start_pos - 1);
      }
      start_pos = word_start;
      word_end = end_of_word(current_buffer, word_start);
    }

    if (start_pos >= word_end)
      continue;

    // Extract the text we're going to re-case
    size_t word_len = word_end - start_pos;
    char *text = malloc(word_len * 4 + 1);
    if (!text)
      continue;

    size_t bytes = rope_copy_chars(current_buffer->rope, start_pos, word_len,
                                   text, word_len * 4);
    text[bytes] = '\0';

    // Convert case (ASCII only for now)
    for (size_t j = 0; j < bytes; j++) {
      unsigned char c = (unsigned char)text[j];
      if (up) {
        if (c >= 'a' && c <= 'z')
          text[j] = toupper(c);
      } else {
        if (c >= 'A' && c <= 'Z')
          text[j] = tolower(c);
      }
    }

    // Replace through the canonical mutation path.  Case conversion must
    // preserve syntax/fontification properties attached to the word.
    size_t inserted_chars = 0;
    bool changed = buffer_edit_replace(
        current_buffer, start_pos, word_len, text, bytes,
        BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY |
            BUFFER_EDIT_VISUAL_EVENT | BUFFER_EDIT_PRESERVE_PROPERTIES,
        NULL, &inserted_chars);
    free(text);
    if (!changed) {
      buffer_edit_transaction_end(current_buffer);
      return;
    }
    word_end = start_pos + inserted_chars;

    // Move point appropriately
    if (direction > 0) {
      set_point(word_end);
    } else {
      // For backward, move to the beginning of the word we just processed
      // so the next iteration will find the previous word
      set_point(start_pos);
    }
  }

  // When going backward, return to original point at the end
  if (direction < 0) {
    set_point(original_point);
  }
  buffer_edit_transaction_end(current_buffer);
}

void downcase_word() { case_word(false); }
void upcase_word() { case_word(true); }

/// PARAGRAPHS

void forward_paragraph() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  size_t text_len = rope_char_length(current_buffer->rope);
  int count = abs(arg);

  if (arg > 0) {
    for (int i = 0; i < count; i++) {
      if (current_buffer->pt >= text_len)
        break;

      size_t pos = current_buffer->pt;
      bool found_text = false;

      while (pos < text_len) {
        if (rope_char_at(current_buffer->rope, pos) == '\n') {
          size_t next_line_start = pos + 1;
          if (next_line_start < text_len &&
              rope_char_at(current_buffer->rope, next_line_start) == '\n') {
            if (found_text) {
              set_point(next_line_start);
              break;
            }
          } else if (next_line_start < text_len) {
            found_text = true;
          }
        }
        pos++;
      }

      if (pos >= text_len) {
        set_point(text_len);
        break;
      }
    }
  } else {
    for (int i = 0; i < count; i++) {
      if (current_buffer->pt == 0)
        break;

      size_t pos = current_buffer->pt - 1;
      bool found_text = false;

      while (pos > 0) {
        if (rope_char_at(current_buffer->rope, pos) == '\n' &&
            rope_char_at(current_buffer->rope, pos - 1) == '\n') {
          if (found_text) {
            set_point(pos);
            break;
          }
        } else if (rope_char_at(current_buffer->rope, pos) != '\n') {
          found_text = true;
        }
        pos--;
      }

      if (pos == 0) {
        set_point(0);
        break;
      }
    }
  }
}

void backward_paragraph() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  forward_paragraph();
}

/// Pages

static size_t line_start_at(Buffer *buffer, size_t pos) {
  return line_at_char(buffer, pos);
}

static size_t next_line_start(Buffer *buffer, size_t pos) {
  return next_line_at_char(buffer, pos);
}

static bool is_page_boundary(Buffer *buffer, size_t pos) {
  size_t text_len = rope_char_length(buffer->rope);
  if (pos >= text_len)
    return false;
  // Must be at start of a line
  if (pos > 0 && rope_char_at(buffer->rope, pos - 1) != '\n')
    return false;
  // Check first char is form feed \014 = 0x0C = 12
  uint32_t ch = rope_char_at(buffer->rope, pos);
  return ch == 0x0C;
}

void forward_page() {
  int arg = get_prefix_arg();
  if (arg == 0)
    arg = 1;
  int direction = arg > 0 ? 1 : -1;
  int count = abs(arg);

  size_t text_len = rope_char_length(current_buffer->rope);
  size_t pos = current_buffer->pt;

  for (int i = 0; i < count; i++) {
    if (direction > 0) {
      pos = next_line_start(current_buffer, line_start_at(current_buffer, pos));
      while (pos < text_len && !is_page_boundary(current_buffer, pos)) {
        pos = next_line_start(current_buffer, pos);
      }
      // Land right after the ^L character, not after the whole line
      if (pos < text_len && is_page_boundary(current_buffer, pos)) {
        pos = pos + 1;
      }
    } else {
      size_t cur_line = line_start_at(current_buffer, pos);
      if (cur_line == 0) {
        pos = 0;
        continue;
      }
      pos = line_start_at(current_buffer, cur_line - 1);
      while (pos > 0 && !is_page_boundary(current_buffer, pos)) {
        pos = line_start_at(current_buffer, pos - 1);
      }
      // Land right after the ^L character
      if (is_page_boundary(current_buffer, pos)) {
        pos = pos + 1;
      }
    }
  }

  set_point(pos);
  update_goal_column();
  reset_cursor_blink(current_buffer);
}

void backward_page() {
  int arg = get_prefix_arg();
  if (arg == 0)
    arg = 1;
  set_prefix_arg(-arg);
  forward_page();
}

void mark_page() {
  int arg = get_prefix_arg();
  if (arg == 0)
    arg = 1;
  size_t text_len = rope_char_length(current_buffer->rope);

  if (arg != 1) {
    set_prefix_arg(arg > 0 ? arg - 1 : arg);
    forward_page();
  }

  size_t pos = current_buffer->pt;

  // Find opening boundary: walk backward to nearest ^L or BOB
  size_t page_start = line_start_at(current_buffer, pos);
  if (!is_page_boundary(current_buffer, page_start)) {
    while (page_start > 0) {
      page_start = line_start_at(current_buffer, page_start - 1);
      if (is_page_boundary(current_buffer, page_start))
        break;
    }
  }

  // point goes right after the ^L character (or BOB)
  size_t point_pos = is_page_boundary(current_buffer, page_start)
                         ? page_start + 1
                         : page_start;

  // Special case: point_pos is at EOB — we're on an empty last page.
  // Mark the previous page instead.
  if (point_pos >= text_len && is_page_boundary(current_buffer, page_start) &&
      page_start > 0) {
    // Find the previous boundary
    size_t prev = line_start_at(current_buffer, page_start - 1);
    while (prev > 0 && !is_page_boundary(current_buffer, prev)) {
      prev = line_start_at(current_buffer, prev - 1);
    }

    size_t prev_point_pos =
        is_page_boundary(current_buffer, prev) ? prev + 1 : prev;

    // Closing boundary is the current ^L, include it
    size_t prev_page_end = page_start + 1;

    set_point(prev_point_pos);
    current_buffer->region.mark = (ssize_t)prev_page_end;
    current_buffer->region.active = true;
    update_goal_column();
    reset_cursor_blink(current_buffer);
    return;
  }

  // Find closing boundary: walk forward from start of line after point_pos
  size_t page_end = next_line_start(current_buffer, point_pos);
  while (page_end < text_len && !is_page_boundary(current_buffer, page_end)) {
    page_end = next_line_start(current_buffer, page_end);
  }

  // Include up to and including the ^L character of closing boundary
  if (page_end < text_len && is_page_boundary(current_buffer, page_end)) {
    page_end = page_end + 1;
  }

  set_point(point_pos);
  current_buffer->region.mark = (ssize_t)page_end;
  current_buffer->region.active = true;

  update_goal_column();
  reset_cursor_blink(current_buffer);
}

void count_lines_page() {
  size_t text_len = rope_char_length(current_buffer->rope);
  size_t pos = current_buffer->pt;

  // Find opening boundary: walk backward to nearest ^L or BOB
  size_t page_start = line_at_char(current_buffer, pos);
  if (!is_page_boundary(current_buffer, page_start)) {
    while (page_start > 0) {
      page_start = line_at_char(current_buffer, page_start - 1);
      if (is_page_boundary(current_buffer, page_start))
        break;
    }
  }

  // Content starts after the ^L line (or BOB)
  size_t content_start = is_page_boundary(current_buffer, page_start)
                             ? next_line_at_char(current_buffer, page_start)
                             : page_start;

  // Find closing boundary: walk forward to next ^L or EOB
  size_t page_end = content_start;
  while (page_end < text_len && !is_page_boundary(current_buffer, page_end)) {
    page_end = next_line_at_char(current_buffer, page_end);
  }

  // O(log n) via newline cache binary searches
  int lines_before = (int)count_lines(current_buffer, content_start, pos);
  int lines_after = (int)count_lines(current_buffer, pos, page_end);

  // If page_end is EOB and last char is not a newline, count the final line
  if (page_end >= text_len && text_len > 0) {
    uint32_t last_ch = rope_char_at(current_buffer->rope, text_len - 1);
    if (last_ch != '\n')
      lines_after++;
  }

  int total_lines = lines_before + lines_after;

  bool has_page =
      is_page_boundary(current_buffer, page_start) ||
      (page_end < text_len && is_page_boundary(current_buffer, page_end));

  if (has_page) {
    message("Page has %d lines (%d + %d)", total_lines, lines_before,
            lines_after);
  } else {
    message("Buffer has %d lines (%d + %d)", total_lines, lines_before,
            lines_after);
  }
}

/// TRANSPOSE

static bool replace_swapped_ranges(size_t first_start, size_t first_end,
                                   size_t second_start, size_t second_end) {
  if (first_start >= first_end || second_start >= second_end ||
      first_end > second_start)
    return false;

  BufferFragment first, middle, second, replacement;
  buffer_fragment_init(&first);
  buffer_fragment_init(&middle);
  buffer_fragment_init(&second);
  buffer_fragment_init(&replacement);

  bool ok = buffer_fragment_capture(current_buffer, first_start,
                                    first_end - first_start, &first) &&
            buffer_fragment_capture(current_buffer, first_end,
                                    second_start - first_end, &middle) &&
            buffer_fragment_capture(current_buffer, second_start,
                                    second_end - second_start, &second) &&
            buffer_fragment_append(&replacement, &second) &&
            buffer_fragment_append(&replacement, &middle) &&
            buffer_fragment_append(&replacement, &first);
  if (ok) {
    undo_record_position(current_buffer, current_buffer->pt);
    ok = buffer_edit_replace_fragment(current_buffer, first_start,
                                      second_end - first_start, &replacement,
                                      USER_EDIT_FLAGS);
  }

  buffer_fragment_free(&replacement);
  buffer_fragment_free(&second);
  buffer_fragment_free(&middle);
  buffer_fragment_free(&first);
  return ok;
}

void transpose_chars() {
  int arg = get_prefix_arg();
  size_t text_len = rope_char_length(current_buffer->rope);
  if (!text_len)
    return;

  if (current_buffer->pt < text_len) {
    uint32_t ch = rope_char_at(current_buffer->rope, current_buffer->pt);
    if (ch == '\n' && current_buffer->pt > 0)
      set_point(current_buffer->pt - 1);
  } else if (current_buffer->pt == text_len && current_buffer->pt > 0) {
    set_point(current_buffer->pt - 1);
  }

  if (arg == 0) {
    if (current_buffer->region.mark < 0) {
      message("No mark set in this buffer");
      return;
    }
    size_t pos1 = current_buffer->pt;
    size_t pos2 = (size_t)current_buffer->region.mark;
    if (pos1 >= text_len || pos2 >= text_len || pos1 == pos2) {
      message("Don't have two things to transpose");
      return;
    }

    size_t lo = pos1 < pos2 ? pos1 : pos2;
    size_t hi = pos1 < pos2 ? pos2 : pos1;
    ssize_t saved_mark = current_buffer->region.mark;
    if (!replace_swapped_ranges(lo, lo + 1, hi, hi + 1))
      return;
    /* The old implementation left mark numerically stable.  The canonical
     * replacement sees it inside the replaced interval and collapses it,
     * so restore the command-level mark semantics explicitly. */
    current_buffer->region.mark = saved_mark;
    exchange_point_and_mark();
    backward_char();
    return;
  }

  size_t pos = current_buffer->pt;
  if (!pos) {
    message("Beginning of buffer");
    return;
  }

  BufferFragment moved;
  buffer_fragment_init(&moved);
  if (!buffer_fragment_capture(current_buffer, pos - 1, 1, &moved))
    return;

  buffer_edit_transaction_begin(current_buffer);
  undo_record_position(current_buffer, pos);
  if (!buffer_edit_delete(current_buffer, pos - 1, 1, USER_EDIT_FLAGS)) {
    buffer_edit_transaction_end(current_buffer);
    buffer_fragment_free(&moved);
    return;
  }
  set_point(pos - 1);

  size_t target = current_buffer->pt;
  size_t remaining = rope_char_length(current_buffer->rope);
  if (arg > 0) {
    for (int i = 0; i < arg && target < remaining; i++)
      target++;
  } else {
    for (int i = 0; i < -arg && target > 0; i++)
      target--;
  }
  set_point(target);

  if (buffer_edit_insert_fragment(current_buffer, target, &moved,
                                  USER_EDIT_FLAGS))
    set_point(target + moved.chars);
  buffer_edit_transaction_end(current_buffer);
  buffer_fragment_free(&moved);
}

void transpose_words() {
  int arg = get_prefix_arg();
  size_t text_len = rope_char_length(current_buffer->rope);
  if (!text_len)
    return;

  if (arg == 0) {
    if (current_buffer->region.mark < 0) {
      message("No mark set in this buffer");
      return;
    }

    size_t word1_start = beginning_of_word(current_buffer, current_buffer->pt);
    size_t word1_end = end_of_word(current_buffer, current_buffer->pt);
    size_t saved_pt = current_buffer->pt;
    set_point((size_t)current_buffer->region.mark);
    size_t word2_start = beginning_of_word(current_buffer, current_buffer->pt);
    size_t word2_end = end_of_word(current_buffer, current_buffer->pt);
    set_point(saved_pt);

    if (word1_start == word1_end || word2_start == word2_end) {
      message("Don't have two things to transpose");
      return;
    }
    if ((word1_start <= word2_start && word1_end > word2_start) ||
        (word2_start <= word1_start && word2_end > word1_start)) {
      message("Don't have two things to transpose");
      return;
    }
    if (word1_start > word2_start) {
      size_t tmp = word1_start;
      word1_start = word2_start;
      word2_start = tmp;
      tmp = word1_end;
      word1_end = word2_end;
      word2_end = tmp;
    }

    ssize_t saved_mark = current_buffer->region.mark;
    if (!replace_swapped_ranges(word1_start, word1_end, word2_start, word2_end))
      return;
    current_buffer->region.mark = saved_mark;
    exchange_point_and_mark();
    return;
  }

  if (arg > 0) {
    size_t word1_end = current_buffer->pt;
    size_t word1_start = beginning_of_word(current_buffer, word1_end);
    if (word1_start == word1_end) {
      if (!word1_start) {
        message("Don't have two things to transpose");
        return;
      }
      word1_end = word1_start;
      word1_start = beginning_of_word(current_buffer, word1_start - 1);
    }
    word1_end = end_of_word(current_buffer, word1_start);
    if (word1_start == word1_end) {
      message("Don't have two things to transpose");
      return;
    }

    size_t word2_start = word1_end;
    while (word2_start < text_len &&
           !isWordChar(rope_char_at(current_buffer->rope, word2_start)))
      word2_start++;
    if (word2_start >= text_len) {
      message("Don't have two things to transpose");
      return;
    }
    for (int i = 1; i < arg; i++) {
      size_t next_end = end_of_word(current_buffer, word2_start);
      if (next_end == word2_start)
        break;
      word2_start = next_end;
      while (word2_start < text_len &&
             !isWordChar(rope_char_at(current_buffer->rope, word2_start)))
        word2_start++;
      if (word2_start >= text_len)
        break;
    }
    size_t word2_end = end_of_word(current_buffer, word2_start);
    if (word2_start == word2_end) {
      message("Don't have two things to transpose");
      return;
    }

    if (replace_swapped_ranges(word1_start, word1_end, word2_start, word2_end))
      set_point(word2_end);
    return;
  }

  /* Negative arguments drag the word ending at point backward.  Preserve
   * both the word and its separator as fragments, so text properties move
   * with the text instead of being discarded. */
  size_t word_end = current_buffer->pt;
  size_t word_start = beginning_of_word(current_buffer, word_end);
  if (word_start == word_end) {
    if (!word_start) {
      message("Don't have two things to transpose");
      return;
    }
    word_end = word_start;
    word_start = beginning_of_word(current_buffer, word_start - 1);
  }
  word_end = end_of_word(current_buffer, word_start);
  if (word_start == word_end) {
    message("Don't have two things to transpose");
    return;
  }

  size_t delete_start = word_start;
  while (delete_start > 0 &&
         !isWordChar(rope_char_at(current_buffer->rope, delete_start - 1)))
    delete_start--;

  BufferFragment word, separator, payload;
  buffer_fragment_init(&word);
  buffer_fragment_init(&separator);
  buffer_fragment_init(&payload);
  bool captured =
      buffer_fragment_capture(current_buffer, word_start, word_end - word_start,
                              &word) &&
      buffer_fragment_capture(current_buffer, delete_start,
                              word_start - delete_start, &separator) &&
      buffer_fragment_append(&payload, &word) &&
      buffer_fragment_append(&payload, &separator);
  bool transaction_started = false;
  if (!captured)
    goto transpose_words_negative_done;

  buffer_edit_transaction_begin(current_buffer);
  transaction_started = true;
  undo_record_position(current_buffer, current_buffer->pt);
  if (!buffer_edit_delete(current_buffer, delete_start, word_end - delete_start,
                          USER_EDIT_FLAGS))
    goto transpose_words_negative_done;
  set_point(delete_start);

  for (int i = 0; i < -arg; i++) {
    if (!current_buffer->pt)
      break;
    size_t prev_start =
        beginning_of_word(current_buffer, current_buffer->pt - 1);
    if (prev_start == current_buffer->pt)
      break;
    set_point(prev_start);
  }

  {
    size_t target = current_buffer->pt;
    if (buffer_edit_insert_fragment(current_buffer, target, &payload,
                                    USER_EDIT_FLAGS))
      set_point(target + word.chars);
  }

transpose_words_negative_done:
  if (transaction_started)
    buffer_edit_transaction_end(current_buffer);
  buffer_fragment_free(&payload);
  buffer_fragment_free(&separator);
  buffer_fragment_free(&word);
}

void transpose_lines() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  int direction = arg > 0 ? 1 : -1;
  unsigned int count = (unsigned int)(arg > 0 ? arg : -arg);

  for (unsigned int i = 0; i < count; i++) {
    size_t current_line = line_index_at_pos(current_buffer, current_buffer->pt);
    size_t line_count = buffer_line_count(current_buffer);
    size_t first_line;
    size_t second_line;

    if (direction > 0) {
      if (current_line + 1 >= line_count)
        break;
      first_line = current_line;
      second_line = current_line + 1;
    } else {
      if (current_line == 0)
        break;
      first_line = current_line - 1;
      second_line = current_line;
    }

    size_t first_start = line_start_for_line(current_buffer, first_line);
    size_t second_start = line_start_for_line(current_buffer, second_line);
    size_t second_end =
        second_line + 1 < line_count
            ? line_start_for_line(current_buffer, second_line + 1)
            : rope_char_length(current_buffer->rope);
    size_t point_offset = direction > 0 ? current_buffer->pt - first_start
                                        : current_buffer->pt - second_start;

    if (!replace_swapped_ranges(first_start, second_start, second_start,
                                second_end))
      break;

    /* Keep point attached to the line that was transposed, as Emacs does.
     * The line moved down for a positive argument and up for a negative
     * argument. */
    size_t moved_start =
        direction > 0 ? first_start + (second_end - second_start) : first_start;
    size_t moved_end = moved_start + (second_start - first_start);
    set_point(moved_start + (point_offset < moved_end - moved_start
                                 ? point_offset
                                 : moved_end - moved_start));
  }
}

/// LISTS

// NOTE We don’t handle <> because they are used as operators
// in many languages. We should make list scanning more sophisticated
// later when we have treesitter, Emacs determines this based on the syntax
// table
static bool is_opening_paren(uint32_t c) {
  return c == '(' || c == '[' || c == '{';
}

static bool is_closing_paren(uint32_t c) {
  return c == ')' || c == ']' || c == '}';
}

// Core symbol chars (alphanumeric, underscore, dash)
static bool is_core_symbol_char(uint32_t c) {
  return isalnum(c) || c == '_' || c == '-';
}

// Symbols include alphanumeric, underscore, and dash
// but _ and - are only valid if followed by more symbol chars
static bool glemax_is_symbol_char(uint32_t c) {
  if (c >= 128)
    return false;
  if (isspace(c))
    return false;
  if (c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' ||
      c == '"' || c == '\'' || c == ';' || c == '`' || c == ',') {
    return false;
  }
  // Exclude operators (including >)
  if (c == '=' || c == '|' || c == '&' || c == '<' || c == '>' || c == '+' ||
      c == '*' || c == '/' || c == '%' || c == '!' || c == '~' || c == '^' ||
      c == '?' || c == ':' || c == '@') {
    return false;
  }
  return true;
}

// TODO It behaves bad with arg
// TODO It's wrong with complex lists
static size_t scan_lists(Buffer *buffer, size_t from, int count, int depth,
                         bool sexpflag) {
  size_t text_len = rope_char_length(buffer->rope);
  int min_depth = depth;

  if (depth > 0)
    min_depth = 0;

  if (count > 0) {
    // Scan forward
    rope_iter_t iter;
    rope_iter_init(&iter, buffer->rope, from);
    uint32_t ch;

    while (count > 0) {
      while (iter.char_pos < text_len) {
        if (!rope_iter_next_char(&iter, &ch))
          break;

        // Skip escaped characters
        if (ch == '\\') {
          if (rope_iter_next_char(&iter, &ch)) {
            continue;
          } else {
            break;
          }
        }

        // Handle strings
        if (ch == '"') {
          bool escaped = false;
          bool found_end = false;

          while (rope_iter_next_char(&iter, &ch)) {
            if (escaped) {
              escaped = false;
              continue;
            }
            if (ch == '\\') {
              escaped = true;
              continue;
            }
            if (ch == '"') {
              found_end = true;
              break;
            }
          }

          if (!found_end) {
            rope_iter_destroy(&iter);
            return SIZE_MAX;
          }

          if (depth == 0 && sexpflag) {
            count--;
            if (count == 0)
              break;
          }
          continue;
        }

        // Skip comments
        if (ch == ';') {
          while (rope_iter_next_char(&iter, &ch)) {
            if (ch == '\n')
              break;
          }
          continue;
        }

        // Handle symbols in sexp mode
        if (sexpflag && depth == 0 && glemax_is_symbol_char(ch)) {
          // Special case: if we start on -, check if it's part of ->
          if (ch == '-' && iter.char_pos < text_len) {
            uint32_t next_ch = rope_char_at(buffer->rope, iter.char_pos);
            if (next_ch == '>') {
              // Skip the -> operator entirely
              iter.char_pos++; // skip the >
              continue;        // don't count as a sexp, just skip it
            }
          }

          while (rope_iter_next_char(&iter, &ch)) {
            if (ch == '\\') {
              rope_iter_next_char(&iter, &ch);
              continue;
            }
            if (!glemax_is_symbol_char(ch)) {
              iter.char_pos--;
              break;
            }
            // Stop before _ or - if not followed by more symbol chars
            if (ch == '_' || ch == '-') {
              size_t peek_pos = iter.char_pos;
              uint32_t next_ch;
              if (peek_pos < text_len) {
                next_ch = rope_char_at(buffer->rope, peek_pos);
                // Special case: -> is a single operator, skip both chars
                if (ch == '-' && next_ch == '>') {
                  iter.char_pos--;
                  break;
                }
                if (!is_core_symbol_char(next_ch)) {
                  iter.char_pos--;
                  break;
                }
              } else {
                iter.char_pos--;
                break;
              }
            }
          }
          count--;
          if (count == 0)
            break;
          continue;
        }

        // Handle opening parens
        if (is_opening_paren(ch)) {
          depth++;
          if (depth == 0) {
            count--;
            if (count == 0)
              break;
          }
          continue;
        }

        // Handle closing parens
        if (is_closing_paren(ch)) {
          depth--;
          if (depth == 0) {
            count--;
            if (count == 0)
              break;
          }
          if (depth < min_depth) {
            rope_iter_destroy(&iter);
            return SIZE_MAX;
          }
          continue;
        }
      }

      if (iter.char_pos >= text_len) {
        rope_iter_destroy(&iter);
        if (depth != 0) {
          return SIZE_MAX;
        }
        return text_len;
      }
    }

    size_t result = iter.char_pos;
    rope_iter_destroy(&iter);
    return result;

  } else {
    // Scan backward
    rope_iter_t iter;
    rope_iter_init(&iter, buffer->rope, from);
    uint32_t ch;

    while (count < 0) {
      while (iter.char_pos > 0) {
        if (!rope_iter_prev_char(&iter, &ch))
          break;

        // Handle strings when scanning backward
        if (ch == '"') {
          bool is_escaped = false;
          if (iter.char_pos > 0) {
            size_t check_pos = iter.char_pos - 1;
            int backslash_count = 0;
            while (check_pos > 0 &&
                   rope_char_at(buffer->rope, check_pos) == '\\') {
              backslash_count++;
              check_pos--;
            }
            is_escaped = (backslash_count % 2 == 1);
          }

          if (!is_escaped) {
            bool found_start = false;
            while (rope_iter_prev_char(&iter, &ch)) {
              if (ch == '"') {
                if (iter.char_pos > 0) {
                  size_t check_pos = iter.char_pos - 1;
                  int backslash_count = 0;
                  while (check_pos > 0 &&
                         rope_char_at(buffer->rope, check_pos) == '\\') {
                    backslash_count++;
                    check_pos--;
                  }
                  if (backslash_count % 2 == 1) {
                    continue;
                  }
                }
                found_start = true;
                break;
              }
            }

            if (!found_start) {
              rope_iter_destroy(&iter);
              return SIZE_MAX;
            }

            if (depth == 0 && sexpflag) {
              count++;
              if (count == 0)
                break;
            }
            continue;
          }
        }

        // Handle symbols when scanning backward
        if (sexpflag && depth == 0 && glemax_is_symbol_char(ch)) {
          // Check if this is a trailing _ or - that shouldn't be included
          if (ch == '_' || ch == '-') {
            size_t peek_pos = iter.char_pos;
            if (peek_pos < text_len) {
              uint32_t next_ch = rope_char_at(buffer->rope, peek_pos);
              if (!is_core_symbol_char(next_ch)) {
                continue;
              }
            } else {
              continue;
            }
          }

          while (rope_iter_prev_char(&iter, &ch)) {
            if (ch == '\\') {
              continue;
            }
            if (!glemax_is_symbol_char(ch)) {
              iter.char_pos++;
              break;
            }
          }

          if (iter.char_pos == 0 &&
              glemax_is_symbol_char(rope_char_at(buffer->rope, 0))) {
            // Already at start
          }

          count++;
          if (count == 0)
            break;
          continue;
        }

        // Handle closing parens
        if (is_closing_paren(ch)) {
          depth++;
          if (depth == 0) {
            count++;
            if (count == 0)
              break;
          }
          continue;
        }

        // Handle opening parens
        if (is_opening_paren(ch)) {
          depth--;
          if (depth == 0) {
            count++;
            if (count == 0)
              break;
          }
          if (depth < min_depth) {
            rope_iter_destroy(&iter);
            return SIZE_MAX;
          }
          continue;
        }
      }

      if (iter.char_pos == 0) {
        rope_iter_destroy(&iter);
        if (depth != 0) {
          return SIZE_MAX;
        }
        return 0;
      }
    }

    size_t result = iter.char_pos;
    rope_iter_destroy(&iter);
    return result;
  }
}

//                v doesn' go here v
// BUG int main() {message("MEOW");}
//                    because of  ^
void forward_list() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  size_t result = scan_lists(current_buffer, current_buffer->pt, arg, 0, false);

  if (result == SIZE_MAX) {
    message(arg > 0 ? "No next group" : "No previous group");
    return;
  }

  set_point(result);
}

void backward_list() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  forward_list();
}

/* Move into a list rather than over it.  This deliberately shares the
 * lightweight delimiter rules used by the existing list scanner: quoted
 * strings, Lisp comments, and C-style comments are opaque, while the point
 * returned for a forward move is immediately after the opening delimiter. */
static size_t down_list_forward_position(Buffer *buffer, size_t from) {
  size_t len = rope_char_length(buffer->rope);
  bool in_string = false;
  uint32_t quote = 0;
  bool escaped = false;
  bool line_comment = false;
  bool block_comment = false;

  for (size_t p = from; p < len; p++) {
    uint32_t c = rope_char_at(buffer->rope, p);
    uint32_t next = (p + 1 < len) ? rope_char_at(buffer->rope, p + 1) : 0;

    if (line_comment) {
      if (c == '\n')
        line_comment = false;
      continue;
    }
    if (block_comment) {
      if (c == '*' && next == '/') {
        block_comment = false;
        p++;
      }
      continue;
    }
    if (in_string) {
      if (escaped)
        escaped = false;
      else if (c == '\\')
        escaped = true;
      else if (c == quote)
        in_string = false;
      continue;
    }

    if (c == '"' || c == '\'') {
      in_string = true;
      quote = c;
      escaped = false;
      continue;
    }
    if (c == ';' || (c == '/' && next == '/')) {
      line_comment = true;
      if (c == '/')
        p++;
      continue;
    }
    if (c == '/' && next == '*') {
      block_comment = true;
      p++;
      continue;
    }
    if (is_opening_paren(c))
      return p + 1;
  }
  return SIZE_MAX;
}

static size_t down_list_backward_position(Buffer *buffer, size_t point,
                                          int levels) {
  size_t len = rope_char_length(buffer->rope);
  if (point > len)
    point = len;

  size_t stack[1024];
  size_t depth = 0;
  bool in_string = false;
  uint32_t quote = 0;
  bool escaped = false;
  bool line_comment = false;
  bool block_comment = false;

  /* Parse up to point so the stack contains exactly the lists enclosing
   * point.  This is also much less error-prone than trying to recognize a
   * quoted string while walking backwards. */
  for (size_t p = 0; p < point; p++) {
    uint32_t c = rope_char_at(buffer->rope, p);
    uint32_t next = (p + 1 < len) ? rope_char_at(buffer->rope, p + 1) : 0;

    if (line_comment) {
      if (c == '\n')
        line_comment = false;
      continue;
    }
    if (block_comment) {
      if (c == '*' && next == '/') {
        block_comment = false;
        p++;
      }
      continue;
    }
    if (in_string) {
      if (escaped)
        escaped = false;
      else if (c == '\\')
        escaped = true;
      else if (c == quote)
        in_string = false;
      continue;
    }

    if (c == '"' || c == '\'') {
      in_string = true;
      quote = c;
      escaped = false;
      continue;
    }
    if (c == ';' || (c == '/' && next == '/')) {
      line_comment = true;
      if (c == '/')
        p++;
      continue;
    }
    if (c == '/' && next == '*') {
      block_comment = true;
      p++;
      continue;
    }

    if (is_opening_paren(c)) {
      if (depth < sizeof stack / sizeof stack[0])
        stack[depth++] = p;
    } else if (is_closing_paren(c) && depth) {
      depth--;
    }
  }

  size_t distance = (size_t)levels;
  if (distance == 0 || distance > depth)
    return SIZE_MAX;
  return stack[depth - distance] + 1;
}

void down_list() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  if (arg > 0) {
    size_t pos = current_buffer->pt;
    for (int i = 0; i < arg; i++) {
      pos = down_list_forward_position(current_buffer, pos);
      if (pos == SIZE_MAX) {
        message("No next list");
        return;
      }
    }
    set_point(pos);
  } else {
    size_t pos =
        down_list_backward_position(current_buffer, current_buffer->pt, -arg);
    if (pos == SIZE_MAX) {
      message("No previous list");
      return;
    }
    set_point(pos);
  }
}

/// SEXPS

size_t scan_sexps(Buffer *buffer, size_t from, int count) {
  return scan_lists(buffer, from, count, 0, true);
}

void forward_sexp() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  size_t result = scan_sexps(current_buffer, current_buffer->pt, arg);

  if (result == SIZE_MAX) {
    message(arg > 0 ? "No next sexp" : "No previous sexp");
    return;
  }

  set_point(result);
}

void backward_sexp() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  forward_sexp();
}

void kill_sexp() {
  set_mark_command(false);
  forward_sexp();
  kill_active_region();
}

// TODO make sure it works well when `transient-mark-mode' is enabled
void mark_sexp() {
  int arg = get_prefix_arg();
  bool raw_prefix_arg = get_raw_prefix_arg();

  // Check if we should extend: region active AND last command was mark-sexp
  bool allow_extend = current_buffer->region.active &&
                      lisp_is_proc_named(last_command, "mark-sexp");

  if (allow_extend) {
    // Continuing from previous mark-sexp - extend the region

    // If no explicit arg given, decide direction based on mark position
    if (!argument_manually_set && !raw_prefix_arg) {
      // Move mark 1 sexp away from point
      if ((size_t)current_buffer->region.mark < current_buffer->pt) {
        arg = -1; // Mark is before point, move backward
      } else {
        arg = 1; // Mark is at/after point, move forward
      }
    }

    // Save current point
    size_t saved_point = current_buffer->pt;

    // Move to mark position
    set_point(current_buffer->region.mark);

    // Scan from mark
    size_t new_mark = scan_sexps(current_buffer, current_buffer->pt, arg);

    if (new_mark == SIZE_MAX) {
      // Restore point and show error
      set_point(saved_point);
      message("No more sexp to select");
      return;
    }

    // Update mark to new position
    current_buffer->region.mark = new_mark;

    // Restore point
    set_point(saved_point);

  } else {
    // Starting fresh - set mark from point

    // Default to 1 if no arg given
    if (!argument_manually_set && !raw_prefix_arg) {
      arg = 1;
    }

    // Scan from point
    size_t new_mark = scan_sexps(current_buffer, current_buffer->pt, arg);

    if (new_mark == SIZE_MAX) {
      message("No sexp to select");
      return;
    }

    // Set mark at the new position
    current_buffer->region.mark = new_mark;
    current_buffer->region.active = true;

    message("Mark set");
  }
}

/// DEFUN

// Helper to check if a node is a function definition
static bool is_function_definition(TSNode node) {
  const char *type = ts_node_type(node);
  return strcmp(type, "function_definition") == 0;
}

typedef enum {
  DEFUN_CONTAINING, // innermost defun whose byte range covers byte_pos
  DEFUN_NEXT,       // first defun (document order) starting after byte_pos
  DEFUN_PREV,       // last defun (document order) starting before byte_pos
} DefunSearch;

// Depth-first walk looking for a "function_definition" node.
//
// All three searches share this traversal; only the containment test and
// whether the first hit wins outright differ.  Subtrees whose byte range lies
// entirely on the far side of byte_pos are pruned, so searching for the next
// defun never descends into the body of a function the caller is already past.
static TSNode find_defun(TSNode node, size_t byte_pos, DefunSearch search) {
  TSNode result = {0};
  uint32_t child_count = ts_node_child_count(node);

  for (uint32_t i = 0; i < child_count; i++) {
    TSNode child = ts_node_child(node, i);
    uint32_t start = ts_node_start_byte(child);
    uint32_t end = ts_node_end_byte(child);

    if (search == DEFUN_CONTAINING) {
      // Neither this child nor any descendant can cover byte_pos.
      if (byte_pos < start || byte_pos > end)
        continue;
      if (is_function_definition(child))
        result = child;
    } else if (search == DEFUN_NEXT) {
      if (end <= byte_pos)
        continue; // whole subtree precedes us
      if (start > byte_pos && is_function_definition(child))
        return child;
    } else {
      if (start >= byte_pos)
        continue; // whole subtree follows us
      if (is_function_definition(child))
        result = child;
    }

    TSNode nested = find_defun(child, byte_pos, search);
    if (!ts_node_is_null(nested)) {
      if (search == DEFUN_NEXT)
        return nested;
      result = nested;
    }
  }

  return result;
}

// Shared implementation of beginning-of-defun / end-of-defun.  `to_end` picks
// the edge of the defun we land on; `arg > 0` moves forward, `arg < 0`
// backward.
static void defun_motion(int arg, bool to_end) {
  if (arg == 0)
    return;

  if (!current_buffer->ts_state || !current_buffer->ts_state->tree) {
    message("Tree-sitter not available");
    return;
  }

  TSNode root = ts_tree_root_node(current_buffer->ts_state->tree);
  size_t byte_pos = treesit_char_to_byte(current_buffer, current_buffer->pt);
  int count = abs(arg);
  size_t text_len = rope_char_length(current_buffer->rope);

  // beginning-of-defun walks opposite to the argument, end-of-defun with it.
  bool hop_forward = (arg > 0) == to_end;
  DefunSearch step = hop_forward ? DEFUN_NEXT : DEFUN_PREV;

  for (int i = 0; i < count; i++) {
    if (arg > 0) {
      TSNode current_func = find_defun(root, byte_pos, DEFUN_CONTAINING);
      if (!ts_node_is_null(current_func)) {
        uint32_t edge = to_end ? ts_node_end_byte(current_func)
                               : ts_node_start_byte(current_func);
        bool inside = to_end ? (byte_pos < edge) : (byte_pos > edge);
        if (inside) {
          byte_pos = edge;
          continue;
        }
      }
    }

    TSNode next_func = find_defun(root, byte_pos, step);
    if (ts_node_is_null(next_func)) {
      set_point(hop_forward ? text_len : 0);
      return;
    }
    byte_pos =
        to_end ? ts_node_end_byte(next_func) : ts_node_start_byte(next_func);
  }

  size_t char_pos = treesit_byte_to_char(current_buffer, byte_pos);

  if (to_end) {
    // Land on the start of the line after the defun instead of mid-line.
    size_t saved_pt = current_buffer->pt;
    current_buffer->pt = char_pos;
    size_t line_end = line_end_position(1);
    current_buffer->pt = saved_pt;
    if (line_end < text_len)
      char_pos = line_end + 1;
  }

  set_point(char_pos);
}

void beginning_of_defun() { defun_motion(get_prefix_arg(), false); }
void end_of_defun() { defun_motion(get_prefix_arg(), true); }

bool g_capture_next_key = false;
char g_captured_key_notation[256] = {0};
bool g_key_was_captured = false;

bool describe_key_interceptor(int key, int action, int mods) {
  if (!g_capture_next_key)
    return false;
  if (action != PRESS)
    return true;
  // Ignore standalone modifiers
  if (key == KEY_LEFT_SHIFT || key == KEY_RIGHT_SHIFT ||
      key == KEY_LEFT_CONTROL || key == KEY_RIGHT_CONTROL ||
      key == KEY_LEFT_ALT || key == KEY_RIGHT_ALT || key == KEY_LEFT_SUPER ||
      key == KEY_RIGHT_SUPER)
    return true;

  const char *key_notation = key_to_notation(key, mods);

  // Append to accumulated notation
  if (g_captured_key_notation[0] != '\0')
    strncat(g_captured_key_notation, " ",
            sizeof(g_captured_key_notation) - strlen(g_captured_key_notation) -
                1);
  strncat(g_captured_key_notation, key_notation,
          sizeof(g_captured_key_notation) - strlen(g_captured_key_notation) -
              1);

  // Check if this is a prefix in any keymap
  bool is_prefix = false;
  KeyChord chord;
  if (parse_keychord_notation(g_captured_key_notation, &chord)) {
    // Check local keymaps
    for (int s = (int)keymap_stack_count - 1; s >= 0 && !is_prefix; s--) {
      KeyChordMap *local = keymap_stack[s];
      if (!local)
        continue;
      for (size_t i = 0; i < local->count; i++) {
        KeyChord *bound = &local->bindings[i].chord;
        if (bound->length <= chord.length)
          continue;
        bool matches = true;
        for (size_t j = 0; j < chord.length; j++) {
          if (bound->keys[j] != chord.keys[j] ||
              bound->mods[j] != chord.mods[j]) {
            matches = false;
            break;
          }
        }
        if (matches) {
          is_prefix = true;
          break;
        }
      }
    }
    // Check global keymap
    for (size_t i = 0; i < keymap.count && !is_prefix; i++) {
      KeyChord *bound = &keymap.bindings[i].chord;
      if (bound->length <= chord.length)
        continue;
      bool matches = true;
      for (size_t j = 0; j < chord.length; j++) {
        if (bound->keys[j] != chord.keys[j] ||
            bound->mods[j] != chord.mods[j]) {
          matches = false;
          break;
        }
      }
      if (matches) {
        is_prefix = true;
        break;
      }
    }
  }

  if (is_prefix) {
    char with_dash[258];
    snprintf(with_dash, sizeof(with_dash), "%s-", g_captured_key_notation);
    insert(with_dash);
    return true;
  }

  // Not a prefix — we have our final chord
  g_key_was_captured = true;
  g_capture_next_key = false;
  exit_recursive_edit();
  return true;
}

void describe_key_briefly(void) {
  bool restore_blink_cursor = lisp_get_bool("blink-cursor-mode--enabled", true);
  lisp_c_define("blink-cursor-mode--enabled", LISP_NIL);
  bool do_insert = argument_manually_set;

  g_capture_next_key = true;
  g_key_was_captured = false;
  g_captured_key_notation[0] = '\0';

  activate_minibuffer();
  /* previous_window is a Window*, and deactivate_minibuffer() below rebuilds
   * the window configuration, freeing that Window. Hold the Buffer and its
   * keymap instead, both of which outlive the minibuffer's window teardown. */
  Buffer *prev_buffer = selected_frame->wm.previous_window
                            ? selected_frame->wm.previous_window->buffer
                            : NULL;
  KeyChordMap *prev_keymap = prev_buffer ? prev_buffer->keymap : NULL;

  Buffer *mb = selected_frame->wm.minibuffer_window->buffer;
  const char *prompt = "Describe the following key: ";
  size_t prompt_len = strlen(prompt);
  size_t prompt_chars = 0;
  if (!buffer_edit_insert(mb, 0, prompt, prompt_len, 0, &prompt_chars))
    return;
  put_text_property(mb, 0, prompt_chars, lisp_from_locale_symbol("read-only"),
                    LISP_T);
  put_text_property(mb, 0, prompt_chars, lisp_from_locale_symbol("face"),
                    lisp_from_int(face_id_from_name("minibuffer-prompt")));
  put_text_property(mb, 0, prompt_chars, lisp_from_locale_symbol("field"),
                    LISP_T);
  mb->pt = prompt_chars;
  selected_frame->wm.minibuffer_window->point = prompt_chars;

  recursive_edit();
  deactivate_minibuffer();

  if (!g_key_was_captured) {
    g_capture_next_key = false;
    return;
  }

  const char *notation = g_captured_key_notation;
  KeyChordBinding *found = NULL;

  // Search previous buffer's local keymap first
  if (prev_keymap)
    found = keychord_find_binding(prev_keymap, notation);

  // Fall back to global keymap
  if (!found)
    found = keychord_find_binding(&keymap, notation);

  const char *command_name = NULL;
  if (found && keychord_binding_command(found)) {
    Lisp proc = scheme_proc_for_monad_value(keychord_binding_command(found));

    // 1. Try lisp_procedure_name
    Lisp name = lisp_procedure_name(proc);
    if (lisp_is_true(name) && lisp_is_symbol(name))
      command_name = lisp_to_locale_string(lisp_symbol_to_string(name));

    // 2. Try 'name procedure property
    if (!command_name) {
      Lisp prop = lisp_procedure_property(proc, lisp_from_utf8_symbol("name"));
      if (lisp_is_true(prop) && lisp_is_symbol(prop))
        command_name = lisp_to_locale_string(lisp_symbol_to_string(prop));
    }

    // 3. Try 'glemax-name property set at bind time
    if (!command_name) {
      Lisp prop =
          lisp_procedure_property(proc, lisp_from_utf8_symbol("glemax-name"));
      if (lisp_is_true(prop) && lisp_is_string(prop))
        command_name = lisp_to_locale_string(prop);
    }
  }

  char result[512];
  if (command_name)
    snprintf(result, sizeof(result), "%s runs the command %s", notation,
             command_name);
  else
    snprintf(result, sizeof(result), "%s is undefined", notation);

  if (do_insert) {
    insert(result);
  } else {
    message("%s", result);
    if (command_name) {
      Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
      int face = face_id_from_name("help-key-binding");
      put_text_property(minibuf, 0, strlen(notation),
                        lisp_from_locale_symbol("face"), lisp_from_int(face));
    }
  }

  if (command_name)
    free((char *)command_name);
  lisp_c_define("blink-cursor-mode--enabled",
                restore_blink_cursor ? LISP_T : LISP_NIL);
}

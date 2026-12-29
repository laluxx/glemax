#define _GNU_SOURCE
#include "electric.h"
#include "line_numbers.h"
#include "hooks.h"
#include "edit.h"
#include "indent.h"
#include "kmacro.h"
#include "marks.h"
#include "editing.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "faces.h"
#include "fileio.h"
#include "frame.h"
#include "function_keys.h"
#include "lisp.h"
#include "minibuf.h"
#include "trace.h"
#include <ctype.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <wctype.h>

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

void read_only_mode() {
  current_buffer->read_only = !current_buffer->read_only;
}

static void run_post_self_insert_hook() {
  run_hook("post-self-insert-hook");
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
    const Kill *old = current_kill(0, true);
    if (old) {
      old_text = old->text;
      old_chars = old->char_count;
      old_spans = old->spans;
      old_span_count = old->span_count;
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

void insert_times(const char *text, int insert_count) {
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
  insert_times(text, 1);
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

/* What COUNT characters typed in Overwrite mode replace.  A tab stays until
 * they fill it. */
static void delete_overwritten(int count) {
  size_t start = current_buffer->pt, end = start;
  size_t limit = buffer_end(current_buffer);
  size_t column = current_column(), width = buffer_tab_width();
  while (count-- > 0 && end < limit) {
    uint32_t next = rope_char_at(current_buffer->rope, end);
    if (next == '\n')
      break;
    if (next != '\t' || (column + 1) % width == 0)
      end++;
    column++;
  }
  if (end > start) {
    undo_record_position(current_buffer, start);
    buffer_edit_delete(current_buffer, start, end - start, USER_EDIT_FLAGS);
  }
}

static void hide_pointer(void) {
  if (!lisp_hot_bool(LISP_HOT_BOOL_MAKE_POINTER_INVISIBLE) ||
      !lisp_hot_bool(LISP_HOT_BOOL_POINTER_VISIBLE))
    return;
  hide_cursor_if_available();
  lisp_c_define("pointer-visible", LISP_NIL);
}

/* The only character of TEXT, or 0. */
static uint32_t single_character(const char *text) {
  size_t bytes = 0;
  uint32_t c = utf8_decode(text, strlen(text), &bytes);
  return bytes && !text[bytes] ? c : 0;
}

// TODO OBSIDIAN Capslock doesn't work
// CAPS j notation should come as J
static void insert_typed(void) {
  if (!last_notation) /* Called from Lisp before any key was typed */
    return;
  int times = abs(get_prefix_arg());
  const char *text = strcmp(last_notation, "SPC") == 0   ? " "
                     : strcmp(last_notation, "TAB") == 0 ? "\t"
                                                         : last_notation;
  clear_minibuffer_message();
  if (times && lisp_hot_bool(LISP_HOT_BOOL_ELECTRIC_PAIR_MODE) &&
      electric_pair_insert(single_character(text), text, times)) {
    hide_pointer();
    return;
  }
  if (lisp_hot_bool(LISP_HOT_BOOL_DELETE_SELECTION_MODE) &&
      current_buffer->region.active)
    delete_active_region();
  else
    deactivate_mark();
  if (!times)
    return;
  if (current_buffer->overwrite && *text != '\n')
    delete_overwritten(times);
  insert_times(text, times);
  hide_pointer();
}

void self_insert_command() {
  uint64_t serial = current_buffer->edit_serial;
  insert_typed();
  if (current_buffer->edit_serial != serial && current_buffer->pt)
    indent_after_typing(
        rope_char_at(current_buffer->rope, current_buffer->pt - 1));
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
  size_t text_len = buffer_end(current_buffer);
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

void delete_backward_char() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  if (current_buffer->region.active) {
    delete_active_region();
    return;
  }

  int count = abs(arg);

  if (arg > 0) {
    if ((size_t)count > current_buffer->pt)
      count = (int)current_buffer->pt;
    size_t start = current_buffer->pt - (size_t)count;
    bool pair = count == 1 && lisp_get_bool("electric-pair-mode", false) &&
                electric_pair_around_point();
    delete(start, count + pair);
    set_point(start);
  } else {
    // Negative arg: delete forward
    delete(current_buffer->pt, count);
  }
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
  size_t text_len = buffer_end(current_buffer);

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

  size_t text_len = buffer_end(current_buffer);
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
  size_t start = line_start_for_line(current_buffer, line_motion_target_line(n));
  size_t begin = buffer_begin(current_buffer), end = buffer_end(current_buffer);
  return start < begin ? begin : start > end ? end : start;
}

size_t line_end_position(int n) {
  Buffer *buf = current_buffer;
  size_t target = line_motion_target_line(n);

  // The last line has no terminating newline, so it ends at the buffer end.
  if (target + 1 >= buffer_line_count(buf))
    return buffer_end(buf);
  size_t end = line_start_for_line(buf, target + 1) - 1;
  return end < buffer_begin(buf) ? buffer_begin(buf)
         : end > buffer_end(buf) ? buffer_end(buf)
                                 : end;
}

int buffer_tab_width(void) {
  static Lisp symbol;
  Lisp value =
      buffer_local_value(edit_symbol(&symbol, "tab-width"), current_buffer);
  int width = lisp_is_int(value) ? (int)lisp_c_int(value) : 8;
  return width > 0 ? width : 8;
}

/* The column after C, which starts at COLUMN. */
static size_t column_after(uint32_t c, size_t column, size_t tab) {
  if (c == '\t')
    return column + tab - column % tab;
  if (c < 0x80)
    return column + 1;
  int width = wcwidth((wchar_t)c);
  return column + (size_t)(width > 0 ? width : 0);
}

size_t buffer_column_of(const Buffer *buffer, size_t position) {
  size_t at = position, column = 0;
  while (at > 0 && rope_char_at(buffer->rope, at - 1) != '\n')
    at--;
  size_t tab = (size_t)buffer_tab_width();
  rope_iter_t text;
  rope_iter_init(&text, buffer->rope, at);
  for (uint32_t c; at < position && rope_iter_next_char(&text, &c); at++)
    column = column_after(c, column, tab);
  rope_iter_destroy(&text);
  return column;
}

size_t current_column() {
  size_t at = line_beginning_position(1), column = 0;
  size_t tab = (size_t)buffer_tab_width();
  rope_iter_t text;
  rope_iter_init(&text, current_buffer->rope, at);
  for (uint32_t c; at < current_buffer->pt && rope_iter_next_char(&text, &c);
       at++)
    column = column_after(c, column, tab);
  rope_iter_destroy(&text);
  return column;
}

size_t position_at_column(size_t line, size_t wanted, size_t *reached) {
  size_t end = buffer_end(current_buffer), column = 0;
  size_t tab = (size_t)buffer_tab_width();
  rope_iter_t text;
  rope_iter_init(&text, current_buffer->rope, line);
  for (uint32_t c; column < wanted && line < end &&
                   rope_iter_next_char(&text, &c) && c != '\n';
       line++)
    column = column_after(c, column, tab);
  rope_iter_destroy(&text);
  if (reached)
    *reached = column;
  return line;
}

// Freeze the current column in `goal-column' so vertical motion keeps it
// (get_effective_goal_column below reads it).  An explicit prefix argument N
// freezes column N instead.  dired uses this after moving point to the
// filename column, so up/down stay aligned with the names.
void set_goal_column() {
  if (prefix_arg_is_number()) {
    Lisp sym = edit_symbol(&goal_column_symbol, "goal-column");
    lisp_setq_impl(sym, lisp_from_int(get_prefix_arg()));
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

/* A line motion can't go further: leave point at the edge, without setting the
 * mark as `end-of-buffer' does. */
static void stop_at_edge(bool end) {
  set_point(end ? buffer_end(current_buffer) : buffer_begin(current_buffer));
  message(end ? "End of buffer" : "Beginning of buffer");
  kmacro_abort();
}

void line_move_logical() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  Buffer *buffer = current_buffer;
  size_t end = buffer_end(buffer), begin = buffer_begin(buffer);
  size_t line = buffer->pt;
  Visibility visibility = visibility_of(buffer);
  for (int i = 0; i < abs(arg); i++) {
    if (arg > 0) {
      size_t next = visible_next_line(&visibility, line);
      if (next <= end && next > line &&
          rope_char_at(buffer->rope, next - 1) == '\n') {
        line = next;
        continue;
      }
      if (!lisp_get_bool("next-line-add-newlines", false)) {
        stop_at_edge(true);
        return;
      }
      set_point(end);
      insert("\n");
      line = ++end;
    } else {
      size_t start = visible_line_start(&visibility, line);
      if (start <= begin) {
        stop_at_edge(false);
        return;
      }
      line = visible_line_start(&visibility, start - 1);
      if (line < begin)
        line = begin;
    }
  }
  set_point(position_at_column(line, get_effective_goal_column(), NULL));
}

void leave_hidden_text(size_t before) {
  Visibility visibility = visibility_of(current_buffer);
  size_t point = current_buffer->pt;
  if (!visibility.used)
    return;
  size_t end = hidden_end(&visibility, point, NULL);
  if (end == point)
    return;
  size_t start = hidden_start(&visibility, point);
  if (start < point)
    set_point(before > point ? start : end);
}

void line_move_visual() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  Window *win = selected_frame->wm.selected;
  if (!win || !get_face(FACE_DEFAULT)) {
    line_move_logical();
    return;
  }
  Buffer *buffer = current_buffer;
  float start_x = window_text_left(win);
  Rows rows = rows_of_lines(buffer, window_text_width(win), false);

  /* The goal is in pixels, so that it holds for proportional text. */
  Lisp goal_symbol =
      edit_symbol(&line_move_visual_goal_x_symbol, "line-move-visual-goal-x");
  Lisp goal = buffer_local_value(goal_symbol, buffer);
  float goal_x;
  if (lisp_is_true(lisp_real_p(goal)) || lisp_is_true(lisp_integer_p(goal))) {
    goal_x = (float)lisp_to_double(goal);
  } else {
    goal_x = start_x + row_x_of(&rows, buffer->pt);
    lisp_setq_impl(goal_symbol, lisp_from_double((double)goal_x));
  }

  bool down = arg > 0;
  size_t count = (size_t)abs(arg), row = row_at_position(&rows, buffer->pt);
  size_t room = down ? rows_last(&rows) - row : row - rows_first(&rows);
  size_t moved = count < room ? count : room;
  if (moved)
    set_point(row_position_at(&rows, down ? row + moved : row - moved,
                              goal_x - start_x, true));
  if (moved == count)
    return;
  if (down && lisp_get_bool("next-line-add-newlines", false)) {
    set_point(buffer_end(buffer));
    insert("\n");
  } else {
    stop_at_edge(down);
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
    *end_out = buffer_end(buf);
}

/* Characters that fit on one visual line of the selected window. Matches the
 * per-character `x += char_width` accumulation done while drawing, so visual
 * line starts fall at logical_start + k * columns. */
static size_t visual_line_columns() {
  Window *win = selected_frame->wm.selected;
  if (!win)
    return 1;
  float start_x = window_text_left(win);
  float max_x = start_x + window_text_width(win);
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
/* With a numeric argument N, N tenths of the way from the start, or from the
 * end if FROM_END. */
static void buffer_edge(bool from_end) {
  PrefixArg argument = prefix_arg();
  size_t begin = buffer_begin(current_buffer), end = buffer_end(current_buffer);
  if (argument.kind != PREFIX_REPEAT)
    push_mark_if_inactive();
  if (argument.kind == PREFIX_NONE || argument.kind == PREFIX_REPEAT) {
    set_point(from_end ? end : begin);
    return;
  }
  int64_t offset = (int64_t)(end - begin) * get_prefix_arg() / 10;
  int64_t target = from_end ? (int64_t)end - offset : (int64_t)begin + offset;
  goto_char(target < 0 ? 0 : (size_t)target);
  set_point(line_beginning_position(2));
}

void beginning_of_buffer() { buffer_edge(false); }

void end_of_buffer() { buffer_edge(true); }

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
  size_t text_len = buffer_end(current_buffer);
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
    while (prev_start > buffer_begin(current_buffer) &&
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
  size_t text_len = buffer_end(current_buffer);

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

/// REGION

bool transient_mark_mode_should_be_disabled = false;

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
  current_buffer->region.active = current_buffer->region.rectangle = false;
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
  kill_ring_add((Kill){text, chars, spans, span_count},
                  last_command_was_kill);
  deactivate_mark();
}

// Kills [start, end) into the kill ring, then removes it from the buffer.
// Returns false if the removal was refused (read-only), so the caller can
// abort without having moved point.
static bool rkill_impl(size_t start, size_t end, bool prepend) {
  if (start < buffer_begin(current_buffer))
    start = buffer_begin(current_buffer);
  if (end > buffer_end(current_buffer))
    end = buffer_end(current_buffer);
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
  if (removed) {
    killed_by_this_command = true;
    kill_ring_add((Kill){text, chars, spans, span_count},
                  last_command_was_kill);
  } else {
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
  size_t text_len = buffer_end(current_buffer);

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

  if (!prefix_arg_is_set()) {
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

  if (arg > 0) {
    // Kill arg lines forward (always including newlines)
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
    while (pos > buffer_begin(current_buffer) && rope_char_at(current_buffer->rope, pos - 1) != '\n') {
      pos--;
    }

    // Move to previous line (past the newline)
    if (pos > 0) {
      pos--;
    }
  }

  // Now pos is at the beginning of the line we want to start killing from
  // We need to move back to the beginning of that line
  while (pos > buffer_begin(current_buffer) && rope_char_at(current_buffer->rope, pos - 1) != '\n') {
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

  size_t text_len = buffer_end(current_buffer);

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
  return c < 128 ? isalnum((unsigned char)c) : iswalnum((wint_t)c);
}

size_t end_of_word(Buffer *buffer, size_t pos) {
  size_t text_len = buffer_end(buffer);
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

  while (iter.char_pos < text_len && rope_iter_next_char(&iter, &ch)) {
    if (isWordChar(ch)) {
      found_word = true;
      break;
    }
  }

  if (!found_word) {
    rope_iter_destroy(&iter);
    return text_len;
  }

  while (iter.char_pos < text_len && rope_iter_next_char(&iter, &ch)) {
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
  size_t text_len = buffer_end(buffer);
  if (pos > text_len)
    pos = text_len;
  size_t begin = buffer_begin(buffer);
  if (pos <= begin)
    return begin;

  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, pos);
  uint32_t ch = 0;
  bool found_word = false;
  size_t boundary = 0;

  /* Skip delimiters immediately before point, then walk the preceding word. */
  while (iter.char_pos > begin && rope_iter_prev_char(&iter, &ch)) {
    if (isWordChar(ch)) {
      found_word = true;
      boundary = iter.char_pos;
      break;
    }
  }

  if (!found_word) {
    rope_iter_destroy(&iter);
    return begin;
  }

  while (iter.char_pos > begin && rope_iter_prev_char(&iter, &ch)) {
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

/* Paragraphs as `paragraph-start' and `paragraph-separate' define them by
 * default: a line of only spaces, tabs and form feeds separates them, and a
 * form feed also starts one.  After forward-paragraph in Emacs's
 * paragraphs.el. */

static uint32_t text_at(size_t position) {
  return rope_char_at(current_buffer->rope, position);
}

/* Is there only blank text from POSITION to the end of its line? */
static bool separates(size_t position) {
  size_t end = buffer_end(current_buffer);
  for (; position < end; position++) {
    uint32_t c = text_at(position);
    if (c == '\n')
      return true;
    if (c != ' ' && c != '\t' && c != '\f')
      return false;
  }
  return true;
}

static size_t line_start_of(size_t position) {
  size_t begin = buffer_begin(current_buffer);
  while (position > begin && text_at(position - 1) != '\n')
    position--;
  return position;
}

static size_t line_after(size_t position) {
  size_t end = buffer_end(current_buffer);
  while (position < end && text_at(position) != '\n')
    position++;
  return position < end ? position + 1 : end;
}

static bool starts_paragraph(size_t line) {
  return separates(line) ||
         (line < buffer_end(current_buffer) && text_at(line) == '\f');
}

static size_t paragraph_forward(size_t at) {
  size_t end = buffer_end(current_buffer);
  size_t line = line_start_of(at);
  while (line < end && separates(line))
    line = line_after(line);
  if (line >= end)
    return end;
  for (line = line_after(line); line < end && !starts_paragraph(line);)
    line = line_after(line);
  return line;
}

/* The start of the paragraph before AT, or of the blank line before it.  False
 * if only separators precede AT. */
static bool paragraph_backward(size_t *at) {
  size_t begin = buffer_begin(current_buffer), end = buffer_end(current_buffer);
  size_t position = *at;
  if (!separates(position) && text_at(position - 1) == '\n' &&
      (position - 1 == begin || text_at(position - 2) == '\n')) {
    *at = position - 1;
    return true;
  }
  size_t line = line_start_of(position - 1);
  while (line > begin && separates(line))
    line = line_start_of(line - 1);
  if (line == begin) {
    *at = begin;
    return false;
  }
  while (line > begin && !starts_paragraph(line))
    line = line_start_of(line - 1);
  if (starts_paragraph(line)) {
    while (line < end && separates(line))
      line = line_after(line);
    /* The line before may be blank, and then belongs to the paragraph. */
    if (line > begin && (line - 1 == begin || text_at(line - 2) == '\n'))
      line--;
  }
  *at = line;
  return true;
}

size_t paragraphs_from(size_t at, int64_t count) {
  for (; count > 0 && at < buffer_end(current_buffer); count--)
    at = paragraph_forward(at);
  while (count < 0 && at > buffer_begin(current_buffer))
    if (paragraph_backward(&at))
      count++;
  return at;
}

void forward_paragraph() {
  set_point(paragraphs_from(current_buffer->pt, get_prefix_arg()));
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
  size_t text_len = buffer_end(buffer);
  if (pos >= text_len)
    return false;
  // Must be at start of a line
  if (pos > buffer_begin(buffer) && rope_char_at(buffer->rope, pos - 1) != '\n')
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

  size_t text_len = buffer_end(current_buffer);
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
  size_t text_len = buffer_end(current_buffer);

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
  size_t text_len = buffer_end(current_buffer);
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
  size_t text_len = buffer_end(current_buffer);
  if (!text_len)
    return;

  if (current_buffer->pt < text_len) {
    uint32_t ch = rope_char_at(current_buffer->rope, current_buffer->pt);
    if (ch == '\n' && current_buffer->pt > buffer_begin(current_buffer))
      set_point(current_buffer->pt - 1);
  } else if (current_buffer->pt == text_len && current_buffer->pt > buffer_begin(current_buffer)) {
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
  size_t remaining = buffer_end(current_buffer);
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
  size_t text_len = buffer_end(current_buffer);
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

/// DEFUN

// Whether NODE is what Emacs calls a defun
static bool is_function_definition(TSNode node) {
  static const char *const types[] = {
      "function_definition", "class_definition", /* C, Python */
      "function_item", "impl_item", "struct_item", "enum_item", "trait_item",
      "function_declaration", "test_declaration"};
  const char *type = ts_node_type(node);
  for (size_t i = 0; i < sizeof types / sizeof *types; i++)
    if (strcmp(type, types[i]) == 0)
      return true;
  return false;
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
// False if the buffer has no tree.
bool treesit_defun_motion(int arg, bool to_end) {
  if (!current_buffer->ts_state || !current_buffer->ts_state->tree)
    return false;
  if (arg == 0)
    return true;

  TSNode root = ts_tree_root_node(current_buffer->ts_state->tree);
  size_t byte_pos = treesit_char_to_byte(current_buffer, current_buffer->pt);
  int count = abs(arg);
  size_t text_len = buffer_end(current_buffer);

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
      return true;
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
  return true;
}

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
  bool do_insert = prefix_arg_is_set();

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

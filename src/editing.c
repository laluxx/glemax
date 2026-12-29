/* Editing commands: the kill ring, whitespace, lines, regions, comments,
 * filling, and files. */
#define _GNU_SOURCE
#include "hooks.h"
#include "visit.h"
#include "editing.h"
#include "buffer.h"
#include "buffer_edit.h"
#include "edit.h"
#include "fileio.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "marker.h"
#include "marks.h"
#include "minibuf.h"
#include "modeline.h"
#include "narrow.h"
#include "obsidian.h"
#include "prefix_arg.h"
#include "rope.h"
#include "search.h"
#include "wm.h"
#include <errno.h>
#include <ftw.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#include <wchar.h>
#include <wctype.h>

#define EDIT_FLAGS                                                             \
  (BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY |                     \
   BUFFER_EDIT_VISUAL_EVENT)

/// Helpers

static bool given(Lisp value) {
  return value && !LISP_UNBOUND_P(value) && !lisp_nil_p(value);
}

static size_t text_end(void) { return buffer_end(current_buffer); }

static uint32_t char_at(size_t at) {
  return rope_char_at(current_buffer->rope, at);
}

static bool blank(uint32_t c) { return c == ' ' || c == '\t'; }

static size_t text_begin(void) { return buffer_begin(current_buffer); }

static size_t line_start(size_t at) {
  size_t start = line_start_for_line(current_buffer,
                                     line_index_at_pos(current_buffer, at));
  return start > text_begin() ? start : text_begin();
}

static size_t next_line_start(size_t at) {
  size_t line = line_index_at_pos(current_buffer, at) + 1;
  if (line >= buffer_line_count(current_buffer))
    return text_end();
  size_t start = line_start_for_line(current_buffer, line);
  return start < text_end() ? start : text_end();
}

static size_t line_end(size_t at) {
  size_t next = next_line_start(at);
  return next > at && next <= text_end() && next > 0 &&
                 char_at(next - 1) == '\n'
             ? next - 1
             : next;
}

static size_t skip_blanks(size_t at) {
  while (at < text_end() && blank(char_at(at)))
    at++;
  return at;
}

static size_t skip_blanks_back(size_t at) {
  while (at > text_begin() && blank(char_at(at - 1)))
    at--;
  return at;
}

static size_t position(const char *who, int argument, Lisp value) {
  int64_t at = integer_or_marker(who, argument, value);
  if (at < (int64_t)text_begin() || (size_t)at > text_end())
    lisp_throw("args-out-of-range", lisp_list_1(value));
  return (size_t)at;
}

/* The region START..END of the arguments, or the whole rest without them. */
typedef struct {
  size_t start, end;
} Range;

static Range range(const char *who, Lisp start, Lisp end) {
  Range r = {position(who, 1, start), position(who, 2, end)};
  return r.start <= r.end ? r : (Range){r.end, r.start};
}

static int number(Lisp value, int otherwise) {
  if (!given(value))
    return otherwise;
  if (!lisp_is_int(value))
    lisp_wrong_type_arg("prefix-numeric-value", 1, value);
  return (int)lisp_c_int(value);
}

static char *copy_text(size_t start, size_t end, size_t *length) {
  size_t from = rope_char_to_byte(current_buffer->rope, start);
  *length = rope_char_to_byte(current_buffer->rope, end) - from;
  char *text = malloc(*length + 1);
  rope_copy_bytes(current_buffer->rope, from, *length, text, *length + 1);
  text[*length] = '\0';
  return text;
}

/* Put LENGTH bytes in place of [START, END); how many characters, or signal
 * that the buffer can't change. */
static size_t replace(size_t start, size_t end, const char *text,
                      size_t length) {
  size_t inserted = 0;
  if (start == end && !length)
    return 0;
  if (!buffer_edit_replace(current_buffer, start, end - start, text, length,
                           EDIT_FLAGS, NULL, &inserted))
    lisp_throw("buffer-read-only", LISP_NIL);
  return inserted;
}

static void erase(size_t start, size_t end) { replace(start, end, "", 0); }

static void put_mark(size_t at, bool activate) {
  current_buffer->region.mark = (ssize_t)at;
  current_buffer->region.active = activate;
}

typedef struct {
  char *text;
  size_t length, capacity;
} Text;

static void put(Text *out, const char *bytes, size_t length) {
  if (out->length + length + 1 > out->capacity) {
    out->capacity = (out->length + length + 1) * 2;
    out->text = realloc(out->text, out->capacity);
  }
  memcpy(out->text + out->length, bytes, length);
  out->length += length;
  out->text[out->length] = '\0';
}

/// The kill ring

enum { KILL_RING_MAX = 120 };
static Kill kills[KILL_RING_MAX]; /* Newest first */
static int kill_count, yank_pointer;
static char *rectangle_kill; /* The last kill that was a rectangle */
static char *exported; /* What the clipboard got from here */

static void kill_free(Kill *kill) {
  free(kill->text);
  textprop_free_spans(kill->spans, kill->span_count);
  *kill = (Kill){0};
}

static void add_kill(Kill kill, bool replace) {
  if (replace && kill_count)
    kill_free(&kills[0]);
  else {
    if (kill_count == KILL_RING_MAX)
      kill_free(&kills[--kill_count]);
    memmove(kills + 1, kills, (size_t)kill_count * sizeof(*kills));
    kill_count++;
  }
  kills[0] = kill;
  yank_pointer = 0;
  free(exported);
  exported = strdup(kill.text);
}

void kill_ring_add(Kill kill, bool replace) {
  add_kill(kill, replace);
  if (lisp_get_bool("select-enable-clipboard", true))
    setClipboardString(kill.text);
}

static size_t characters(const char *text) {
  return lisp_string_characters(text, strlen(text));
}

const Kill *current_kill(int n, bool move) {
  const char *clipboard =
      n == 0 && lisp_get_bool("select-enable-clipboard", true)
          ? getClipboardString()
          : NULL;
  if (clipboard && *clipboard &&
      (!exported || strcmp(clipboard, exported) != 0))
    add_kill((Kill){strdup(clipboard), characters(clipboard), NULL, 0}, false);
  if (!kill_count)
    return NULL;
  int at = ((yank_pointer + n) % kill_count + kill_count) % kill_count;
  if (move)
    yank_pointer = at;
  return &kills[at];
}

/* Insert KILL at point, and leave the mark at its other end. */
static void insert_kill(const Kill *kill, bool point_at_start) {
  size_t start = current_buffer->pt;
  undo_record_position(current_buffer, start);
  size_t inserted = replace(start, start, kill->text, strlen(kill->text));
  if (kill->spans && inserted)
    textprop_apply_spans(current_buffer, start, kill->spans, kill->span_count);
  size_t end = start + inserted;
  current_buffer->region.mark = (ssize_t)(point_at_start ? end : start);
  set_point(point_at_start ? start : end);
  update_goal_column();
}

void yank(void) {
  PrefixArg prefix = prefix_arg();
  int n = prefix.kind == PREFIX_NUMBER  ? prefix.value - 1
          : prefix.kind == PREFIX_MINUS ? -2
                                        : 0;
  const Kill *kill = current_kill(n, true);
  if (!kill) {
    message("Kill ring is empty");
    return;
  }
  push_mark(current_buffer->pt, false, false);
  if (rectangle_kill && strcmp(kill->text, rectangle_kill) == 0) {
    Lisp ignored = lisp_call_named("yank-rectangle", 0, NULL);
    lisp_drop(&ignored);
    return;
  }
  insert_kill(kill, prefix.kind == PREFIX_REPEAT);
}

static Lisp choose_kill(void) {
  Lisp choices = LISP_NIL;
  for (int i = kill_count; i-- > 0;)
    choices = lisp_cons(lisp_string(kills[i].text), choices);
  char *chosen = read_from_minibuffer_with_completion(
      "Yank from kill-ring: ", NULL, choices, LISP_NIL, LISP_NIL);
  if (chosen && *chosen) {
    if (current_buffer->region.active)
      delete_active_region();
    insert_kill(&(Kill){chosen, characters(chosen), NULL, 0}, false);
  }
  free(chosen);
  return LISP_NIL;
}

static Lisp yank_pop(Lisp count) {
  if (!lisp_is_proc_named(last_command, "yank") &&
      !lisp_is_proc_named(last_command, "yank-pop"))
    return choose_kill();
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  const Kill *kill = current_kill(n, true);
  if (!kill || current_buffer->region.mark < 0)
    return LISP_NIL;
  size_t mark = (size_t)current_buffer->region.mark, point = current_buffer->pt;
  bool before = point < mark;
  buffer_edit_transaction_begin(current_buffer);
  bool changed = buffer_edit_replace(
      current_buffer, before ? point : mark, before ? mark - point : point - mark,
      "", 0, EDIT_FLAGS, NULL, NULL);
  buffer_edit_transaction_end(current_buffer);
  if (!changed && mark != point)
    return LISP_NIL;
  set_point(before ? point : mark);
  insert_kill(kill, before);
  return LISP_NIL;
}

static Lisp kill_new(Lisp string, Lisp replaces) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("kill-new", 1, string);
  const char *text = lisp_c_string(string);
  kill_ring_add((Kill){strdup(text), characters(text), NULL, 0},
                given(replaces));
  return LISP_NIL;
}

/* (kill--rectangle STRING): put the lines of a rectangle on the kill ring, for
 * `yank' to insert as one. */
static Lisp kill_rectangle(Lisp string) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("kill--rectangle", 1, string);
  free(rectangle_kill);
  rectangle_kill = strdup(lisp_c_string(string));
  return kill_new(string, LISP_NIL);
}

static Lisp set_region_rectangle(Lisp enabled) {
  current_buffer->region.rectangle = given(enabled);
  return LISP_NIL;
}

static Lisp kill_append(Lisp string, Lisp before) {
  if (!lisp_is_string(string))
    lisp_wrong_type_arg("kill-append", 1, string);
  const Kill *old = current_kill(0, true);
  const char *first = old ? old->text : "", *second = lisp_c_string(string);
  if (given(before)) {
    const char *other = first;
    first = second;
    second = other;
  }
  char *joined;
  if (asprintf(&joined, "%s%s", first, second) < 0)
    return LISP_NIL;
  kill_ring_add((Kill){joined, characters(joined), NULL, 0}, true);
  return LISP_NIL;
}

static Lisp lisp_current_kill(Lisp n, Lisp keep) {
  const Kill *kill = current_kill(number(n, 0), !given(keep));
  if (!kill)
    lisp_errorf("current-kill", "Kill ring is empty");
  return lisp_string(kill->text);
}

static Lisp kill_whole_line(Lisp count) {
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  size_t point = current_buffer->pt, start = line_start(point), end = start;
  if (n > 0)
    for (int i = 0; i < n; i++)
      end = next_line_start(end);
  else if (n == 0)
    end = line_end(point);
  else {
    end = line_end(point);
    for (int i = n + 1; i < 0 && start > 0; i++)
      start = line_start(start - 1);
    if (start > 0)
      start--;
  }
  if (start == end)
    lisp_throw(n > 0 ? "end-of-buffer" : "beginning-of-buffer", LISP_NIL);
  kill_region_range(start, end);
  set_point(start);
  return LISP_NIL;
}

static Lisp zap_to_char(Lisp count, Lisp wanted) {
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  uint32_t target = 0;
  if (given(wanted))
    target = (uint32_t)lisp_c_int(wanted);
  else {
    message("Zap to char: ");
    const char *key = read_key();
    size_t width;
    if (strcmp(key, "SPC") == 0)
      key = " ";
    else if (strcmp(key, "RET") == 0)
      key = "\n";
    target = utf8_decode(key, strlen(key), &width);
    if (key[width]) { /* Not a character, so C-g or so */
      message("Quit");
      return LISP_NIL;
    }
    message("");
  }
  size_t point = current_buffer->pt, at = point;
  int step = n < 0 ? -1 : 1;
  for (int left = n * step; left > 0; left--)
    for (;;) {
      if (step > 0 ? at >= text_end() : at <= text_begin()) {
        char encoded[8] = "";
        encoded[utf8_encode(target, encoded)] = '\0';
        Lisp text = lisp_string(encoded);
        lisp_throw("search-failed", lisp_list_1(text));
      }
      uint32_t c = char_at(step > 0 ? at : at - 1);
      at = step > 0 ? at + 1 : at - 1;
      if (c == target)
        break;
    }
  kill_region_range(point, at);
  return LISP_NIL;
}

/// Whitespace

static void delete_blanks_around(size_t *at) {
  size_t start = skip_blanks_back(*at), end = skip_blanks(*at);
  erase(start, end);
  *at = start;
}

/* Leave the blanks at AT as they should be between two words, or none beside
 * a parenthesis or the end of a line. */
static void fixup_whitespace(size_t at) {
  delete_blanks_around(&at);
  uint32_t before = at > 0 ? char_at(at - 1) : '\n';
  uint32_t after = at < text_end() ? char_at(at) : '\n';
  bool open = before == '(' || before == '[' || before == '{' ||
              before == '\'' || before == '`' || before == ',';
  bool close = after == ')' || after == ']' || after == '}';
  if (before != '\n' && after != '\n' && !open && !close)
    replace(at, at, " ", 1);
  set_point(at);
}

/* Join the line of AT to the one before it. */
static void join_before(size_t at) {
  size_t start = line_start(at);
  if (start <= text_begin())
    return;
  erase(start - 1, start);
  fixup_whitespace(start - 1);
}

static Lisp delete_indentation(Lisp next) {
  buffer_edit_transaction_begin(current_buffer);
  if (current_buffer->region.active && !given(next)) {
    size_t start, end;
    region_bounds(&start, &end);
    size_t first = line_start(start);
    set_point(end);
    while (line_start(current_buffer->pt) > first)
      join_before(current_buffer->pt);
    current_buffer->region.active = false;
  } else {
    if (given(next) && line_end(current_buffer->pt) < text_end())
      set_point(next_line_start(current_buffer->pt));
    set_point(line_start(current_buffer->pt));
    join_before(current_buffer->pt);
  }
  buffer_edit_transaction_end(current_buffer);
  return LISP_NIL;
}

static Lisp delete_horizontal_space(Lisp backward_only) {
  size_t point = current_buffer->pt, start = skip_blanks_back(point);
  erase(start, given(backward_only) ? point : skip_blanks(point));
  set_point(start);
  return LISP_NIL;
}

static Lisp just_one_space(Lisp count) {
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  size_t at = current_buffer->pt;
  if (n < 0) /* Newlines, too */
    while (at > text_begin() && (blank(char_at(at - 1)) || char_at(at - 1) == '\n'))
      at--;
  size_t start = skip_blanks_back(at), end = skip_blanks(current_buffer->pt);
  while (n < 0 && end < text_end() &&
         (blank(char_at(end)) || char_at(end) == '\n'))
    end++;
  int wanted = abs(n);
  char *spaces = malloc((size_t)wanted + 1);
  memset(spaces, ' ', (size_t)wanted);
  size_t inserted = replace(start, end, spaces, (size_t)wanted);
  free(spaces);
  set_point(start + inserted);
  return LISP_NIL;
}

static Lisp delete_trailing_whitespace(Lisp start_value, Lisp end_value) {
  bool whole = !given(start_value);
  size_t start = whole ? 0 : position("delete-trailing-whitespace", 1,
                                      start_value);
  size_t end = given(end_value)
                   ? position("delete-trailing-whitespace", 2, end_value)
                   : text_end();
  if (whole && !given(end_value) && current_buffer->region.active)
    region_bounds(&start, &end);
  size_t length;
  char *text = copy_text(start, end, &length);
  /* From the end, so that the positions before stay right. */
  buffer_edit_transaction_begin(current_buffer);
  size_t at = end, i = length;
  if (whole && end == text_end()) { /* Empty lines at the end, too */
    size_t keep = i, keep_at = at;
    while (keep > 0 && strchr("\n \t\r\f", text[keep - 1]))
      keep--, keep_at--;
    if (keep > 0 && keep < i) {
      while (text[keep] != '\n' && keep < i)
        keep++, keep_at++;
      if (keep < i)
        keep++, keep_at++;
    }
    if (keep_at < at) {
      erase(keep_at, at);
      at = keep_at;
      i = keep;
    }
  }
  while (i > 0) {
    bool ends_line = i == length ? at == text_end() || char_at(at) == '\n'
                                 : text[i] == '\n' || at == text_end();
    size_t from = i;
    size_t from_at = at;
    while (ends_line && from > 0 && strchr(" \t\r", text[from - 1]))
      from--, from_at--;
    if (from < i)
      erase(from_at, at);
    i = from;
    at = from_at;
    if (!i)
      break;
    do
      i--;
    while (i > 0 && (text[i] & 0xC0) == 0x80);
    at--;
  }
  buffer_edit_transaction_end(current_buffer);
  free(text);
  return LISP_NIL;
}

/// Indentation

static int column_at(size_t at) {
  int column = 0, tab = buffer_tab_width();
  for (size_t i = line_start(at); i < at; i++) {
    uint32_t c = char_at(i);
    int width = c < 128 ? 1 : wcwidth((wchar_t)c);
    column = c == '\t' ? column + tab - column % tab
                       : column + (width > 0 ? width : 0);
  }
  return column;
}

static int indentation(size_t at) {
  return column_at(skip_blanks(line_start(at)));
}

static size_t indent_text(int column, char *text, size_t capacity) {
  size_t length = 0;
  int tab = buffer_tab_width();
  if (lisp_get_bool("indent-tabs-mode", false))
    for (; column >= tab && length < capacity; column -= tab)
      text[length++] = '\t';
  for (; column > 0 && length < capacity; column--)
    text[length++] = ' ';
  return length;
}

static void indent_line(size_t at, int column) {
  size_t start = line_start(at), end = skip_blanks(start);
  char text[1024];
  size_t length =
      indent_text(column < 0 ? 0 : column, text, sizeof(text));
  if (end - start == length) {
    size_t old_length;
    char *old = copy_text(start, end, &old_length);
    bool same = memcmp(old, text, length) == 0;
    free(old);
    if (same)
      return;
  }
  replace(start, end, text, length);
}

static Lisp current_indentation(void) {
  return lisp_from_int(indentation(current_buffer->pt));
}

static Lisp indent_line_to(Lisp column) {
  indent_line(current_buffer->pt, number(column, 0));
  set_point(skip_blanks(line_start(current_buffer->pt)));
  return LISP_NIL;
}

static Lisp indent_to(Lisp column_value, Lisp minimum) {
  int from = column_at(current_buffer->pt);
  int column = number(column_value, 0), least = from + number(minimum, 0);
  if (column < least)
    column = least;
  char text[1024];
  int tab = buffer_tab_width(), at = from;
  size_t length = 0;
  if (lisp_get_bool("indent-tabs-mode", false))
    while (at / tab < column / tab && length < sizeof(text)) {
      text[length++] = '\t';
      at = (at / tab + 1) * tab;
    }
  while (at++ < column && length < sizeof(text))
    text[length++] = ' ';
  set_point(current_buffer->pt +
            replace(current_buffer->pt, current_buffer->pt, text, length));
  return lisp_from_int(column);
}

static Lisp move_to_column(Lisp column_value, Lisp force) {
  int wanted = number(column_value, 0);
  if (wanted < 0)
    wanted = 0;
  size_t reached = 0;
  set_point(position_at_column(line_start(current_buffer->pt), (size_t)wanted,
                               &reached));
  if (given(force) && reached > (size_t)wanted &&
      char_at(current_buffer->pt - 1) == '\t') {
    /* Make the tab that crosses the column spaces. */
    size_t tab = current_buffer->pt - 1;
    set_point(tab);
    size_t spaces = reached - current_column();
    char text[1000];
    memset(text, ' ', sizeof(text));
    replace(tab, tab + 1, text, spaces < sizeof(text) ? spaces : sizeof(text));
    set_point(position_at_column(line_start(tab), (size_t)wanted, &reached));
  } else if (reached < (size_t)wanted && lisp_is_eq(force, LISP_T)) {
    Lisp ignored = indent_to(column_value, NULL);
    lisp_drop(&ignored);
    reached = (size_t)wanted;
  }
  update_goal_column();
  return lisp_from_size_t(reached);
}

static Lisp indent_rigidly(Lisp start_value, Lisp end_value, Lisp count) {
  Range r = range("indent-rigidly", start_value, end_value);
  int by = given(count) ? number(count, 1) : get_prefix_arg();
  size_t line = line_index_at_pos(current_buffer, r.start);
  if (line_start_for_line(current_buffer, line) < r.start)
    line++;
  buffer_edit_transaction_begin(current_buffer);
  size_t end = r.end;
  for (; line < buffer_line_count(current_buffer); line++) {
    size_t at = line_start_for_line(current_buffer, line);
    if (at >= end)
      break;
    size_t before = text_end(), text = skip_blanks(at);
    if (text == text_end() || char_at(text) == '\n')
      erase(at, text);
    else
      indent_line(at, indentation(at) + by);
    end = end + text_end() - before;
  }
  buffer_edit_transaction_end(current_buffer);
  return LISP_NIL;
}

/* Indent to under the next word of the previous line that has any text. */
static Lisp indent_relative(void) {
  size_t point = current_buffer->pt, start = line_start(point);
  int column = column_at(point);
  size_t above = start;
  while (above > 0) {
    above = line_start(above - 1);
    if (line_end(above) > above)
      break;
  }
  size_t end = above < start ? line_end(above) : above;
  size_t at = above;
  while (at < end && column_at(at) < column)
    at++;
  while (at < end && !blank(char_at(at)) && column)
    at++;
  at = at < end ? skip_blanks(at) : at;
  int target = at < end ? column_at(at) : (column / buffer_tab_width() + 1) * buffer_tab_width();
  size_t from = skip_blanks_back(point);
  int now = column_at(from);
  char text[1024];
  size_t length = indent_text(target - now, text, sizeof(text));
  set_point(from + replace(from, point, text, length));
  return LISP_NIL;
}

/// Lines and positions

static Lisp forward_line(Lisp count) {
  int64_t n = given(count) ? lisp_c_int(count) : get_prefix_arg();
  size_t point = current_buffer->pt;
  /* Lines of the accessible portion, from 0. */
  int64_t first = (int64_t)line_index_at_pos(current_buffer, text_begin());
  int64_t lines =
      (int64_t)line_index_at_pos(current_buffer, text_end()) - first + 1;
  int64_t target =
      (int64_t)line_index_at_pos(current_buffer, point) - first + n;
  if (target < 0) {
    set_point(text_begin());
    return lisp_from_int(target);
  }
  if (target < lines) {
    set_point(line_start_for_line(current_buffer, (size_t)(first + target)));
    return lisp_from_int(0);
  }
  set_point(text_end());
  bool moved = point < text_end() && char_at(text_end() - 1) != '\n';
  return lisp_from_int(target - (lines - 1) - (moved ? 1 : 0));
}

static Lisp goto_line(Lisp line_value) {
  int line;
  if (given(line_value))
    line = number(line_value, 1);
  else if (prefix_arg_is_number())
    line = get_prefix_arg();
  else {
    char *input = read_from_minibuffer("Goto line: ", NULL, LISP_NIL);
    if (!input)
      return LISP_NIL;
    char *end;
    line = (int)strtol(input, &end, 10);
    bool valid = end != input;
    free(input);
    if (!valid) {
      message("Please enter a number");
      return LISP_NIL;
    }
  }
  size_t lines = buffer_line_count(current_buffer);
  if (!current_buffer->region.active)
    current_buffer->region.mark = (ssize_t)current_buffer->pt;
  set_point(line <= 1            ? 0
            : (size_t)line > lines ? text_end()
                                   : line_start_for_line(current_buffer,
                                                         (size_t)line - 1));
  update_goal_column();
  return LISP_NIL;
}

static Lisp buffer_string(void) {
  size_t length;
  char *text = copy_text(text_begin(), text_end(), &length);
  Lisp string = lisp_string_n(text, length);
  free(text);
  return string;
}

static Lisp delete_and_extract_region(Lisp start, Lisp end) {
  Range r = range("delete-and-extract-region", start, end);
  size_t length;
  char *text = copy_text(r.start, r.end, &length);
  Lisp string = lisp_string_n(text, length);
  free(text);
  delete_region_range(r.start, r.end);
  return string;
}

static Lisp erase_buffer(void) {
  widen(current_buffer);
  erase(0, text_end());
  set_point(0);
  return LISP_NIL;
}

static Buffer *buffer_called(const char *who, Lisp value) {
  Buffer *buffer = lisp_is_string(value) ? get_buffer(lisp_c_string(value))
                                         : lisp_to_buffer(value);
  if (!buffer)
    lisp_errorf(who, "Nonexistent buffer: %s",
                lisp_is_string(value) ? lisp_c_string(value) : "?");
  return buffer;
}

static Lisp insert_buffer_substring(Lisp from, Lisp start, Lisp end) {
  Buffer *buffer = buffer_called("insert-buffer-substring", from);
  Buffer *here = current_buffer;
  current_buffer = buffer;
  size_t first = given(start) ? (size_t)lisp_c_int(start) : 0;
  size_t last = given(end) ? (size_t)lisp_c_int(end) : text_end();
  if (last > text_end())
    last = text_end();
  size_t length = 0;
  char *text = first <= last ? copy_text(first, last, &length) : NULL;
  current_buffer = here;
  if (text)
    set_point(here->pt + replace(here->pt, here->pt, text, length));
  free(text);
  return LISP_NIL;
}

static size_t newlines_between(size_t start, size_t end) {
  return line_index_at_pos(current_buffer, end) -
         line_index_at_pos(current_buffer, start);
}

static size_t lines_in(Range r) {
  bool partial = r.end > r.start && char_at(r.end - 1) != '\n';
  return newlines_between(r.start, r.end) + (partial ? 1 : 0);
}

static size_t words_in(Range r) {
  size_t words = 0;
  bool in_word = false;
  rope_iter_t iterator;
  rope_iter_init(&iterator, current_buffer->rope, r.start);
  uint32_t c;
  for (size_t at = r.start; at < r.end && rope_iter_next_char(&iterator, &c);
       at++) {
    bool word = isWordChar(c);
    words += word && !in_word;
    in_word = word;
  }
  rope_iter_destroy(&iterator);
  return words;
}

static Lisp lisp_count_lines(Lisp start, Lisp end) {
  return lisp_from_size_t(lines_in(range("count-lines", start, end)));
}

static Lisp count_words(Lisp start, Lisp end) {
  if (given(start))
    return lisp_from_size_t(words_in(range("count-words", start, end)));
  Range r = {0, text_end()};
  if (current_buffer->region.active)
    region_bounds(&r.start, &r.end);
  size_t lines = lines_in(r), words = words_in(r), count = r.end - r.start;
  message("%s has %zu line%s, %zu word%s, and %zu character%s",
          current_buffer->region.active ? "Region" : "Buffer", lines,
          lines == 1 ? "" : "s", words, words == 1 ? "" : "s", count,
          count == 1 ? "" : "s");
  return LISP_NIL;
}

static Lisp what_cursor_position(void) {
  size_t point = current_buffer->pt, end = text_end();
  int percent = end ? (int)(point * 100 / end) : 0, column = column_at(point);
  if (point == end) {
    message("point=%zu of %zu (EOB) column=%d", point, end, column);
    return LISP_NIL;
  }
  uint32_t c = char_at(point);
  char shown[16] = "";
  if (c < 32 || c == 127)
    snprintf(shown, sizeof(shown), "%s",
             c == '\n'   ? "C-j"
             : c == '\t' ? "TAB"
             : c == 127  ? "DEL"
                         : (char[]){'C', '-', (char)(c + 96), '\0'});
  else if (c == ' ')
    strcpy(shown, "SPC");
  else
    shown[utf8_encode(c, shown)] = '\0';
  message("Char: %s (%u, #o%o, #x%x) point=%zu of %zu (%d%%) column=%d", shown,
          c, c, c, point, end, percent, column);
  return LISP_NIL;
}

static Lisp bol(void) {
  return lisp_from_bool(current_buffer->pt == line_start(current_buffer->pt));
}
static Lisp eol(void) {
  return lisp_from_bool(current_buffer->pt == line_end(current_buffer->pt));
}
static Lisp bob(void) { return lisp_from_bool(current_buffer->pt <= buffer_begin(current_buffer)); }
static Lisp eob(void) {
  return lisp_from_bool(current_buffer->pt == text_end());
}

static Lisp following_char(void) {
  return lisp_from_int(
      current_buffer->pt < text_end() ? char_at(current_buffer->pt) : 0);
}
static Lisp preceding_char(void) {
  return lisp_from_int(current_buffer->pt ? char_at(current_buffer->pt - 1)
                                          : 0);
}

/// Mark


static Lisp region_active(void) {
  return lisp_from_bool(current_buffer->region.active &&
                        current_buffer->region.mark >= 0);
}

static Lisp use_region(void) {
  return lisp_from_bool(current_buffer->region.active &&
                        current_buffer->region.mark >= 0 &&
                        (size_t)current_buffer->region.mark !=
                            current_buffer->pt);
}

static Lisp mark_whole_buffer(void) {
  push_mark(current_buffer->pt, true, false);
  push_mark(text_end(), true, true);
  set_point(0);
  return LISP_NIL;
}

static Lisp mark_word(Lisp count) {
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  bool extend = current_buffer->region.active &&
                lisp_is_proc_named(last_command, "mark-word");
  size_t at = extend ? (size_t)current_buffer->region.mark : current_buffer->pt;
  for (; n > 0; n--)
    at = end_of_word(current_buffer, at);
  for (; n < 0; n++)
    at = beginning_of_word(current_buffer, at);
  if (extend)
    put_mark(at, true);
  else
    push_mark(at, false, true);
  return LISP_NIL;
}

static bool empty_line(size_t start) {
  size_t text = skip_blanks(start);
  return text == text_end() || char_at(text) == '\n';
}

/* The paragraph at or after AT: from the empty line before it, if any. */
static Range paragraph_at(size_t at) {
  size_t start = line_start(at);
  while (start < text_end() && empty_line(start))
    start = next_line_start(start);
  size_t end = start;
  while (start > text_begin() && !empty_line(line_start(start - 1)))
    start = line_start(start - 1);
  while (end < text_end() && !empty_line(end))
    end = next_line_start(end);
  return (Range){start, end};
}

static Lisp mark_paragraph(Lisp count_value, Lisp extend) {
  bool counted = given(count_value);
  int count = counted ? number(count_value, 1) : 1;
  if (count == 0)
    lisp_errorf("mark-paragraph", "Cannot mark zero paragraphs");
  if (given(extend) && current_buffer->region.mark >= 0 &&
      (current_buffer->region.active ||
       lisp_is_proc_named(last_command, "mark-paragraph"))) {
    size_t mark = (size_t)current_buffer->region.mark;
    if (!counted && mark < current_buffer->pt)
      count = -1;
    put_mark(paragraphs_from(mark, count), true);
    return LISP_NIL;
  }
  size_t end = paragraphs_from(current_buffer->pt, count);
  push_mark(end, false, true);
  set_point(paragraphs_from(end, -count));
  return LISP_NIL;
}

/// Case

typedef enum { UPCASE, DOWNCASE, CAPITALIZE } Case;

static void change_case(Range r, Case how) {
  if (r.start == r.end)
    return;
  size_t length;
  char *text = copy_text(r.start, r.end, &length);
  Text out = {0};
  put(&out, "", 0);
  bool in_word = false;
  for (size_t at = 0; at < length;) {
    size_t width;
    uint32_t c = utf8_decode(text + at, length - at, &width);
    at += width ? width : 1;
    bool upper = how == UPCASE || (how == CAPITALIZE && !in_word);
    in_word = isWordChar(c);
    c = (uint32_t)(upper ? towupper((wint_t)c) : towlower((wint_t)c));
    char encoded[8];
    put(&out, encoded, utf8_encode(c, encoded));
  }
  bool same = out.length == length && memcmp(out.text, text, length) == 0;
  bool changed =
      same || buffer_edit_replace(current_buffer, r.start, r.end - r.start,
                                  out.text, out.length,
                                  EDIT_FLAGS | BUFFER_EDIT_PRESERVE_PROPERTIES,
                                  NULL, NULL);
  free(text);
  free(out.text);
  if (!changed)
    lisp_throw("buffer-read-only", LISP_NIL);
}

static Lisp upcase_region(Lisp start, Lisp end) {
  change_case(range("upcase-region", start, end), UPCASE);
  return LISP_NIL;
}
static Lisp downcase_region(Lisp start, Lisp end) {
  change_case(range("downcase-region", start, end), DOWNCASE);
  return LISP_NIL;
}
static Lisp capitalize_region(Lisp start, Lisp end) {
  change_case(range("capitalize-region", start, end), CAPITALIZE);
  return LISP_NIL;
}

/// Reordering lines

typedef struct {
  const char *text;
  size_t length, index;
} Line;

static int compare_lines(const void *a, const void *b) {
  const Line *one = a, *other = b;
  size_t shorter =
      one->length < other->length ? one->length : other->length;
  int order = memcmp(one->text, other->text, shorter);
  if (!order)
    order = (one->length > other->length) - (one->length < other->length);
  return order ? order
               : (one->index > other->index) - (one->index < other->index);
}

typedef enum { SORT, SORT_REVERSED, REVERSE, UNIQUE } LineOrder;

/* Rearrange the lines of R; how many are gone. */
static size_t rearrange_lines(Range r, LineOrder order) {
  r.start = line_start(r.start);
  if (r.end > r.start && char_at(r.end - 1) == '\n')
    r.end--;
  else
    r.end = line_end(r.end);
  size_t length;
  char *text = copy_text(r.start, r.end, &length);
  Line *lines = NULL;
  size_t count = 0, capacity = 0;
  for (size_t at = 0; at <= length;) {
    const char *newline = memchr(text + at, '\n', length - at);
    size_t end = newline ? (size_t)(newline - text) : length;
    if (count == capacity) {
      capacity = capacity ? capacity * 2 : 64;
      lines = realloc(lines, capacity * sizeof(*lines));
    }
    lines[count] = (Line){text + at, end - at, count};
    count++;
    at = end + 1;
  }
  size_t kept = count;
  if (order == SORT || order == SORT_REVERSED)
    qsort(lines, count, sizeof(*lines), compare_lines);
  if (order == UNIQUE) {
    Line *sorted = malloc(count * sizeof(*sorted));
    bool *gone = calloc(count, sizeof(*gone));
    memcpy(sorted, lines, count * sizeof(*sorted));
    qsort(sorted, count, sizeof(*sorted), compare_lines);
    for (size_t i = 1; i < count; i++)
      gone[sorted[i].index] =
          sorted[i].length == sorted[i - 1].length &&
          memcmp(sorted[i].text, sorted[i - 1].text, sorted[i].length) == 0;
    kept = 0;
    for (size_t i = 0; i < count; i++)
      if (!gone[i])
        lines[kept++] = lines[i];
    free(sorted);
    free(gone);
  }
  Text out = {0};
  put(&out, "", 0);
  bool backward = order == REVERSE || order == SORT_REVERSED;
  for (size_t i = 0; i < kept; i++) {
    const Line *line = &lines[backward ? kept - 1 - i : i];
    if (i)
      put(&out, "\n", 1);
    put(&out, line->text, line->length);
  }
  bool same = out.length == length && memcmp(out.text, text, length) == 0;
  bool changed =
      same || buffer_edit_replace(current_buffer, r.start, r.end - r.start,
                                  out.text, out.length, EDIT_FLAGS, NULL, NULL);
  free(out.text);
  free(lines);
  free(text);
  if (!changed)
    lisp_throw("buffer-read-only", LISP_NIL);
  return count - kept;
}

static Lisp sort_lines(Lisp reversed, Lisp start, Lisp end) {
  rearrange_lines(range("sort-lines", start, end),
                  given(reversed) ? SORT_REVERSED : SORT);
  return LISP_NIL;
}

static Lisp reverse_region(Lisp start, Lisp end) {
  rearrange_lines(range("reverse-region", start, end), REVERSE);
  return LISP_NIL;
}

static Lisp delete_duplicate_lines(Lisp start, Lisp end) {
  size_t gone =
      rearrange_lines(range("delete-duplicate-lines", start, end), UNIQUE);
  message("Deleted %zu duplicate line%s", gone, gone == 1 ? "" : "s");
  return lisp_from_size_t(gone);
}

/// Filling

static int fill_column(void) {
  Lisp value = buffer_local_value(lisp_symbol("fill-column"), current_buffer);
  return lisp_is_int(value) && lisp_c_int(value) > 0 ? (int)lisp_c_int(value)
                                                     : 70;
}

/* Text for a comment in this buffer, "" if its mode has none.  Owned. */
static char *comment_text(const char *name) {
  Lisp value = buffer_local_value(lisp_symbol(name), current_buffer);
  return strdup(lisp_is_string(value) ? lisp_c_string(value) : "");
}

/* What every line of the comment at START begins with, such as "  // ". */
static size_t line_prefix_end(size_t start) {
  size_t at = skip_blanks(start), end = line_end(start);
  char *comment = comment_text("comment-start");
  size_t length = strlen(comment);
  while (length > 0 && comment[length - 1] == ' ')
    length--;
  bool matches = length > 0;
  for (size_t i = 0; matches && i < length; i++)
    matches = at + i < end && char_at(at + i) == (unsigned char)comment[i];
  if (matches) {
    uint32_t last = (unsigned char)comment[length - 1];
    at += length;
    while (at < end && char_at(at) == last)
      at++;
    at = skip_blanks(at);
  }
  free(comment);
  return at < end ? at : end;
}

static void fill(Range r) {
  while (r.end > r.start && char_at(r.end - 1) == '\n')
    r.end--;
  if (r.start >= r.end)
    return;
  size_t prefix_end = line_prefix_end(r.start);
  bool comment = prefix_end > skip_blanks(r.start);
  size_t prefix_length, second_length = 0;
  char *prefix = copy_text(r.start, prefix_end, &prefix_length);
  char *second = strdup(prefix);
  second_length = prefix_length;
  size_t next = next_line_start(r.start);
  if (!comment && next < r.end) { /* Indented like the second line */
    free(second);
    second = copy_text(next, skip_blanks(next), &second_length);
  }
  int limit = fill_column(), column = 0;
  int second_width = 0, tab = buffer_tab_width();
  for (size_t i = 0; i < second_length; i++)
    if ((second[i] & 0xC0) != 0x80)
      second_width = second[i] == '\t'
                         ? second_width + tab - second_width % tab
                         : second_width + 1;
  Text out = {0};
  put(&out, prefix, prefix_length);
  column = column_at(prefix_end);
  bool first = true, sentence = false;
  bool two_spaces = lisp_get_bool("sentence-end-double-space", true);
  for (size_t line = r.start; line < r.end; line = next_line_start(line)) {
    size_t at = line == r.start || comment ? line_prefix_end(line)
                                           : skip_blanks(line);
    size_t end = line_end(line) < r.end ? line_end(line) : r.end;
    size_t gap = 1;
    while (at < end) {
      size_t word_end = at;
      int width = 0;
      for (; word_end < end && !blank(char_at(word_end)); word_end++) {
        int one = wcwidth((wchar_t)char_at(word_end));
        width += one > 0 ? one : 0;
      }
      size_t length;
      char *word = copy_text(at, word_end, &length);
      if (gap == 1 && sentence && two_spaces)
        gap = 2; /* A line that ends a sentence */
      if (!first && column + (int)gap + width > limit) {
        put(&out, "\n", 1);
        put(&out, second, second_length);
        column = second_width;
      } else if (!first) {
        for (size_t i = 0; i < gap; i++)
          put(&out, " ", 1);
        column += (int)gap;
      }
      put(&out, word, length);
      column += width;
      first = false;
      size_t last = length;
      while (last > 0 && strchr("\"')]}", word[last - 1]))
        last--;
      sentence = last > 0 && strchr(".?!", word[last - 1]);
      free(word);
      size_t next_word = skip_blanks(word_end);
      gap = next_word - word_end;
      if (gap > 2 || (gap == 2 && !sentence))
        gap = gap > 2 && sentence ? 2 : 1;
      if (gap == 1 && next_word < end)
        sentence = false; /* As it was written: an abbreviation */
      at = next_word;
    }
  }
  size_t length;
  char *old = copy_text(r.start, r.end, &length);
  bool same = length == out.length && memcmp(old, out.text, length) == 0;
  /* Keep point at the same word: count what is not white space before it. */
  size_t point = current_buffer->pt, ink = 0;
  bool inside = point > r.start && point < r.end;
  for (size_t i = r.start; inside && i < point; i++)
    ink += !iswspace((wint_t)char_at(i));
  bool changed =
      same || buffer_edit_replace(current_buffer, r.start, r.end - r.start,
                                  out.text, out.length, EDIT_FLAGS, NULL, NULL);
  if (inside && changed && !same && !comment) {
    size_t at = r.start;
    for (; ink > 0 && at < text_end(); at++)
      ink -= !iswspace((wint_t)char_at(at));
    set_point(at);
  }
  free(old);
  free(out.text);
  free(prefix);
  free(second);
  if (!changed)
    lisp_throw("buffer-read-only", LISP_NIL);
}

static Lisp fill_region(Lisp start, Lisp end) {
  Range r = range("fill-region", start, end);
  size_t at = r.end;
  buffer_edit_transaction_begin(current_buffer);
  /* From the end, so that the positions before stay right. */
  while (at > r.start) {
    size_t line = line_start(at - 1);
    if (empty_line(line)) {
      at = line;
      continue;
    }
    size_t first = line;
    while (first > r.start && first > text_begin() && !empty_line(line_start(first - 1)))
      first = line_start(first - 1);
    fill((Range){first > r.start ? first : r.start, at});
    at = first;
  }
  buffer_edit_transaction_end(current_buffer);
  return LISP_NIL;
}

static Lisp fill_paragraph(void) {
  if (current_buffer->region.active) {
    size_t start, end;
    region_bounds(&start, &end);
    Lisp from = lisp_from_size_t(start), to = lisp_from_size_t(end);
    fill_region(from, to);
    lisp_drop(&from);
    lisp_drop(&to);
    return LISP_NIL;
  }
  Range r = paragraph_at(current_buffer->pt);
  /* In code, only the comment that point is in. */
  size_t line = line_start(current_buffer->pt);
  char *comment = comment_text("comment-start");
  bool commented = line_prefix_end(line) > skip_blanks(line);
  if (*comment) {
    if (commented) {
      size_t first = line, last = line_end(line);
#define COMMENTED(at) (line_prefix_end(at) > skip_blanks(at) && line_prefix_end(at) < line_end(at))
      while (first > r.start && COMMENTED(line_start(first - 1)))
        first = line_start(first - 1);
      while (last + 1 < r.end && COMMENTED(last + 1))
        last = line_end(last + 1);
#undef COMMENTED
      r = (Range){first, last};
    } else
      r.end = r.start; /* Never code */
  }
  free(comment);
  fill(r);
  return LISP_NIL;
}

/// Comments

typedef struct {
  char *start, *end;
  size_t start_length; /* Without the space after it */
} Comment;

static Comment comment_syntax(void) {
  Comment c = {comment_text("comment-start"), comment_text("comment-end"), 0};
  c.start_length = strlen(c.start);
  while (c.start_length > 0 && c.start[c.start_length - 1] == ' ')
    c.start_length--;
  if (!c.start_length) {
    free(c.start);
    free(c.end);
    lisp_errorf("comment-dwim", "No comment syntax is defined.  Use: M-x "
                                "set-variable comment-start");
  }
  return c;
}

static void comment_free(Comment *c) {
  free(c->start);
  free(c->end);
}

static bool text_at(size_t at, const char *text, size_t length) {
  for (size_t i = 0; i < length; i++)
    if (at + i >= text_end() || char_at(at + i) != (unsigned char)text[i])
      return false;
  return true;
}

static size_t line_of(size_t at) {
  return line_index_at_pos(current_buffer, at);
}

/* The first and last line that R covers any text of. */
static void lines_of(Range r, size_t *first, size_t *last) {
  *first = line_of(r.start);
  *last = line_of(r.end);
  if (*last > *first && r.end == line_start(r.end))
    --*last;
}

static bool all_commented(const Comment *c, size_t first, size_t last) {
  bool any = false;
  for (size_t line = first; line <= last; line++) {
    size_t at = line_start_for_line(current_buffer, line);
    if (empty_line(at))
      continue;
    any = true;
    if (!text_at(skip_blanks(at), c->start, c->start_length))
      return false;
  }
  return any;
}

static void comment_lines(const Comment *c, size_t first, size_t last) {
  int least = -1;
  for (size_t line = first; line <= last; line++) {
    size_t at = line_start_for_line(current_buffer, line);
    int column = indentation(at);
    if (!empty_line(at) && (least < 0 || column < least))
      least = column;
  }
  /* A comment sign of one character is doubled for whole lines in Lisp. */
  Text start = {0};
  int copies = c->start_length == 1 && *c->start == ';' ? 2 : 1;
  for (int i = 0; i < copies; i++)
    put(&start, c->start, c->start_length);
  put(&start, " ", 1);
  for (size_t line = first; line <= last && least >= 0; line++) {
    size_t at = line_start_for_line(current_buffer, line);
    if (empty_line(at))
      continue;
    if (*c->end) {
      size_t end = line_end(at);
      if (*c->end != ' ')
        end += replace(end, end, " ", 1);
      replace(end, end, c->end, strlen(c->end));
    }
    while (column_at(at) < least)
      at++;
    replace(at, at, start.text, start.length);
  }
  free(start.text);
}

static void uncomment_lines(const Comment *c, size_t first, size_t last) {
  for (size_t line = first; line <= last; line++) {
    size_t start = line_start_for_line(current_buffer, line);
    size_t at = skip_blanks(start), end = at;
    if (!text_at(at, c->start, c->start_length))
      continue;
    size_t ending = strlen(c->end);
    while (ending > 0 && c->end[0] == ' ' && ending > 1)
      break;
    const char *close = c->end;
    while (*close == ' ')
      close++;
    size_t close_length = strlen(close);
    if (close_length) {
      size_t stop = skip_blanks_back(line_end(at));
      if (stop >= at + close_length &&
          text_at(stop - close_length, close, close_length)) {
        size_t from = stop - close_length;
        if (from > at && char_at(from - 1) == ' ')
          from--;
        erase(from, stop);
      }
    }
    end += c->start_length;
    uint32_t sign = (unsigned char)c->start[c->start_length - 1];
    while (end < line_end(at) && char_at(end) == sign)
      end++;
    if (end < line_end(at) && char_at(end) == ' ')
      end++;
    erase(at, end);
  }
}

static void comment_or_uncomment(Range r, int force) {
  Comment c = comment_syntax();
  size_t first, last;
  lines_of(r, &first, &last);
  bool uncomment = force ? force < 0 : all_commented(&c, first, last);
  buffer_edit_transaction_begin(current_buffer);
  (uncomment ? uncomment_lines : comment_lines)(&c, first, last);
  buffer_edit_transaction_end(current_buffer);
  comment_free(&c);
}

static Lisp comment_region(Lisp start, Lisp end, Lisp argument) {
  comment_or_uncomment(range("comment-region", start, end),
                       lisp_is_cons(argument) ? -1 : 1);
  return LISP_NIL;
}

static Lisp uncomment_region(Lisp start, Lisp end) {
  comment_or_uncomment(range("uncomment-region", start, end), -1);
  return LISP_NIL;
}

static Lisp comment_or_uncomment_region(Lisp start, Lisp end) {
  comment_or_uncomment(range("comment-or-uncomment-region", start, end), 0);
  return LISP_NIL;
}

static Lisp comment_line(Lisp count) {
  int n = given(count) ? number(count, 1) : get_prefix_arg();
  if (current_buffer->region.active) {
    Range r;
    region_bounds(&r.start, &r.end);
    comment_or_uncomment(r, 0);
    return LISP_NIL;
  }
  size_t start = line_start(current_buffer->pt), end = start;
  for (; n > 0; n--)
    end = next_line_start(end);
  for (; n < 0; n++)
    start = start > 0 ? line_start(start - 1) : 0;
  size_t line = line_of(end), last = buffer_line_count(current_buffer) - 1;
  comment_or_uncomment((Range){start, end}, 0);
  set_point(line > last ? text_end()
                        : line_start_for_line(current_buffer, line));
  return LISP_NIL;
}

static Lisp comment_dwim(Lisp argument) {
  (void)argument;
  if (current_buffer->region.active) {
    Range r;
    region_bounds(&r.start, &r.end);
    comment_or_uncomment(r, 0);
    return LISP_NIL;
  }
  Comment c = comment_syntax();
  size_t start = line_start(current_buffer->pt), end = line_end(start);
  for (size_t at = start; at < end; at++)
    if (text_at(at, c.start, c.start_length)) { /* There is one: go there */
      at += c.start_length;
      set_point(at < end && char_at(at) == ' ' ? at + 1 : at);
      comment_free(&c);
      return LISP_NIL;
    }
  buffer_edit_transaction_begin(current_buffer);
  size_t at = skip_blanks_back(end);
  erase(at, end);
  if (at > start) { /* After the code, at `comment-column' */
    int column = lisp_get_int("comment-column", 32), now = column_at(at);
    set_point(at);
    Lisp target = lisp_from_int(now + 1 > column ? now + 1 : column);
    Lisp ignored = indent_to(target, NULL);
    lisp_drop(&target);
    lisp_drop(&ignored);
    at = current_buffer->pt;
  } else
    at = end;
  at += replace(at, at, c.start, strlen(c.start));
  if (*c.end) {
    if (*c.end != ' ')
      replace(at, at, " ", 1);
    size_t close = at + (*c.end != ' ');
    replace(close, close, c.end, strlen(c.end));
  }
  set_point(at);
  buffer_edit_transaction_end(current_buffer);
  comment_free(&c);
  return LISP_NIL;
}

/// Expanding abbreviations

/* `dabbrev-expand': complete the word before point like others nearby. */
static struct {
  Buffer *buffer;
  size_t start, prefix_length; /* The word and what was typed of it */
  char *prefix;
  char **tried;
  size_t tried_count;
  size_t end;
} dabbrev;

static bool part_of_symbol(uint32_t c) {
  return isWordChar(c) || c == '_' || c == '-';
}

static bool dabbrev_tried(const char *word) {
  for (size_t i = 0; i < dabbrev.tried_count; i++)
    if (strcmp(dabbrev.tried[i], word) == 0)
      return true;
  return false;
}

/* An expansion in BUFFER that wasn't tried yet: the nearest before AT, else
 * after it. */
static char *dabbrev_find(Buffer *buffer, size_t at) {
  Buffer *here = current_buffer;
  current_buffer = buffer;
  size_t length, prefix_bytes = strlen(dabbrev.prefix);
  char *text = copy_text(0, text_end(), &length);
  size_t middle = rope_char_to_byte(buffer->rope, at);
  current_buffer = here;
  char *found = NULL;
  for (int pass = 0; pass < 2 && !found; pass++) {
    const char *from = pass ? text + middle : text;
    const char *stop = pass ? text + length : text + middle;
    for (const char *hit = from;
         (hit = strstr(hit, dabbrev.prefix)) && hit < stop; hit++) {
      bool inside = hit > text && part_of_symbol((unsigned char)hit[-1]);
      const char *end = hit + prefix_bytes;
      while (part_of_symbol((unsigned char)*end) || (*end & 0x80))
        end++;
      if (inside || end == hit + prefix_bytes)
        continue;
      char *word = strndup(hit, (size_t)(end - hit));
      if (dabbrev_tried(word)) {
        free(word);
        continue;
      }
      free(found);
      found = word;
      if (pass)
        break;
    }
  }
  free(text);
  return found;
}

/* The next expansion: in this buffer, else in the others. */
static char *dabbrev_next(void) {
  char *word = dabbrev_find(current_buffer, dabbrev.start);
  for (Buffer *other = all_buffers; !word && other;) {
    if (other != current_buffer && strncmp(other->name, " ", 1) != 0)
      word = dabbrev_find(other, 0);
    other = other->next;
    if (other == all_buffers)
      break;
  }
  return word;
}

static void dabbrev_forget_tried(void) {
  for (size_t i = 0; i < dabbrev.tried_count; i++)
    free(dabbrev.tried[i]);
  dabbrev.tried_count = 0;
}

static void user_error(const char *format, ...) {
  char text[512];
  va_list arguments;
  va_start(arguments, format);
  vsnprintf(text, sizeof(text), format, arguments);
  va_end(arguments);
  lisp_throw("user-error", lisp_list_1(lisp_string(text)));
}

static Lisp dabbrev_expand(Lisp argument) {
  (void)argument;
  bool again = lisp_is_proc_named(last_command, "dabbrev-expand") &&
               dabbrev.buffer == current_buffer && dabbrev.prefix &&
               dabbrev.end == current_buffer->pt;
  if (!again) {
    size_t start = current_buffer->pt;
    while (start > text_begin() && part_of_symbol(char_at(start - 1)))
      start--;
    if (start == current_buffer->pt)
      user_error("No possible abbreviation preceding point");
    dabbrev_forget_tried();
    free(dabbrev.prefix);
    size_t length;
    dabbrev.prefix = copy_text(start, current_buffer->pt, &length);
    dabbrev.buffer = current_buffer;
    dabbrev.start = start;
  }
  char *word = dabbrev_next();
  if (!word && dabbrev.tried_count) {
    /* All were shown: go round to the first again. */
    dabbrev_forget_tried();
    word = dabbrev_next();
  }
  const char *text = word ? word : dabbrev.prefix;
  size_t inserted =
      replace(dabbrev.start, current_buffer->pt, text, strlen(text));
  set_point(dabbrev.end = dabbrev.start + inserted);
  if (!word)
    user_error("No dynamic expansion for `%s' found", dabbrev.prefix);
  dabbrev.tried = realloc(dabbrev.tried, (dabbrev.tried_count + 1) *
                                             sizeof(*dabbrev.tried));
  dabbrev.tried[dabbrev.tried_count++] = word;
  return LISP_NIL;
}

/// Buffers and files

static Lisp rename_buffer(Lisp name, Lisp unique) {
  if (!lisp_is_string(name) || !lisp_string_length(name))
    lisp_errorf("rename-buffer", "Empty string is invalid as a buffer name");
  const char *wanted = lisp_c_string(name);
  Buffer *taken = get_buffer(wanted);
  char *new_name = NULL;
  if (!taken || taken == current_buffer)
    new_name = strdup(wanted);
  else if (!given(unique))
    lisp_errorf("rename-buffer", "Buffer name `%s' is in use", wanted);
  else
    for (int i = 2; !new_name; i++) {
      if (asprintf(&new_name, "%s<%d>", wanted, i) < 0)
        return LISP_NIL;
      if (get_buffer(new_name)) {
        free(new_name);
        new_name = NULL;
      }
    }
  free(current_buffer->name);
  current_buffer->name = new_name;
  force_mode_line_update();
  return lisp_string(new_name);
}

static Lisp bury_buffer(void) {
  Buffer *other = other_buffer();
  if (other && other != current_buffer)
    switch_to_buffer(other);
  return LISP_NIL;
}

static char *expanded(const char *who, Lisp name) {
  if (!lisp_is_string(name))
    lisp_wrong_type_arg(who, 1, name);
  Lisp function = lisp_lookup("expand-file-name", NULL);
  Lisp path = lisp_call_1(function, name);
  char *text = strdup(lisp_is_string(path) ? lisp_c_string(path)
                                           : lisp_c_string(name));
  lisp_drop(&path);
  lisp_drop(&function);
  return text;
}

static void file_error(const char *what, const char *path) {
  char reason[512];
  snprintf(reason, sizeof(reason), "%s", strerror(errno));
  Lisp parts[] = {lisp_string(what), lisp_string(reason), lisp_string(path)};
  Lisp data = lisp_cons(parts[0],
                        lisp_cons(parts[1], lisp_cons(parts[2], LISP_NIL)));
  lisp_throw(errno == ENOENT ? "file-missing" : "file-error", data);
}

static char *read_file(const char *path, size_t *length) {
  FILE *file = fopen(path, "rb");
  struct stat info;
  if (file && fstat(fileno(file), &info) == 0 && S_ISDIR(info.st_mode)) {
    fclose(file);
    file = NULL;
    errno = EISDIR;
  }
  if (!file)
    return NULL;
  Text content = {0};
  put(&content, "", 0);
  char block[65536];
  for (size_t got; (got = fread(block, 1, sizeof(block), file)) > 0;)
    put(&content, block, got);
  fclose(file);
  *length = content.length;
  return content.text;
}

/* Insert the file NAME after point; (PATH CHARACTERS). */
static Lisp insert_file_contents(Lisp name) {
  char *path = expanded("insert-file-contents", name);
  size_t length;
  char *text = read_file(path, &length);
  if (!text)
    file_error("Opening input file", path);
  size_t point = current_buffer->pt;
  size_t inserted = replace(point, point, text, length);
  set_point(point);
  free(text);
  Lisp shown = lisp_string(path), count = lisp_from_size_t(inserted);
  Lisp result = lisp_list_2(shown, count);
  free(path);
  return result;
}

static Lisp insert_file(Lisp name) {
  size_t point = current_buffer->pt, before = text_end();
  Lisp ignored = insert_file_contents(name);
  lisp_drop(&ignored);
  current_buffer->region.mark = (ssize_t)(point + text_end() - before);
  return LISP_NIL;
}

static bool confirmed(const char *question);

static Lisp write_file(Lisp name, Lisp confirm) {
  char *path = expanded("write-file", name);
  struct stat info;
  if (stat(path, &info) == 0 && S_ISDIR(info.st_mode)) {
    const char *base = current_buffer->filename
                           ? strrchr(current_buffer->filename, '/')
                           : NULL;
    char *inside;
    size_t length = strlen(path);
    if (asprintf(&inside, "%s%s%s", path,
                 length && path[length - 1] == '/' ? "" : "/",
                 base ? base + 1 : current_buffer->name) >= 0) {
      free(path);
      path = inside;
    }
  }
  char *old = current_buffer->filename;
  if (confirm && !LISP_UNBOUND_P(confirm) && !lisp_nil_p(confirm) &&
      stat(path, &info) == 0) {
    char question[1024];
    snprintf(question, sizeof question, "File %s exists; overwrite?", path);
    if (!confirmed(question)) {
      free(path);
      lisp_errorf("write-file", "Canceled");
    }
  }
  current_buffer->filename = path;
  current_buffer->file_time = (struct timespec){0};
  current_buffer->backed_up = false;
  char error[512] = "";
  if (!visit_save(current_buffer, error, sizeof(error))) {
    current_buffer->filename = old;
    free(path);
    lisp_errorf("write-file", "%s", error);
  }
  free(old);
  current_buffer->modified = false;
  const char *base = strrchr(path, '/');
  Lisp new_name = lisp_string(base && base[1] ? base + 1 : path);
  Lisp renamed = rename_buffer(new_name, LISP_T);
  lisp_drop(&renamed);
  lisp_drop(&new_name);
  update_vc_mode(current_buffer);
  Lisp set_mode = lisp_lookup("set-auto-mode", NULL);
  if (lisp_is_procedure(set_mode)) {
    Lisp ignored = lisp_call_0(set_mode);
    lisp_drop(&ignored);
  }
  lisp_drop(&set_mode);
  message("Wrote %s", current_buffer->filename);
  return LISP_NIL;
}

static bool confirmed(const char *question) {
  extern bool batch_mode;
  if (batch_mode)
    return false;
  message("%s (y or n) ", question);
  const char *key = read_key();
  message("");
  return strcmp(key, "y") == 0 || strcmp(key, "SPC") == 0;
}

static Lisp revert_buffer(Lisp ignore_auto, Lisp noconfirm) {
  (void)ignore_auto;
  if (!current_buffer->filename)
    lisp_errorf("revert-buffer",
                "Buffer does not seem to be associated with any file");
  char question[1024];
  snprintf(question, sizeof(question), "%s from file %s?",
           current_buffer->modified ? "Discard edits and reread"
                                    : "Revert buffer",
           current_buffer->filename);
  if (!given(noconfirm) && !confirmed(question))
    return LISP_NIL;
  run_hook("before-revert-hook");
  size_t length;
  char *text = read_file(current_buffer->filename, &length);
  if (!text)
    file_error("Opening input file", current_buffer->filename);
  /* Only what differs, so that point and markers elsewhere stay. */
  size_t old_length, end = text_end(), prefix = 0, suffix = 0;
  char *old = copy_text(0, end, &old_length);
  size_t shorter = length < old_length ? length : old_length;
  while (prefix < shorter && text[prefix] == old[prefix])
    prefix++;
  while (prefix > 0 && prefix < length && (text[prefix] & 0xC0) == 0x80)
    prefix--;
  while (suffix < shorter - prefix &&
         text[length - 1 - suffix] == old[old_length - 1 - suffix])
    suffix++;
  while (suffix > 0 && (text[length - suffix] & 0xC0) == 0x80)
    suffix--;
  size_t from = lisp_string_characters(old, prefix);
  size_t to = end - lisp_string_characters(old + old_length - suffix, suffix);
  bool read_only = current_buffer->read_only;
  current_buffer->read_only = false;
  replace(from, to, text + prefix, length - prefix - suffix);
  current_buffer->read_only = read_only;
  current_buffer->modified = false;
  visit_note_file_time(current_buffer);
  free(old);
  free(text);
  run_hook("after-revert-hook");
  message("Reverted buffer from %s", current_buffer->filename);
  return LISP_T;
}

static Lisp save_some_buffers(Lisp all) {
  Buffer *here = current_buffer;
  int saved = 0;
  for (Buffer *buffer = all_buffers; buffer;) {
    if (buffer->filename && buffer->modified) {
      char question[1024], error[512] = "";
      snprintf(question, sizeof(question), "Save file %s?", buffer->filename);
      if (given(all) || confirmed(question)) {
        if (!visit_save(buffer, error, sizeof(error)))
          lisp_errorf("save-some-buffers", "%s", error);
        saved++;
      }
    }
    buffer = buffer->next;
    if (buffer == all_buffers)
      break;
  }
  current_buffer = here;
  message(saved ? "Saved %d file%s" : "(No files need saving)", saved,
          saved == 1 ? "" : "s");
  return LISP_NIL;
}

static Lisp delete_file(Lisp name) {
  char *path = expanded("delete-file", name);
  if (unlink(path) != 0 && errno != ENOENT)
    file_error("Removing old name", path);
  free(path);
  return LISP_NIL;
}

static Lisp rename_file(Lisp from, Lisp to, Lisp replace_existing) {
  char *old = expanded("rename-file", from), *new = expanded("rename-file", to);
  if (!given(replace_existing) && access(new, F_OK) == 0) {
    errno = EEXIST;
    file_error("File already exists", new);
  }
  if (rename(old, new) != 0)
    file_error("Renaming", old);
  free(old);
  free(new);
  return LISP_NIL;
}

static Lisp make_directory(Lisp name, Lisp parents) {
  char *path = expanded("make-directory", name);
  if (given(parents))
    fileio_make_parents(path);
  struct stat info;
  if (mkdir(path, 0777) != 0 &&
      !(given(parents) && stat(path, &info) == 0 && S_ISDIR(info.st_mode)))
    file_error("Creating directory", path);
  free(path);
  return LISP_NIL;
}

static int remove_entry(const char *path, const struct stat *info, int type,
                        struct FTW *position) {
  (void)info;
  (void)type;
  (void)position;
  return remove(path);
}

static Lisp delete_directory(Lisp name, Lisp recursive) {
  char *path = expanded("delete-directory", name);
  struct stat info;
  /* A link to a directory is not one, and links inside are not followed. */
  for (size_t end = strlen(path); end > 1 && path[end - 1] == '/';)
    path[--end] = '\0';
  if (lstat(path, &info) == 0 && !S_ISDIR(info.st_mode)) {
    errno = ENOTDIR;
    file_error("Removing directory", path);
  }
  if (given(recursive) ? nftw(path, remove_entry, 32, FTW_DEPTH | FTW_PHYS)
                       : rmdir(path))
    file_error("Removing directory", path);
  free(path);
  return LISP_NIL;
}

static Lisp file_exists(Lisp name) {
  char *path = expanded("file-exists-p", name);
  bool exists = access(path, F_OK) == 0;
  free(path);
  return lisp_from_bool(exists);
}

/// Bindings

void init_editing_bindings(void) {
#define FN(f) (Lisp(*)()) f
  static const struct {
    const char *name;
    int required, optional;
    Lisp (*function)();
    const char *interactive, *documentation;
  } functions[] = {
      {"current-kill", 1, 1, FN(lisp_current_kill), NULL, NULL},
      {"kill-new", 1, 1, FN(kill_new), NULL, NULL},
      {"kill-append", 2, 0, FN(kill_append), NULL, NULL},
      {"yank-pop", 0, 1, FN(yank_pop), "",
       "Replace just-yanked stretch of killed text with a different stretch.\n"
       "After any other command, choose one from the kill ring."},
      {"kill-whole-line", 0, 1, FN(kill_whole_line), "",
       "Kill current line, with its newline."},
      {"zap-to-char", 0, 2, FN(zap_to_char), "",
       "Kill up to and including ARGth occurrence of CHAR."},
      {"delete-indentation", 0, 1, FN(delete_indentation), "P",
       "Join this line to previous and fix up whitespace at join.\nWith a prefix "
       "argument, join the following line to this one; with an active region, "
       "all its lines."},
      {"join-line", 0, 1, FN(delete_indentation), "P",
       "Join this line to previous and fix up whitespace at join.\nWith a prefix "
       "argument, join the following line to this one; with an active region, "
       "all its lines."},
      {"delete-horizontal-space", 0, 1, FN(delete_horizontal_space), "",
       "Delete all spaces and tabs around point."},
      {"just-one-space", 0, 1, FN(just_one_space), "",
       "Delete all spaces and tabs around point, leaving one space (or N "
       "spaces)."},
      {"delete-trailing-whitespace", 0, 2, FN(delete_trailing_whitespace), "",
       "Delete trailing whitespace in the buffer, or in the region if it is "
       "active."},
      {"current-indentation", 0, 0, FN(current_indentation), NULL, NULL},
      {"indent-line-to", 1, 0, FN(indent_line_to), NULL, NULL},
      {"indent-to", 1, 1, FN(indent_to), "nIndent to column: ",
       "Indent from point with tabs and spaces until COLUMN is reached."},
      {"indent-relative", 0, 0, FN(indent_relative), "",
       "Space out to under next indent point in previous nonblank line."},
      {"indent-rigidly", 3, 0, FN(indent_rigidly), "rp",
       "Indent all lines starting in the region sideways by ARG columns."},
      {"move-to-column", 1, 1, FN(move_to_column), "nMove to column: ",
       "Move point to column COLUMN in the current line."},
      {"forward-line", 0, 1, FN(forward_line), "",
       "Move N lines forward (backward if N is negative), to the beginning of "
       "that line.\nReturns the count of lines left to move."},
      {"goto-line", 0, 1, FN(goto_line), "",
       "Go to LINE, counting from line 1 at beginning of buffer."},
      {"buffer-string", 0, 0, FN(buffer_string), NULL, NULL},
      {"delete-and-extract-region", 2, 0, FN(delete_and_extract_region), NULL,
       NULL},
      {"erase-buffer", 0, 0, FN(erase_buffer), "",
       "Delete the entire contents of the current buffer."},
      {"insert-buffer-substring", 1, 2, FN(insert_buffer_substring), NULL,
       NULL},
      {"count-lines", 2, 0, FN(lisp_count_lines), NULL, NULL},
      {"count-words", 0, 2, FN(count_words), "",
       "Count words between START and END.\nInteractively, report lines, words "
       "and characters in the region or the buffer."},
      {"count-words-region", 0, 2, FN(count_words), "",
       "Report lines, words and characters in the region."},
      {"what-cursor-position", 0, 0, FN(what_cursor_position), "",
       "Print info on cursor position (on screen and within buffer)."},
      {"bolp", 0, 0, FN(bol), NULL, NULL},
      {"eolp", 0, 0, FN(eol), NULL, NULL},
      {"bobp", 0, 0, FN(bob), NULL, NULL},
      {"eobp", 0, 0, FN(eob), NULL, NULL},
      {"following-char", 0, 0, FN(following_char), NULL, NULL},
      {"preceding-char", 0, 0, FN(preceding_char), NULL, NULL},
      {"region-active-p", 0, 0, FN(region_active), NULL, NULL},
      {"use-region-p", 0, 0, FN(use_region), NULL, NULL},
      {"mark-whole-buffer", 0, 0, FN(mark_whole_buffer), "",
       "Put point at beginning and mark at end of buffer."},
      {"mark-word", 0, 1, FN(mark_word), "", "Set mark ARG words from point."},
      {"mark-paragraph", 0, 2, FN(mark_paragraph), "Pp",
       "Put point at beginning of this paragraph, mark at end."},
      {"upcase-region", 2, 0, FN(upcase_region), "r",
       "Convert the region to upper case."},
      {"downcase-region", 2, 0, FN(downcase_region), "r",
       "Convert the region to lower case."},
      {"capitalize-region", 2, 0, FN(capitalize_region), "r",
       "Convert the region to capitalized form."},
      {"sort-lines", 3, 0, FN(sort_lines), "Pr",
       "Sort lines in region alphabetically; with a prefix argument, in "
       "descending order."},
      {"reverse-region", 2, 0, FN(reverse_region), "r",
       "Reverse the order of lines in a region."},
      {"delete-duplicate-lines", 2, 0, FN(delete_duplicate_lines), "r",
       "Delete all but one copy of any identical lines in the region."},
      {"fill-region", 2, 0, FN(fill_region), "r",
       "Fill each of the paragraphs in the region."},
      {"fill-paragraph", 0, 0, FN(fill_paragraph), "",
       "Fill paragraph at or after point.\nIn a program, fill the comment "
       "there."},
      {"comment-region", 2, 1, FN(comment_region), "rP",
       "Comment each line in the region; with just \\[universal-argument], "
       "uncomment it."},
      {"uncomment-region", 2, 0, FN(uncomment_region), "r",
       "Uncomment each line in the region."},
      {"comment-or-uncomment-region", 2, 0, FN(comment_or_uncomment_region),
       "r",
       "Comment the region, unless all of it is comments: then uncomment it."},
      {"comment-line", 0, 1, FN(comment_line), "",
       "Comment or uncomment current line and leave point after it."},
      {"comment-dwim", 0, 1, FN(comment_dwim), "",
       "Call the comment command you want (Do What I Mean).\nWith an active "
       "region, comment or uncomment it; otherwise go to the comment on this "
       "line, or add one."},
      {"dabbrev-expand", 0, 1, FN(dabbrev_expand), "",
       "Expand previous word \"dynamically\", to the nearest word that begins "
       "like it.\nRepeat for other expansions."},
      {"rename-buffer", 1, 1, FN(rename_buffer),
       "sRename buffer (to new name): ",
       "Change current buffer's name to NEWNAME (a string)."},
      {"bury-buffer", 0, 0, FN(bury_buffer), "",
       "Show another buffer instead of this one."},
      {"insert-file-contents", 1, 0, FN(insert_file_contents), NULL, NULL},
      {"insert-file", 1, 0, FN(insert_file), "fInsert file: ",
       "Insert contents of file FILENAME into buffer after point."},
      {"write-file", 1, 1, FN(write_file), "FWrite file: \nT",
       "Write current buffer into file FILENAME, and visit that file."},
      {"revert-buffer", 0, 2, FN(revert_buffer), "",
       "Replace current buffer text with the text of the visited file on "
       "disk."},
      {"save-some-buffers", 0, 1, FN(save_some_buffers), "P",
       "Save some modified file-visiting buffers.  Asks user about each one."},
      {"delete-file", 1, 0, FN(delete_file), "fDelete file: ",
       "Delete file named FILENAME."},
      {"rename-file", 2, 1, FN(rename_file), "fRename file: \nFTo: ",
       "Rename FILE as NEWNAME."},
      {"make-directory", 1, 1, FN(make_directory), "FMake directory: ",
       "Create the directory DIR."},
      {"delete-directory", 1, 1, FN(delete_directory), "DDelete directory: ",
       "Delete the directory named DIRECTORY."},
      {"file-exists-p", 1, 0, FN(file_exists), NULL, NULL},
      {"kill--rectangle", 1, 0, FN(kill_rectangle), NULL, NULL},
      {"rectangle-mark--set", 1, 0, FN(set_region_rectangle), NULL, NULL},
  };
#undef FN
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++) {
    lisp_c_define_gsubr(functions[i].name, functions[i].required,
                        functions[i].optional, 0, functions[i].function);
    if (functions[i].interactive)
      finish_command(functions[i].name, functions[i].interactive,
                     functions[i].documentation);
  }
}

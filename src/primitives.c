#include "util.h"
#include "file_watch.h"
#include "subprocess.h"
#include "marker.h"
#include "line_numbers.h"
#include "primitives.h"
#include "buffer.h"
#include "edit.h"
#include "frame.h"
#include "keystrokes.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "search.h"
#include "wm.h"
#include <errno.h>
#include <libgen.h>
#include <stdlib.h>
#include <time.h>
#include <string.h>
#include <unistd.h>

static bool given(Lisp value) {
  return value && !LISP_UNBOUND_P(value) && !lisp_nil_p(value);
}

static int64_t integer(const char *who, int argument, Lisp value,
                       int64_t otherwise) {
  if (!given(value))
    return otherwise;
  return integer_or_marker(who, argument, value);
}

/// Text

static uint32_t next_character(const char **text) {
  size_t bytes = 1;
  uint32_t ch = utf8_decode(*text, strlen(*text), &bytes);
  *text += bytes ? bytes : 1;
  return ch;
}

/* Does SET, as in a bracket expression, name CH?  "^" in front inverts it. */
static bool in_set(const char *set, uint32_t ch) {
  bool inverted = *set == '^';
  if (inverted)
    set++;
  while (*set) {
    if (*set == '\\' && set[1])
      set++;
    uint32_t low = next_character(&set), high = low;
    if (*set == '-' && set[1]) {
      set++;
      high = next_character(&set);
    }
    if (ch >= low && ch <= high)
      return !inverted;
  }
  return inverted;
}

static Lisp skip_chars(const char *who, Lisp set, Lisp limit, int direction) {
  if (!lisp_is_string(set))
    lisp_wrong_type_arg(who, 1, set);
  int64_t begin = (int64_t)buffer_begin(current_buffer);
  int64_t end = (int64_t)buffer_end(current_buffer);
  int64_t start = (int64_t)current_buffer->pt, at = start;
  int64_t bound = integer(who, 2, limit, direction > 0 ? end : begin);
  if (bound < begin)
    bound = begin;
  if (bound > end)
    bound = end;
  while (direction > 0 ? at < bound : at > bound) {
    int64_t here = direction > 0 ? at : at - 1;
    if (!in_set(lisp_c_string(set), rope_char_at(current_buffer->rope, (size_t)here)))
      break;
    at += direction;
  }
  set_point((size_t)at);
  return lisp_from_int(at - start);
}

static Lisp skip_chars_forward(Lisp set, Lisp limit) {
  return skip_chars("skip-chars-forward", set, limit, 1);
}

static Lisp skip_chars_backward(Lisp set, Lisp limit) {
  return skip_chars("skip-chars-backward", set, limit, -1);
}

static Lisp lisp_line_number_at_pos(Lisp position, Lisp absolute) {
  int64_t at = integer("line-number-at-pos", 1, position,
                       (int64_t)current_buffer->pt);
  size_t begin = given(absolute) ? 0 : buffer_begin(current_buffer);
  size_t length = rope_char_length(current_buffer->rope);
  if (at < (int64_t)begin || (size_t)at > length)
    lisp_throw("args-out-of-range", lisp_list_1(position));
  return lisp_from_int(1 + count_lines(current_buffer, begin, (size_t)at));
}

/// Windows

static Lisp window_columns(Lisp window) {
  Window *w = window_arg("window-width", 1, window);
  return lisp_from_int(
      (int)(window_text_width(w) / selected_frame->column_width));
}

static Lisp window_lines(Lisp window) {
  Window *w = window_arg("window-height", 1, window);
  return lisp_from_int((int)(w->height / selected_frame->line_height));
}

static Lisp window_hscroll(Lisp window) {
  Window *w = window_arg("window-hscroll", 1, window);
  return lisp_from_int((int)(w->scrollx / selected_frame->column_width + 0.5f));
}

static Lisp set_window_hscroll(Lisp window, Lisp columns) {
  Window *w = window_arg("set-window-hscroll", 1, window);
  int64_t count = integer("set-window-hscroll", 2, columns, 0);
  if (count < 0)
    count = 0;
  w->scrollx = (float)count * selected_frame->column_width;
  return lisp_from_int(count);
}

/* What the next minibuffer read offers first, for empty input, and whether it
 * takes what isn't among the completions */
static Lisp set_read_options(Lisp value, Lisp anything) {
  static char *kept;
  free(kept);
  kept = given(value) && lisp_is_string(value) ? strdup(lisp_c_string(value))
                                               : NULL;
  minibuffer_set_read_options(given(anything), kept);
  return LISP_NIL;
}

static Lisp set_overwrite(Lisp on) {
  current_buffer->overwrite = given(on);
  return on;
}

static Lisp set_window_start(Lisp window, Lisp position, Lisp noforce) {
  (void)noforce;
  Window *w = window_arg("set-window-start", 1, window);
  int64_t at = integer("set-window-start", 2, position, 0);
  size_t end = rope_char_length(w->buffer->rope);
  if (at < 0 || (size_t)at > end)
    at = at < 0 ? 0 : (int64_t)end;
  wm_show_at_top(w, (size_t)at);
  return lisp_own(position);
}

/// Files

static Lisp file_access(const char *who, Lisp name, int mode) {
  if (!lisp_is_string(name))
    lisp_wrong_type_arg(who, 1, name);
  Lisp expand = lisp_lookup("expand-file-name", NULL);
  Lisp path = lisp_call_1(expand, name);
  const char *text = lisp_c_string(path);
  bool allowed = access(text, mode) == 0;
  if (!allowed && mode == W_OK && errno == ENOENT) {
    char *copy = strdup(text);
    allowed = copy && access(dirname(copy), W_OK) == 0;
    free(copy);
  }
  lisp_drop(&path);
  lisp_drop(&expand);
  return allowed ? LISP_T : LISP_NIL;
}

static Lisp file_readable(Lisp name) {
  return file_access("file-readable-p", name, R_OK);
}

static Lisp file_writable(Lisp name) {
  return file_access("file-writable-p", name, W_OK);
}

static Lisp file_executable(Lisp name) {
  return file_access("file-executable-p", name, X_OK);
}

/* The text of write-region, which subr.mon defines */
static Lisp write_text(Lisp text, Lisp path, Lisp append) {
  if (!lisp_is_string(text))
    lisp_wrong_type_arg("write-region", 1, text);
  if (!lisp_is_string(path))
    lisp_wrong_type_arg("write-region", 3, path);
  FILE *file = fopen(lisp_c_string(path), given(append) ? "ae" : "we");
  char *bytes = strdup(lisp_c_string(text));
  size_t size = show_zeros(bytes, strlen(bytes));
  bool written = file && fwrite(bytes, 1, size, file) == size;
  free(bytes);
  if (file && fclose(file))
    written = false;
  if (!written)
    lisp_errorf("write-region", "Opening output file: %s, %s", strerror(errno),
                lisp_c_string(path));
  return LISP_NIL;
}

/* Lisp knows a configuration as (window-configuration . INDEX). */
static WindowConfiguration *configurations;
static size_t configuration_count;

static bool buffer_exists(const Buffer *buffer) {
  Buffer *at = all_buffers;
  if (at)
    do {
      if (at == buffer)
        return true;
      at = at->next;
    } while (at != all_buffers);
  return false;
}

static Lisp current_window_configuration(void) {
  void *more = realloc(configurations,
                       (configuration_count + 1) * sizeof(*configurations));
  if (!more)
    abort();
  configurations = more;
  Window *selected = selected_frame->wm.selected;
  if (selected && selected->buffer == current_buffer)
    selected->point = current_buffer->pt;
  configurations[configuration_count] = save_window_configuration();
  Lisp index = lisp_from_size_t(configuration_count++);
  Lisp name = lisp_symbol("window-configuration");
  Lisp result = lisp_cons(name, index);
  lisp_drop(&index);
  lisp_drop(&name);
  return result;
}

static Lisp set_window_configuration(Lisp configuration) {
  Lisp index = lisp_is_cons(configuration) ? lisp_cdr_borrowed(configuration)
                                           : NULL;
  if (!index || !lisp_is_int(index) || lisp_c_int(index) < 0 ||
      (size_t)lisp_c_int(index) >= configuration_count)
    lisp_wrong_type_arg("set-window-configuration", 1, configuration);
  WindowConfiguration *layout = &configurations[lisp_c_int(index)];
  for (int i = 0; i < layout->count; i++) {
    WindowSnapshot *window = &layout->windows[i];
    if (window->left_index >= 0)
      continue;
    if (!buffer_exists(window->buffer))
      window->buffer = current_buffer;
    if (window->point > rope_char_length(window->buffer->rope))
      window->point = rope_char_length(window->buffer->rope);
  }
  restore_window_configuration(layout);
  return LISP_T;
}

/* (split-window WINDOW SIZE SIDE) without the options that Lisp knows: SIZE is
 * the lines or columns that WINDOW keeps, or if it is negative, those that the
 * new one gets.  WINDOW can be `frame', for all of them together. */
static Lisp split_window_primitive(Lisp window, Lisp size, Lisp side) {
  bool all = lisp_is_symbol(window) && given(window);
  Window *split = all ? selected_frame->wm.root
                      : window_arg("split-window", 1, window);
  if (split->is_minibuffer)
    lisp_errorf("split-window", "Attempt to split minibuffer window");
  static const char *const names[] = {[WINDOW_BELOW] = "below",
                                      [WINDOW_ABOVE] = "above",
                                      [WINDOW_LEFT] = "left",
                                      [WINDOW_RIGHT] = "right"};
  WindowSide where = given(side) ? WINDOW_RIGHT : WINDOW_BELOW;
  char *name = lisp_is_symbol(side)
                   ? lisp_to_locale_string(lisp_symbol_to_string(side))
                   : NULL;
  for (int i = 0; name && i < 4; i++)
    if (strcmp(name, names[i]) == 0)
      where = (WindowSide)i;
  free(name);
  bool stacked = where == WINDOW_BELOW || where == WINDOW_ABOVE;
  float unit = stacked ? selected_frame->line_height
                       : (float)selected_frame->column_width;
  float whole = stacked ? split->height : split->width, part = 0;
  if (given(size)) {
    int count = lisp_c_int(size);
    part = count < 0 ? (float)-count * unit : whole - (float)count * unit;
  }
  if (whole < 4 * unit || (given(size) && (part < unit || whole - part < unit)))
    lisp_errorf("split-window", "Window %s too small for splitting",
                split->buffer->name);
  Window *selected = selected_frame->wm.selected;
  if (selected->buffer == current_buffer)
    selected->point = current_buffer->pt;
  Window *made = split_window(split, where, part, selected->buffer);
  if (!made)
    return LISP_NIL;
  const Window *model = all ? selected : split;
  window_show_buffer(made, model->buffer);
  made->point = model->point;
  made->scrollx = model->scrollx;
  made->scrolly = model->scrolly;
  return get_or_make_window_object(made);
}

/* (window--delete WINDOW) */
static Lisp delete_this_window(Lisp window) {
  Window *dead = window_arg("delete-window", 1, window);
  if (!dead->parent || dead->is_minibuffer)
    lisp_errorf("delete-window",
                "Attempt to delete minibuffer or sole ordinary window");
  remove_window(dead);
  return LISP_NIL;
}

static Lisp window_use_time(Lisp window) {
  return lisp_from_int(
      (int64_t)window_arg("window-use-time", 1, window)->use_time);
}

static Lisp window_bump_use_time(Lisp window) {
  window_note_used(window_arg("window-bump-use-time", 1, window));
  return LISP_NIL;
}

/* A list of the buffers that WINDOW showed before, the last one first. */
static Lisp window_shown_buffers(Lisp window) {
  Window *w = window_arg("window-prev-buffers", 1, window);
  Lisp result = LISP_NIL;
  for (int i = WINDOW_HISTORY - 1; i >= 0; i--) {
    Buffer *buffer = w->history[i] ? all_buffers : NULL;
    while (buffer && buffer->foreign_generation != w->history[i])
      buffer = buffer->next == all_buffers ? NULL : buffer->next;
    if (buffer)
      result = lisp_cons(get_or_make_buffer_object(buffer), result);
  }
  return result;
}

/* (window--edges WINDOW): its left, top, right and bottom in pixels */
static Lisp window_edges(Lisp window) {
  Window *w = window_arg("window-edges", 1, window);
  const int edges[] = {(int)w->x, (int)(selected_frame->height - w->y - w->height),
                       (int)(w->x + w->width),
                       (int)(selected_frame->height - w->y)};
  Lisp result = LISP_NIL;
  for (int i = 3; i >= 0; i--)
    result = lisp_cons(lisp_from_int(edges[i]), result);
  return result;
}

static Lisp frame_pixel_width(Lisp frame) {
  (void)frame;
  return lisp_from_int((int)selected_frame->width);
}

static Lisp frame_pixel_height(Lisp frame) {
  (void)frame;
  return lisp_from_int((int)selected_frame->height);
}

static Lisp frame_columns(Lisp frame) {
  (void)frame;
  return lisp_from_int(
      (int)(selected_frame->width / selected_frame->column_width));
}

static Lisp frame_lines(Lisp frame) {
  (void)frame;
  return lisp_from_int(
      (int)(selected_frame->height / selected_frame->line_height));
}

static Lisp lisp_recursive_edit(void) {
  recursive_edit();
  return LISP_NIL;
}

/// Keys

static Lisp lisp_read_key(Lisp prompt) {
  if (given(prompt))
    message("%s", lisp_c_string(prompt));
  return lisp_string(read_key());
}

static Lisp append_next_kill(void) {
  killed_by_this_command = true;
  message("If the next command is a kill, it will append");
  return LISP_NIL;
}

/* (sleep-for SECONDS): pause, while timers run and processes are heard. */
static Lisp sleep_for(Lisp seconds) {
  if (!lisp_is_number(seconds))
    lisp_wrong_type_arg("sleep-for", 1, seconds);
  double left = lisp_to_double(seconds);
  while (left > 0) {
    double nap = left < 0.01 ? left : 0.01;
    nanosleep(&(struct timespec){.tv_nsec = (long)(nap * 1e9)}, NULL);
    left -= nap;
    file_watch_dispatch();
    subprocess_dispatch();
    Lisp ignored = lisp_call_named("timer-event-handler", 0, NULL);
    lisp_drop(&ignored);
  }
  return lisp_own(LISP_NIL);
}

void init_primitive_bindings(void) {
  lisp_c_define_gsubr("sleep-for", 1, 0, 0, sleep_for);
  lisp_c_define_gsubr("skip-chars-forward", 1, 1, 0, skip_chars_forward);
  lisp_c_define_gsubr("skip-chars-backward", 1, 1, 0, skip_chars_backward);
  lisp_c_define_gsubr("line-number-at-pos", 0, 2, 0, lisp_line_number_at_pos);
  lisp_c_define_gsubr("window-width", 0, 1, 0, window_columns);
  lisp_c_define_gsubr("window-height", 0, 1, 0, window_lines);
  lisp_c_define_gsubr("window-hscroll", 0, 1, 0, window_hscroll);
  lisp_c_define_gsubr("set-window-hscroll", 2, 0, 0, set_window_hscroll);
  lisp_c_define_gsubr("current-window-configuration", 0, 0, 0,
                      current_window_configuration);
  lisp_c_define_gsubr("set-window-configuration", 1, 0, 0,
                      set_window_configuration);
  lisp_c_define_gsubr("window--split", 1, 2, 0, split_window_primitive);
  lisp_c_define_gsubr("window--delete", 1, 0, 0, delete_this_window);
  lisp_c_define_gsubr("window-use-time", 0, 1, 0, window_use_time);
  lisp_c_define_gsubr("window-bump-use-time", 0, 1, 0, window_bump_use_time);
  lisp_c_define_gsubr("window--shown-buffers", 0, 1, 0, window_shown_buffers);
  lisp_c_define_gsubr("frame-pixel-width", 0, 1, 0, frame_pixel_width);
  lisp_c_define_gsubr("frame-pixel-height", 0, 1, 0, frame_pixel_height);
  lisp_c_define_gsubr("frame-width", 0, 1, 0, frame_columns);
  lisp_c_define_gsubr("frame-height", 0, 1, 0, frame_lines);
  lisp_c_define_gsubr("recursive-edit", 0, 0, 0, lisp_recursive_edit);
  lisp_c_define_gsubr("window--edges", 0, 1, 0, window_edges);
  lisp_c_define_gsubr("minibuffer--set-read-options", 2, 0, 0,
                      set_read_options);
  lisp_c_define_gsubr("overwrite-mode--set", 1, 0, 0, set_overwrite);
  lisp_c_define_gsubr("set-window-start", 2, 1, 0, set_window_start);
  lisp_c_define_gsubr("file-readable-p", 1, 0, 0, file_readable);
  lisp_c_define_gsubr("file-writable-p", 1, 0, 0, file_writable);
  lisp_c_define_gsubr("file-executable-p", 1, 0, 0, file_executable);
  lisp_c_define_gsubr("write-text", 2, 1, 0, write_text);
  lisp_c_define_gsubr("read-key--notation", 0, 1, 0, lisp_read_key);
  lisp_c_define_gsubr("append-next-kill", 0, 0, 0, append_next_kill);
  finish_command("append-next-kill", "",
                 "Cause following command, if it kills, to add to previous "
                 "kill.\nIf the next command kills forward from point, the "
                 "kill is appended to the previous killed text.  If the "
                 "command kills backward, the kill is prepended.");
}

#include "popup.h"
#include "event_loop.h"
#include "line_numbers.h"
#include "visit.h"
#include "buffer.h"
#include "edit.h"
#include "marks.h"
#include "narrow.h"
#include "buffer_edit.h"
#include "faces.h"
#include "fontify.h"
#include "frame.h"
#include "fringe.h"
#include "glemax.h"
#include "lisp.h"
#include "minibuf.h"
#include "modeline.h"
#include "monad_image.h"
#include "theme.h"
#include "trace.h"
#include "treesit.h"
#include "undo.h"
#include "window.h"
#include "wm.h"
#include <inttypes.h>
#include <stdbool.h>
#include <stddef.h>
#include <time.h>
#include <unistd.h>

Buffer *all_buffers = NULL;
Buffer *current_buffer = NULL;
static uint64_t shader_insert_event_reuse_count;

void buffer_reset_hotpath_profile(void) { shader_insert_event_reuse_count = 0; }

uint64_t buffer_shader_insert_event_reuses(void) {
  return shader_insert_event_reuse_count;
}

void buffer_note_shader_insert_event_reuse(void) {
  shader_insert_event_reuse_count++;
}

void buffer_shader_event_clear(FaceShaderEditEvent **event) {
  if (!event || !*event)
    return;
  free((*event)->codepoints);
  free((*event)->face_ids);
  free(*event);
  *event = NULL;
}


Lisp last_command = NULL;
Lisp last_command_event = NULL;
bool last_command_was_kill = false;

bool killed_by_this_command = false;

/* A new buffer starts in the directory of the current one, or in that of the
 * editor. */
static void inherit_default_directory(Buffer *buffer) {
  Lisp symbol = lisp_from_locale_symbol("default-directory");
  Lisp directory =
      current_buffer ? buffer_local_value(symbol, current_buffer) : NULL;
  if (!directory || !lisp_is_string(directory)) {
    char path[PATH_MAX + 1];
    if (!getcwd(path, PATH_MAX))
      strcpy(path, ".");
    size_t length = strlen(path);
    if (path[length - 1] != '/')
      strcpy(path + length, "/");
    if (directory)
      lisp_drop(&directory);
    directory = lisp_from_locale_string(path);
  }
  buffer_set(symbol, directory, buffer);
  lisp_drop(&symbol);
  lisp_drop(&directory);
}

Buffer *buffer_create(const char *name) {
  Buffer *buffer = calloc(1, sizeof(*buffer));
  if (!buffer)
    return NULL;
  buffer->foreign_generation = foreign_lifetime_register(buffer);

  buffer->name = strdup(name);
  buffer->rope = rope_new();
  buffer->pt = 0;
  buffer->narrow_start = buffer->narrow_tail = 0;
  buffer->cursor.x = 0;
  buffer->cursor.y = 0;
  buffer->cursor.visible = true;
  buffer->cursor.selection_dragging = false;
  buffer->cursor.last_blink = 0.0;
  buffer->cursor.blink_count = 0;
  buffer->region.active = false;
  buffer->region.mark = -1;
  buffer->mark_count = 0;
  textprop_store_init(&buffer->props);
  buffer->ts_state = NULL;
  buffer->markers = NULL;

  buffer->newline_cache.newline_positions = NULL;
  buffer->newline_cache.count = 0;
  buffer->newline_cache.capacity = 0;
  buffer->newline_cache.valid = false;
  buffer->newline_cache.last_line = 0;
  buffer->newline_cache.last_pos = 0;

  buffer->fontified = NULL;
  buffer->wrap_cache.wrap_positions = NULL;
  buffer->wrap_cache.count = 0;
  buffer->wrap_cache.capacity = 0;
  buffer->wrap_cache.valid = false;
  buffer->wrap_cache.cached_window_width = 0.0f;
  buffer->shader_insert_event = NULL;
  buffer->shader_delete_event = NULL;

  undo_init(buffer);

  // Initialize buffer-local variables as empty alist
  buffer->local_var_alist = LISP_NIL;
  lisp_gc_protect_object(buffer->local_var_alist);

  inherit_default_directory(buffer);

  // Initialize keymap as NULL (will use global keymap)
  buffer->keymap = NULL;
  buffer->keymap_owner = LISP_NIL;
  buffer->filename = NULL;
  buffer->rainbow_delimiters_enabled = false;
  buffer->read_only = false;
  buffer->modified = false;
  buffer->edit_serial = 0;
  buffer->temporary_goal_column = 0;
  buffer->temporary_goal_column_valid = true;
  buffer->temporary_goal_point = 0;
  buffer->temporary_goal_edit_serial = 0;
  buffer->line_move_visual_goal_x = 0.0;
  buffer->line_move_visual_goal_x_valid = false;
  buffer->line_move_visual_goal_x_host_override = false;
  buffer->last_edit_pos = 0;
  buffer->last_edit_insert_chars = 0;
  buffer->last_edit_delete_chars = 0;
  // Add to circular buffer list
  if (all_buffers == NULL) {
    // First buffer - create circular list of one
    buffer->next = buffer;
    buffer->prev = buffer;
    all_buffers = buffer;
    current_buffer = buffer;
  } else {
    // Insert at end of list (before all_buffers)
    buffer->next = all_buffers;
    buffer->prev = all_buffers->prev;
    all_buffers->prev->next = buffer;
    all_buffers->prev = buffer;
  }

  // Init Minor Modes
  buffer->active_minor_modes = LISP_NIL;
  lisp_gc_protect_object(buffer->active_minor_modes);

  return buffer;
}

void buffer_destroy(Buffer *buffer) {
  if (!buffer)
    return;

  foreign_lifetime_unregister(buffer, buffer->foreign_generation);
  buffer_locals_forget(buffer);

  // Remove from circular list
  if (buffer->next == buffer) {
    // Last buffer in list
    all_buffers = NULL;
    current_buffer = NULL;
  } else {
    buffer->prev->next = buffer->next;
    buffer->next->prev = buffer->prev;

    // Update head pointer if we're removing the head
    if (all_buffers == buffer) {
      all_buffers = buffer->next;
    }

    // Update current_buffer if we're removing it
    if (current_buffer == buffer) {
      current_buffer = buffer->next;
    }
  }

  // Unprotect the alist
  lisp_gc_unprotect_object(buffer->local_var_alist);
  // Unprotect Minor Modes
  lisp_gc_unprotect_object(buffer->active_minor_modes);

  /* Buffer-local maps are owned by their Scheme foreign object.  A buffer
   * only borrows the pointer; freeing it here races the foreign-object
   * finalizer and caused intermittent `free(): invalid pointer` failures
   * when the last GUI frame was closed.  Keep the owner protected for the
   * whole lifetime of the buffer, then release that protection. */
  if (buffer->keymap_owner != LISP_NIL) {
    lisp_gc_unprotect_object(buffer->keymap_owner);
    buffer->keymap_owner = LISP_NIL;
  }
  buffer->keymap = NULL;

  if (buffer->ts_state) {
    treesit_parser_delete(buffer->ts_state);
    buffer->ts_state = NULL;
  }

  /* Scheme markers outlive buffers; killing a buffer detaches them just as
   * Emacs does instead of leaving borrowed Buffer* pointers behind. */
  marks_forget(buffer);
  marker_detach_buffer(buffer);
  overlays_forget_buffer(buffer);
  fontify_forget(buffer);
  rows_forget(buffer);
  undo_cleanup(buffer->undo_state);
  free(buffer->newline_cache.newline_positions);
  free(buffer->wrap_cache.wrap_positions);

  free(buffer->filename);
  free(buffer->name);
  buffer_shader_event_clear(&buffer->shader_insert_event);
  buffer_shader_event_clear(&buffer->shader_delete_event);
  rope_free(buffer->rope);
  clear_text_properties(buffer);
  free(buffer);
}

void destroy_all_buffers(void) {
  if (!all_buffers)
    return;

  // Keep destroying until no buffers left
  while (all_buffers) {
    Buffer *to_destroy = all_buffers;

    // If this is the last buffer, all_buffers will become NULL
    if (to_destroy->next == to_destroy) {
      all_buffers = NULL;
    } else {
      // Move all_buffers pointer to next buffer before destroying
      all_buffers = to_destroy->next;
    }

    buffer_destroy(to_destroy);
  }

  current_buffer = NULL;
}

Buffer *get_buffer(const char *name) {
  if (!all_buffers)
    return NULL;

  Buffer *buf = all_buffers;
  do {
    if (strcmp(buf->name, name) == 0) {
      return buf;
    }
    buf = buf->next;
  } while (buf != all_buffers);

  return NULL;
}

Buffer *get_buffer_create(const char *name) {
  Buffer *buf = get_buffer(name);
  if (buf)
    return buf;

  return buffer_create(name);
}

void set_buffer(Buffer *buf) {
  if (!buf || buf == current_buffer)
    return;

  current_buffer = buf;

  // Update keymap stack
  keymap_stack_clear();

  // 1. Add buffer-local keymap
  if (buf->keymap) {
    keymap_stack_push(buf->keymap);
  }

  // 2. Add all active minor mode keymaps
  Lisp modes = buf->active_minor_modes;
  while (lisp_is_pair(modes)) {
    Lisp mode = lisp_car(modes);

    // Build keymap variable name
    char *mode_name = lisp_to_locale_string(lisp_symbol_to_string(mode));
    char keymap_name[256];
    snprintf(keymap_name, sizeof(keymap_name), "%s-map", mode_name);
    free(mode_name);

    Lisp keymap_var = lisp_c_lookup(keymap_name);

    if (lisp_is_true(keymap_var)) {
      Lisp keymap_val = lisp_variable_ref(keymap_var);
      if (!lisp_is_false(keymap_val) && LISP_NIMP(keymap_val)) {
        KeyChordMap *map = lisp_foreign_object_ref(keymap_val, 0);
        if (map) {
          keymap_stack_push(map);
        }
      }
    }

    modes = lisp_cdr(modes);
  }
}

void switch_to_buffer(Buffer *buf) {
  if (!buf)
    return;

  if (buf == selected_frame->wm.minibuffer_window->buffer) {
    message("Can't switch to minibuf buffer");
    return;
  }

  set_buffer(buf);
  if (selected_frame->wm.selected)
    window_show_buffer(selected_frame->wm.selected, buf);
}

static bool buffer_is_minibuffer(Buffer *buf) {
  Frame *head = frame_ring_head();
  if (!head)
    return false;

  Frame *f = head;
  do {
    if (f->wm.minibuffer_window && f->wm.minibuffer_window->buffer == buf)
      return true;
    f = frame_next(f);
  } while (f && f != head);
  return false;
}

void buffer_note_visited(Buffer *buffer) {
  static uint64_t clock;
  if (buffer && (!clock || buffer->visited != clock))
    buffer->visited = ++clock;
}

static bool buffer_displayed(const Buffer *buffer) {
  Frame *head = frame_ring_head(), *frame = head;
  if (!frame)
    return false;
  do {
    Window *leaves[MAX_LEAF_WINDOWS];
    int count = collect_leaf_windows(frame->wm.root, leaves, MAX_LEAF_WINDOWS);
    for (int i = 0; i < count; i++)
      if (leaves[i]->buffer == buffer)
        return true;
    frame = frame_next(frame);
  } while (frame && frame != head);
  return false;
}

/* The buffer to show in place of BUFFER: the one visited last that no window
 * shows, or else that one does.  NULL if there is no other. */
static Buffer *most_recent_other(Buffer *buffer) {
  Buffer *best = NULL;
  bool best_displayed = false;
  for (Buffer *other = buffer->next; other != buffer; other = other->next) {
    if (other->name[0] == ' ' || buffer_is_minibuffer(other))
      continue;
    bool displayed = buffer_displayed(other);
    if (!best || displayed < best_displayed ||
        (displayed == best_displayed && other->visited > best->visited)) {
      best = other;
      best_displayed = displayed;
    }
  }
  return best;
}

Buffer *other_buffer() {
  Buffer *other = current_buffer ? most_recent_other(current_buffer) : NULL;
  return other ? other : current_buffer;
}

/* What WINDOW showed before BUFFER, or NULL. */
static Buffer *previous_in_window(const Window *window, Buffer *buffer) {
  for (int i = 0; i < WINDOW_HISTORY && window->history[i]; i++)
    for (Buffer *other = buffer->next; other != buffer; other = other->next)
      if (other->foreign_generation == window->history[i] &&
          !buffer_is_minibuffer(other))
        return other;
  return NULL;
}

void do_kill_buffer(Buffer *buf) {
  if (!buf || buffer_is_minibuffer(buf))
    return;

  Buffer *replacement = most_recent_other(buf);
  if (!replacement)
    replacement = buffer_create("*scratch*");
  Buffer *selected_replacement = replacement;

  /* Buffers are global objects, so every frame is part of the mutation
   * domain.  Leaving a window in another frame pointing at BUF would turn
   * the next render into a use-after-free. */
  Frame *head = frame_ring_head();
  if (head) {
    Frame *f = head;
    do {
      Window *leaves[MAX_LEAF_WINDOWS];
      int count = collect_leaf_windows(f->wm.root, leaves, MAX_LEAF_WINDOWS);
      for (int i = 0; i < count; i++) {
        if (leaves[i]->buffer == buf) {
          Buffer *previous = previous_in_window(leaves[i], buf);
          window_show_buffer(leaves[i], previous ? previous : replacement);
          if (f == selected_frame && leaves[i] == f->wm.selected)
            selected_replacement = leaves[i]->buffer;
        }
      }
      f = frame_next(f);
    } while (f && f != head);
  }

  if (buf == current_buffer)
    set_buffer(selected_replacement);

  buffer_destroy(buf);
}

void kill_buffer() { do_kill_buffer(current_buffer); }

void kill_current_buffer() {
  if (visit_may_kill(current_buffer))
    do_kill_buffer(current_buffer);
}

void next_buffer() {
  int arg = get_prefix_arg();
  if (arg == 0)
    return;

  // Don't switch in minibuffer
  if (current_buffer == selected_frame->wm.minibuffer_window->buffer) {
    message("Cannot switch buffers in minibuffer window");
    return;
  }

  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;
  int count = abs(arg);
  int direction = arg > 0 ? 1 : -1;

  for (int i = 0; i < count; i++) {
    Buffer *start = current_buffer;
    Buffer *next = direction > 0 ? current_buffer->next : current_buffer->prev;

    // Skip minibuffer
    while (next != start && next == minibuf) {
      next = direction > 0 ? next->next : next->prev;
    }

    // If we looped back to start, no other buffers available
    if (next == start) {
      if (count == 1) {
        message("No next buffer");
      }
      return;
    }

    switch_to_buffer(next);
  }
}

void previous_buffer() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  next_buffer();
}

void reset_cursor_blink(Buffer *buffer) {
  bool blink_cursor_mode;
  {
    TRACE_SCOPE(TRACE_EDIT_CURSOR_MODE_READ);
    blink_cursor_mode = lisp_hot_bool(LISP_HOT_BOOL_BLINK_CURSOR_MODE);
  }

  if (blink_cursor_mode) {
    buffer->cursor.blink_count = 0;
    {
      TRACE_SCOPE(TRACE_EDIT_CURSOR_CLOCK_READ);
      buffer->cursor.last_blink = getTime();
    }
    buffer->cursor.visible = true;
  }
}

void adjust_all_window_points_after_modification(size_t pos, int delta) {
  Frame *head = frame_ring_head();
  if (!head)
    return;

  /* A buffer may be visible in any number of frames.  Window-local point
   * therefore has to be maintained globally whenever shared buffer text
   * moves, not merely in the selected frame. */
  Frame *f = head;
  do {
    Window *leaves[MAX_LEAF_WINDOWS];
    int count = collect_leaf_windows(f->wm.root, leaves, MAX_LEAF_WINDOWS);

    for (int i = 0; i < count; i++) {
      Window *win = leaves[i];
      if (win->buffer != current_buffer)
        continue;
      if (f == selected_frame && win == selected_frame->wm.selected)
        continue;

      if (delta > 0) {
        if (win->point > pos)
          win->point += (size_t)delta;
      } else if (delta < 0) {
        size_t abs_delta = (size_t)(-delta);
        size_t delete_end = pos + abs_delta;

        if (win->point >= delete_end)
          win->point -= abs_delta;
        else if (win->point > pos)
          win->point = pos;
      }
    }

    f = frame_next(f);
  } while (f && f != head);
}

inline void set_point(size_t new_pt) {
  if (buffer_narrowed(current_buffer))
    new_pt = clip_to_bounds(buffer_begin(current_buffer), new_pt,
                            buffer_end(current_buffer));
  size_t old_pt = current_buffer ? current_buffer->pt : 0;
  Window *window = selected_frame ? selected_frame->wm.selected : NULL;
  current_buffer->pt = new_pt;
  /* Code may be at work in a buffer that the window does not show. */
  if (window && window->buffer == current_buffer) {
    size_t old_window_pt = window->point;
    window->point = new_pt;
    wm_note_point_change(window, current_buffer, old_window_pt, new_pt);
  }
  (void)old_pt;
}

size_t goto_char(size_t pos) {
  set_point(clip_to_bounds(buffer_begin(current_buffer), pos,
                           buffer_end(current_buffer)));
  return pos;
}

Lisp lisp_goto_char(Lisp pos) {
  size_t n;
  if (LISP_UNBOUND_P(pos)) {
    Lisp hist = lisp_from_locale_symbol("goto-char-history");
    char *input = read_from_minibuffer("Goto char: ", NULL, hist);
    if (!input || !*input) {
      if (input)
        free(input);
      return LISP_UNSPECIFIED;
    }
    n = (size_t)atoi(input);
    free(input);
  } else if (lisp_is_marker(pos)) {
    Marker *marker = lisp_to_marker_checked(pos);
    if (!marker->buffer)
      lisp_misc_error("goto-char", "Marker does not point anywhere: ~S",
                      lisp_list_1(pos));
    if (marker->buffer != current_buffer)
      lisp_misc_error("goto-char", "Marker points into another buffer: ~S",
                      lisp_list_1(pos));
    n = marker->position;
  } else {
    if (!lisp_is_integer(pos))
      lisp_wrong_type_arg("goto-char", 1, pos);
    n = lisp_to_size_t(pos);
  }
  goto_char(n);
  return LISP_UNBOUND_P(pos) ? LISP_UNSPECIFIED : lisp_own(pos);
}

inline void move_point(int delta) {
  size_t text_len = rope_char_length(current_buffer->rope);

  if (delta == 0)
    return;

  // Calculate new position (using signed arithmetic to detect overflow)
  ptrdiff_t new_pt;
  if (delta > 0) {
    new_pt = current_buffer->pt + delta;
  } else {
    new_pt = (ptrdiff_t)current_buffer->pt + delta; // delta is negative
  }

  // Check boundaries and show messages like Emacs does
  if (new_pt < 0) {
    set_point(0);
    message("Beginning of buffer");
    return;
  }

  if ((size_t)new_pt > text_len) {
    set_point(text_len);
    message("End of buffer");
    return;
  }

  set_point(new_pt);
}

void append_to_buffer(Buffer *target, size_t start, size_t end) {
  if (!target || start >= end)
    return;

  size_t char_len = end - start;
  size_t buf_size = char_len * 4 + 1;
  char *text = malloc(buf_size);
  if (!text)
    return;
  size_t bytes_copied = rope_copy_chars(current_buffer->rope, start, char_len,
                                        text, buf_size - 1);
  text[bytes_copied] = '\0';

  size_t insert_pos = rope_char_length(target->rope);
  size_t old_point = target->pt;
  size_t inserted_chars = 0;
  bool changed = buffer_edit_insert(
      target, insert_pos, text, bytes_copied,
      BUFFER_EDIT_RECORD_UNDO | BUFFER_EDIT_CHECK_READ_ONLY, &inserted_chars);
  free(text);
  /* Point at point-max is insertion-sticky for append-to-buffer even when
   * TARGET is not current; preserve the pre-transaction behavior explicitly. */
  if (changed && old_point == insert_pos)
    target->pt = insert_pos + inserted_chars;
}

/// Newline cache

void newline_cache_invalidate(Buffer *buf) {
  buf->newline_cache.valid = false;
  buf->newline_cache.last_line = 0;
  buf->newline_cache.last_pos = 0;
}

static void newline_cache_collect(size_t char_pos, void *userdata) {
  NewlineCache *cache = (NewlineCache *)userdata;
  cache->newline_positions[cache->count++] = char_pos;
}

static uint64_t newline_cache_fast_update_count;

uint64_t newline_cache_fast_updates(void) {
  return newline_cache_fast_update_count;
}

static size_t newline_cache_lower_bound(const NewlineCache *cache,
                                        size_t position) {
  size_t lo = 0;
  size_t hi = cache->count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (cache->newline_positions[mid] < position)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo;
}

static size_t inserted_newline_count(const char *text, size_t bytes) {
  size_t count = 0;
  for (size_t byte = 0; byte < bytes;) {
    size_t width = 0;
    uint32_t ch = utf8_decode(text + byte, bytes - byte, &width);
    if (!width)
      break;
    if (ch == '\n')
      count++;
    byte += width;
  }
  return count;
}

void newline_cache_apply_edit(Buffer *buf, size_t pos, size_t delete_chars,
                              const char *insert_text, size_t insert_bytes,
                              size_t insert_chars) {
  if (!buf)
    return;
  NewlineCache *cache = &buf->newline_cache;
  if (!cache->valid)
    return;

  size_t delete_end = pos + delete_chars;
  size_t remove_begin = newline_cache_lower_bound(cache, pos);
  size_t remove_end = newline_cache_lower_bound(cache, delete_end);
  size_t removed = remove_end - remove_begin;
  size_t added = (insert_text && insert_bytes)
                     ? inserted_newline_count(insert_text, insert_bytes)
                     : 0;
  if (added > SIZE_MAX - (cache->count - removed)) {
    newline_cache_invalidate(buf);
    return;
  }
  size_t new_count = cache->count - removed + added;

  if (new_count > cache->capacity) {
    size_t capacity = cache->capacity ? cache->capacity : 256;
    while (capacity < new_count) {
      if (capacity > SIZE_MAX / 2) {
        newline_cache_invalidate(buf);
        return;
      }
      capacity *= 2;
    }
    size_t *positions =
        realloc(cache->newline_positions, capacity * sizeof(*positions));
    if (!positions) {
      newline_cache_invalidate(buf);
      return;
    }
    cache->newline_positions = positions;
    cache->capacity = capacity;
  }

  size_t suffix_count = cache->count - remove_end;
  if (remove_end != remove_begin)
    memmove(cache->newline_positions + remove_begin,
            cache->newline_positions + remove_end,
            suffix_count * sizeof(*cache->newline_positions));

  ptrdiff_t delta = (ptrdiff_t)insert_chars - (ptrdiff_t)delete_chars;
  for (size_t i = remove_begin; i < remove_begin + suffix_count; i++)
    cache->newline_positions[i] =
        (size_t)((ptrdiff_t)cache->newline_positions[i] + delta);

  if (added) {
    memmove(cache->newline_positions + remove_begin + added,
            cache->newline_positions + remove_begin,
            suffix_count * sizeof(*cache->newline_positions));
    size_t insert_at = remove_begin;
    size_t byte = 0;
    size_t char_offset = 0;
    while (byte < insert_bytes) {
      size_t width = 0;
      uint32_t ch =
          utf8_decode(insert_text + byte, insert_bytes - byte, &width);
      if (!width)
        break;
      if (ch == '\n')
        cache->newline_positions[insert_at++] = pos + char_offset;
      byte += width;
      char_offset++;
    }
    if (insert_at != remove_begin + added) {
      /* Invalid UTF-8 should not make the incremental index claim a
       * position that the rope did not insert.  Rebuild lazily. */
      newline_cache_invalidate(buf);
      return;
    }
  }

  cache->count = new_count;
  cache->last_line = 0;
  cache->last_pos = 0;
  newline_cache_fast_update_count++;
}

static void newline_cache_rebuild(Buffer *buf) {
  NewlineCache *cache = &buf->newline_cache;

  size_t expected = rope_stats(buf->rope).newlines;
  if (expected > cache->capacity) {
    size_t capacity = cache->capacity ? cache->capacity : 256;
    while (capacity < expected) {
      if (capacity > SIZE_MAX / 2) {
        newline_cache_invalidate(buf);
        return;
      }
      capacity *= 2;
    }
    if (capacity > SIZE_MAX / sizeof(size_t)) {
      newline_cache_invalidate(buf);
      return;
    }
    size_t *positions =
        realloc(cache->newline_positions, capacity * sizeof(*positions));
    if (!positions) {
      newline_cache_invalidate(buf);
      return;
    }
    cache->newline_positions = positions;
    cache->capacity = capacity;
  }
  cache->count = 0;

  rope_each_newline(buf->rope, newline_cache_collect, cache);

  cache->valid = true;
  cache->last_line = 0;
  cache->last_pos = 0;
}

void newline_cache_ensure(Buffer *buf) {
  if (!buf->newline_cache.valid)
    newline_cache_rebuild(buf);
}

// Newline cache public API — matching Emacs function names
// All O(log n) after the cache is built, O(n) on first call after modification

// Internal: 0-based line index for char_pos (number of newlines before pos)
size_t line_index_at_pos(Buffer *buf, size_t char_pos) {
  newline_cache_ensure(buf);
  NewlineCache *cache = &buf->newline_cache;
  if (cache->count == 0)
    return 0;
  size_t lo = 0, hi = cache->count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (cache->newline_positions[mid] < char_pos)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo;
}

// Internal: char pos of start of 0-based line N
size_t line_start_for_line(Buffer *buf, size_t line) {
  newline_cache_ensure(buf);
  NewlineCache *cache = &buf->newline_cache;
  if (line == 0)
    return 0;
  if (line > cache->count)
    return rope_char_length(buf->rope);
  return cache->newline_positions[line - 1] + 1;
}

// count_lines(start, end) — number of newlines in [start, end)
// Equivalent to Emacs count_lines()
ptrdiff_t count_lines(Buffer *buf, size_t start, size_t end) {
  if (start >= end)
    return 0;
  return (ptrdiff_t)(line_index_at_pos(buf, end) -
                     line_index_at_pos(buf, start));
}

// line_number_at_pos(pos) — 1-based line number at char pos
// Equivalent to Emacs line_number_at_pos()
ptrdiff_t line_number_at_pos(Buffer *buf, size_t pos) {
  return (ptrdiff_t)line_index_at_pos(buf, pos) + 1;
}

// line_at_char(pos) — char pos of the beginning of the line containing pos
// Equivalent to Emacs line_beginning_position() internals
size_t line_at_char(Buffer *buf, size_t pos) {
  if (pos == 0)
    return 0;
  return line_start_for_line(buf, line_index_at_pos(buf, pos));
}

// next_line_at_char(pos) — char pos of the beginning of the line after pos
size_t next_line_at_char(Buffer *buf, size_t pos) {
  size_t text_len = rope_char_length(buf->rope);
  if (pos >= text_len)
    return text_len;
  return line_start_for_line(buf, line_index_at_pos(buf, pos) + 1);
}

// buffer_line_count() — total number of lines (always >= 1)
// Equivalent to Emacs (line-number-at-pos (point-max))
size_t buffer_line_count(Buffer *buf) {
  newline_cache_ensure(buf);
  return buf->newline_cache.count + 1;
}

/// Keymap

KeyChordMap *make_sparse_keymap(void) {
  KeyChordMap *map = calloc(1, sizeof(KeyChordMap));
  if (!map)
    return NULL;

  keymap_init(map);
  return map;
}

void use_local_map(KeyChordMap *local_map, Buffer *buf) {
  if (!buf)
    return;

  // If this is the current buffer, clear stack FIRST
  // This ensures no references to the old keymap exist in the stack
  if (buf == current_buffer) {
    keymap_stack_clear();
  }

  // DON'T free the old keymap here!
  // The Scheme foreign object still owns it and will GC it later
  // Just replace the pointer
  buf->keymap = local_map;

  // Push the new keymap to stack if this is the current buffer
  if (buf == current_buffer && local_map) {
    keymap_stack_push(local_map);
  }
}

KeyChordMap *current_local_map(Buffer *buf) {
  if (!buf)
    return NULL;
  return buf->keymap;
}

KeyChordMap *current_global_map(void) { return &keymap; }

/// Minor modes

void enable_minor_mode(Lisp mode_symbol, Buffer *buf) {
  if (!buf)
    return;

  // Check if already active
  if (lisp_is_true(lisp_memq(mode_symbol, buf->active_minor_modes))) {
    return;
  }

  // Add to active list
  lisp_gc_unprotect_object(buf->active_minor_modes);
  buf->active_minor_modes = lisp_cons(mode_symbol, buf->active_minor_modes);
  lisp_gc_protect_object(buf->active_minor_modes);

  // If this is current buffer, update keymap stack
  if (buf == current_buffer) {
    // Build keymap variable name: "mode-name-map"
    char *mode_name = lisp_to_locale_string(lisp_symbol_to_string(mode_symbol));
    char keymap_name[256];
    snprintf(keymap_name, sizeof(keymap_name), "%s-map", mode_name);
    free(mode_name);

    // Try to lookup the keymap variable
    Lisp keymap_var = lisp_c_lookup(keymap_name);

    if (lisp_is_true(keymap_var)) {
      Lisp keymap_val = lisp_variable_ref(keymap_var);
      // Check if it's a foreign object (keymap)
      if (!lisp_is_false(keymap_val) && LISP_NIMP(keymap_val)) {
        // Try to extract as foreign object
        KeyChordMap *map = lisp_foreign_object_ref(keymap_val, 0);
        if (map) {
          keymap_stack_push(map);
        }
      }
    }
  }
}

void disable_minor_mode(Lisp mode_symbol, Buffer *buf) {
  if (!buf)
    return;

  // Remove from active list
  lisp_gc_unprotect_object(buf->active_minor_modes);
  buf->active_minor_modes = lisp_delq(mode_symbol, buf->active_minor_modes);
  lisp_gc_protect_object(buf->active_minor_modes);

  // If this is current buffer, rebuild keymap stack
  if (buf == current_buffer) {
    keymap_stack_clear();

    // Re-add buffer-local keymap if it exists
    if (buf->keymap) {
      keymap_stack_push(buf->keymap);
    }

    // Re-add all active minor mode keymaps
    Lisp modes = buf->active_minor_modes;
    while (lisp_is_pair(modes)) {
      Lisp mode = lisp_car(modes);

      // Build keymap variable name
      char *mode_name = lisp_to_locale_string(lisp_symbol_to_string(mode));
      char keymap_name[256];
      snprintf(keymap_name, sizeof(keymap_name), "%s-map", mode_name);
      free(mode_name);

      Lisp keymap_var = lisp_c_lookup(keymap_name);

      if (lisp_is_true(keymap_var)) {
        Lisp keymap_val = lisp_variable_ref(keymap_var);
        if (!lisp_is_false(keymap_val) && LISP_NIMP(keymap_val)) {
          KeyChordMap *map = lisp_foreign_object_ref(keymap_val, 0);
          if (map) {
            keymap_stack_push(map);
          }
        }
      }
      modes = lisp_cdr(modes);
    }
  }
}

bool minor_mode_active_p(Lisp mode_symbol, Buffer *buf) {
  if (!buf)
    return false;
  return lisp_is_true(lisp_memq(mode_symbol, buf->active_minor_modes));
}

/// Draw

// ═══════════════════════════════════════════════════════════════════════════════
// GLOBAL SYMBOL / FACE CACHE
// Call init_draw_cache() once at startup (after Monad and faces are
// initialized). Every frame-hot Lisp symbol is stored as a static Lisp so
// lisp_from_utf8_symbol is never called in the draw path.
// ═══════════════════════════════════════════════════════════════════════════════

typedef struct {
  // Interned symbols used in draw_buffer
  Lisp face;
  Lisp display;
  Lisp invisible;
  Lisp space;
  Lisp truncate_lines;
  Lisp tab_width;
  // Property keywords for display specs
  Lisp align_to;
  Lisp width_kw;
  // Fringe
  Lisp fringe_indicator_alist;
} DrawSymbols;

static DrawSymbols g_sym = {0};

// Pre-resolved underline/strikethrough geometry — updated whenever the
// relevant variables change (or just once per frame before drawing).
typedef struct {
  bool underline_at_descent_line;
  bool use_underline_pos;
  int underline_minimum_offset;
  // Derived per-font values are cheap to compute inline; store the flags only.
} UnderlineConfig;

static UnderlineConfig g_ul = {0};

// Frame-local mirror of the Scheme cursor/fringe display globals that
// draw_buffer() needs. Reading them with lisp_get_bool() costs ~2us per
// draw_buffer() call (9 lookups x 5 windows per frame = ~10us/frame), which
// showed up as 17% of draw_buffer's self time. refresh_draw_config() runs once
// per frame before any drawing, so resolving them there keeps them correct for
// the whole frame while removing the per-window lookups.
typedef struct {
  bool stretch_cursor;
  bool blink_cursor_mode;
  bool cursor_in_non_selected;
  bool transient_mark_mode;
  bool visible_mark_mode;
  bool crystal_point_mode;
  size_t blink_cursor_blinks;
  float blink_cursor_interval;
  float blink_cursor_delay;
} CursorDisplayConfig;

// Initialised to the same defaults the lisp_get_*() getters use, so any drawing
// that happens before the first refresh_draw_config() (startup) still matches
// the previous behaviour.
static CursorDisplayConfig g_cd = {
    .blink_cursor_mode = true,
    .cursor_in_non_selected = false,
    .blink_cursor_interval = 0.1f,
    .blink_cursor_delay = 0.1f,
};

void init_draw_cache(void) {
  TRACE_SCOPE(TRACE_DRAW_CACHE);
  g_sym.face = lisp_from_utf8_symbol("face");
  g_sym.display = lisp_from_utf8_symbol("display");
  g_sym.invisible = lisp_from_utf8_symbol("invisible");
  g_sym.space = lisp_from_utf8_symbol("space");
  g_sym.truncate_lines = lisp_from_utf8_symbol("truncate-lines");
  g_sym.tab_width = lisp_from_utf8_symbol("tab-width");
  g_sym.align_to = lisp_from_utf8_symbol(":align-to");
  g_sym.width_kw = lisp_from_utf8_symbol(":width");

  // Protect all from GC
  lisp_gc_protect_object(g_sym.face);
  lisp_gc_protect_object(g_sym.display);
  lisp_gc_protect_object(g_sym.invisible);
  lisp_gc_protect_object(g_sym.space);
  lisp_gc_protect_object(g_sym.truncate_lines);
  lisp_gc_protect_object(g_sym.tab_width);
  lisp_gc_protect_object(g_sym.align_to);
  lisp_gc_protect_object(g_sym.width_kw);

  g_sym.fringe_indicator_alist =
      lisp_from_utf8_symbol("fringe-indicator-alist");
  lisp_gc_protect_object(g_sym.fringe_indicator_alist);
}

// Call once per frame (very cheap — just reads Scheme variables).
void refresh_draw_config(void) {
  g_ul.underline_at_descent_line =
      lisp_get_bool("underline-at-descent-line", false);
  g_ul.use_underline_pos =
      lisp_get_bool("use-underline-position-properties", true);
  g_ul.underline_minimum_offset = lisp_get_int("underline-minimum-offset", 1);

  g_cd.stretch_cursor = lisp_get_bool("stretch-cursor", false);
  g_cd.blink_cursor_mode = lisp_get_bool("blink-cursor-mode--enabled", true);
  g_cd.cursor_in_non_selected =
      lisp_get_bool("cursor-in-non-selected-windows", false);
  g_cd.transient_mark_mode = lisp_get_bool("transient-mark-mode", false);
  g_cd.visible_mark_mode = lisp_get_bool("visible-mark-mode", false);
  g_cd.crystal_point_mode = lisp_get_bool("crystal-point-mode", false);
  g_cd.blink_cursor_blinks = lisp_get_size_t("blink-cursor-blinks", 0);
  g_cd.blink_cursor_interval = lisp_get_float("blink-cursor-interval", 0.1f);
  g_cd.blink_cursor_delay = lisp_get_float("blink-cursor-delay", 0.1f);
}

void profile_draw_config_hotpath(void) {
  if (!getenv("GLEMAX_PROFILE_FRAME_CONFIG"))
    return;

  lisp_reset_scalar_read_profile();
  refresh_draw_config();
  uint64_t cold = lisp_scalar_reflection_reads();

  lisp_reset_scalar_read_profile();
  struct timespec started, finished;
  clock_gettime(CLOCK_MONOTONIC, &started);
  for (int i = 0; i < 1000; i++)
    refresh_draw_config();
  clock_gettime(CLOCK_MONOTONIC, &finished);
  uint64_t steady = lisp_scalar_reflection_reads();
  int64_t elapsed_ns =
      (int64_t)(finished.tv_sec - started.tv_sec) * INT64_C(1000000000) +
      (int64_t)finished.tv_nsec - (int64_t)started.tv_nsec;
  uint64_t steady_ns = elapsed_ns > 0 ? (uint64_t)elapsed_ns : 0;
  fprintf(stderr,
          "frame-config-hotpath cold_reflections=%" PRIu64
          " steady_reflections=%" PRIu64 " steady_ns=%" PRIu64 "\n",
          cold, steady, steady_ns);
}

typedef struct CursorShape {
  enum { CURSOR_NONE, CURSOR_BOX, CURSOR_HOLLOW, CURSOR_BAR, CURSOR_HBAR } kind;
  float size; /* Of a bar */
} CursorShape;

/* What `cursor-type' wants in BUFFER. */
static CursorShape cursor_shape(Buffer *buffer) {
  static Lisp symbol;
  Lisp type = buffer_local_value(lisp_cached_symbol(&symbol, "cursor-type"),
                                 buffer);
  CursorShape shape = {CURSOR_BOX, 2};
  Lisp name = lisp_is_cons(type) ? lisp_car_borrowed(type) : type;
  if (lisp_is_cons(type) && lisp_is_number(lisp_cdr_borrowed(type)))
    shape.size = (float)lisp_to_double(lisp_cdr_borrowed(type));
  if (lisp_is_symbol(name) && !lisp_nil_p(name)) {
    const char *text = lisp_symbol_name(name);
    shape.kind = strcmp(text, "bar") == 0      ? CURSOR_BAR
                 : strcmp(text, "hbar") == 0   ? CURSOR_HBAR
                 : strcmp(text, "hollow") == 0 ? CURSOR_HOLLOW
                                               : CURSOR_BOX;
  } else if (lisp_nil_p(name)) {
    bool known = false; /* Before cus-start.mon there is no such variable */
    Lisp value = lisp_lookup("cursor-type", &known);
    lisp_drop(&value);
    shape.kind = known ? CURSOR_NONE : CURSOR_BOX;
  }
  lisp_drop(&type);
  return shape;
}

/* The whitespace at the end of the line drawn last. */
typedef struct TrailingWhitespace {
  bool shown;
  size_t start, end;
} TrailingWhitespace;

static bool is_trailing_whitespace(TrailingWhitespace *space, Buffer *buffer,
                                   size_t position, size_t point) {
  if (!space->shown)
    return false;
  if (position >= space->end || position < space->start) {
    size_t length = rope_char_length(buffer->rope);
    size_t end = next_line_at_char(buffer, position);
    if (end > position && end <= length &&
        rope_char_at(buffer->rope, end - 1) == '\n')
      end--;
    size_t start = end;
    while (start > 0) {
      uint32_t before = rope_char_at(buffer->rope, start - 1);
      if (before != ' ' && before != '\t')
        break;
      start--;
    }
    space->start = start;
    space->end = end;
  }
  /* Not while it is being typed. */
  return position >= space->start && position < space->end &&
         point != space->end;
}

typedef struct {
  int scale;
  Font **by_face_id;
  size_t slots;
} RenderFontCache;

static inline Font *render_font_for_face(RenderFontCache *cache, Face *face) {
  if (!cache)
    return get_face_font(face);
  if (!face)
    return get_face_font_at_scale(NULL, cache->scale);
  if (face->id >= 0 && (size_t)face->id < cache->slots) {
    Font *font = cache->by_face_id[face->id];
    if (font)
      return font;
    font = get_face_font_at_scale(face, cache->scale);
    cache->by_face_id[face->id] = font;
    return font;
  }
  return get_face_font_at_scale(face, cache->scale);
}

static ObsFaceShaderData
make_face_shader_data(Buffer *buffer, Face *face, size_t pos,
                      size_t face_run_start, uint32_t codepoint,
                      uint32_t extra_flags, uint32_t event_kind,
                      size_t event_offset, const FaceShaderEditEvent *event) {
  ObsFaceShaderData data = {
      .shader_id = face ? face->shader_id : 0,
      .buffer_pos = (uint32_t)(pos > UINT32_MAX ? UINT32_MAX : pos),
      .line = (uint32_t)(line_number_at_pos(buffer, pos) - 1),
      .column = (uint32_t)(pos - line_at_char(buffer, pos)),
      .run_offset = (uint32_t)((pos - face_run_start) > UINT32_MAX
                                   ? UINT32_MAX
                                   : pos - face_run_start),
      .codepoint = codepoint,
      .flags = extra_flags |
               (face ? face->shader_target : OBS_FACE_SHADER_TARGET_FOREGROUND),
      .event_kind = event_kind,
      .event_offset =
          (uint32_t)(event_offset > UINT32_MAX ? UINT32_MAX : event_offset),
      .event_count = event
                         ? (uint32_t)(event->count > UINT32_MAX ? UINT32_MAX
                                                                : event->count)
                         : 0,
      .event_serial = event ? event->serial : 0,
      .event_anchor = event
                          ? (uint32_t)(event->start > UINT32_MAX ? UINT32_MAX
                                                                 : event->start)
                          : 0,
      .params = {0, 0, 0, 0},
      .event = {0, GLEMAX_FACE_SHADER_EVENT_DURATION, 0, 0}};
  if (face) {
    data.shader_id = face->shader_id;
    if (event_kind == OBS_FACE_SHADER_EVENT_INSERT && face->shader_on_insert)
      data.shader_id = face->shader_on_insert;
    if (event_kind == OBS_FACE_SHADER_EVENT_DELETE && face->shader_on_delete)
      data.shader_id = face->shader_on_delete;
    memcpy(data.params, face->shader_params, sizeof(data.params));
  }
  if (event)
    data.event[0] = (float)event->time;
  return data;
}

static ObsFaceShaderData make_live_face_shader_data(Buffer *buffer, Face *face,
                                                    size_t pos,
                                                    size_t face_run_start,
                                                    uint32_t codepoint,
                                                    uint32_t flags) {
  const FaceShaderEditEvent *event = buffer->shader_insert_event;
  bool inserted =
      event && pos >= event->start && pos - event->start < event->count;

  /* Shader 0 is the overwhelmingly common path.  Line/column calculation is
   * meaningful only to a non-default face shader or an active edit event;
   * doing two buffer-position lookups for every ordinary glyph wastes a
   * large fraction of redisplay on code that the fragment shader ignores. */
  uint32_t shader_id = face ? face->shader_id : 0;
  if (inserted && face && face->shader_on_insert)
    shader_id = face->shader_on_insert;
  if (!inserted && shader_id == 0) {
    ObsFaceShaderData data = {
        .shader_id = 0,
        .buffer_pos = (uint32_t)(pos > UINT32_MAX ? UINT32_MAX : pos),
        .line = 0,
        .column = 0,
        .run_offset = (uint32_t)((pos - face_run_start) > UINT32_MAX
                                     ? UINT32_MAX
                                     : pos - face_run_start),
        .codepoint = codepoint,
        .flags = flags | (face ? face->shader_target
                               : OBS_FACE_SHADER_TARGET_FOREGROUND),
        .event_kind = OBS_FACE_SHADER_EVENT_NONE,
        .event_offset = 0,
        .event_count = 0,
        .event_serial = 0,
        .event_anchor = 0,
        .params = {0, 0, 0, 0},
        .event = {0, GLEMAX_FACE_SHADER_EVENT_DURATION, 0, 0},
    };
    return data;
  }

  if (inserted)
    return make_face_shader_data(buffer, face, pos, face_run_start, codepoint,
                                 flags, OBS_FACE_SHADER_EVENT_INSERT,
                                 pos - event->start, event);
  return make_face_shader_data(buffer, face, pos, face_run_start, codepoint,
                               flags, OBS_FACE_SHADER_EVENT_NONE, 0, NULL);
}

static float draw_deleted_shader_event(Buffer *buffer,
                                       const FaceShaderEditEvent *event,
                                       Face *default_face,
                                       RenderFontCache *font_cache, float x,
                                       float y, size_t face_run_start) {
  if (!event || !event->glyph_count)
    return 0.0f;
  float total_advance = 0.0f;
  float ghost_x = x;
  for (size_t offset = 0; offset < event->glyph_count; offset++) {
    uint32_t cp = event->codepoints[offset];
    if (cp == '\n' || cp < 32)
      continue;
    Face *face = face_for_id(event->face_ids[offset], default_face);
    /* A delete event is opt-in per face.  Without this guard ordinary
     * editing would still paint an unshaded duplicate glyph and then
     * snap when the transient event expired. */
    if (!face || !face->shader_on_delete)
      continue;
    Font *font = render_font_for_face(font_cache, face);
    if (!font)
      continue;
    ObsFaceShaderData data =
        make_face_shader_data(buffer, face, event->start, face_run_start, cp,
                              0u, OBS_FACE_SHADER_EVENT_DELETE, offset, event);
    Character *glyph = font_get_character(font, cp);
    float advance = glyph ? glyph->ax : font->ascent;

    /* A deletion effect can target the face background as well as the
     * glyph texture.  Keep the background quad adjacent to its ghost
     * glyph so the fragment shader sees the same event ABI on both
     * paths, while still preserving the normal background-before-text
     * painter order. */
    if (face && (face->shader_target & OBS_FACE_SHADER_TARGET_BACKGROUND)) {
      ObsFaceShaderData background_data = data;
      background_data.flags &= ~(OBS_FACE_SHADER_TARGET_FOREGROUND |
                                 OBS_FACE_SHADER_TARGET_BACKGROUND);
      background_data.flags |= OBS_FACE_SHADER_TARGET_BACKGROUND;
      quad2D_with_face((vec2){ghost_x, y - (font->descent * 2)},
                       (vec2){advance, font->ascent + font->descent}, face->bg,
                       &background_data);
    }

    redraw_soon();
    ghost_x += character_ex(font, cp, ghost_x, y, face->fg, &data);
    total_advance += advance;
  }
  return total_advance;
}

/* An icon that is wider than it says.  It waits until the backgrounds that it
 * reaches over are there. */
static struct {
  Font *font;
  uint32_t character;
  float x, y, end;
  Color color;
} wide_glyph;

/* Before anything is drawn at X in the line at Y; everything is after it if X
 * is infinite. */
static inline void draw_wide_glyph_before(float x, float y) {
  if (!wide_glyph.font || (y == wide_glyph.y && x < wide_glyph.end && x > wide_glyph.x))
    return;
  Font *font = wide_glyph.font;
  wide_glyph.font = NULL;
  character_ex(font, wide_glyph.character, wide_glyph.x, wide_glyph.y,
               wide_glyph.color, NULL);
}

// (no Lisp calls — uses pre-resolved g_ul config)
static float draw_character_with_face(
    uint32_t ch, float x, float y, Face *face, Font *font, Color fg_color,
    bool draw_underline, Color underline_color, bool draw_strike_through,
    Color strike_through_color, const ObsFaceShaderData *shader_data) {
  (void)face;
  Character *drawn = ch >= 0x2000 && !shader_data ? font_get_character(font, ch)
                                                  : NULL;
  float advance;
  if (drawn && (float)(drawn->bl + drawn->bw) > drawn->ax + 1) {
    draw_wide_glyph_before(INFINITY, y);
    advance = drawn->ax;
    wide_glyph.font = font;
    wide_glyph.character = ch;
    wide_glyph.x = x;
    wide_glyph.y = y;
    wide_glyph.end = x + (float)(drawn->bl + drawn->bw);
    wide_glyph.color = fg_color;
  } else {
    advance = character_ex(font, ch, x, y, fg_color, shader_data);
  }

  if (draw_underline) {
    Character *ci = font_get_character(font, ch);
    float char_width = ci ? ci->ax : advance;

    float underline_y, underline_thickness;
    if (g_ul.underline_at_descent_line) {
      underline_y = y - font->descent * 2;
    } else if (g_ul.use_underline_pos) {
      underline_y = y - font->descent - font->underline_position;
    } else {
      underline_y = y - font->descent - g_ul.underline_minimum_offset;
    }
    underline_thickness =
        g_ul.use_underline_pos ? font->underline_thickness : 1.0f;

    quad2D((vec2){x, underline_y}, (vec2){char_width, underline_thickness},
           underline_color);
  }

  if (draw_strike_through) {
    Character *ci = font_get_character(font, ch);
    float char_width = ci ? ci->ax : advance;
    quad2D((vec2){x, y}, (vec2){char_width, 1.0f}, strike_through_color);
  }

  return advance;
}

/// Strings shown instead of text

bool display_strings_present(Buffer *buffer) {
  static Buffer *last;
  static uint64_t generation;
  static bool present;
  uint64_t now = textprop_generation(buffer);
  if (last != buffer || generation != now) {
    present = g_sym.display && char_property_used(buffer, g_sym.display);
    last = buffer;
    generation = now;
  }
  return present;
}

/* The text that a string as the `display' property shows for the character at
 * AT, with its WIDTH in FONT, or NULL.  It stands for all the characters that
 * have it, so only the first one gets the text and the others are empty. */
const char *display_string_at(Buffer *buffer, size_t at, Font *font,
                              float *width) {
  if (!display_strings_present(buffer))
    return NULL;
  Lisp value = char_property_at(buffer, at, g_sym.display);
  if (!lisp_is_string(value))
    return NULL;
  const char *text = lisp_c_string(value);
  if (at > 0) {
    Lisp before = char_property_at(buffer, at - 1, g_sym.display);
    if (lisp_is_string(before) && strcmp(lisp_c_string(before), text) == 0 &&
        rope_char_at(buffer->rope, at - 1) != '\n')
      text = "";
  }
  *width = 0.0f;
  size_t left = strlen(text), size;
  for (const char *c = text; left; c += size, left -= size)
    *width += character_width(font, utf8_decode(c, left, &size));
  return text;
}

static void draw_display_string(const char *text, float x, float y, Face *face,
                                Font *font, Color color) {
  size_t left = strlen(text), size;
  for (; left; text += size, left -= size)
    x += draw_character_with_face(utf8_decode(text, left, &size), x, y, face,
                                  font, color, face->underline,
                                  face->underline_color, face->strike_through,
                                  face->strike_through_color, NULL);
}

/* The dots in place of hidden text, the first of them under the cursor if
 * ON_CURSOR. */
static void draw_ellipsis(Buffer *buffer, float x, float y, const Face *face,
                          Font *font, bool on_cursor) {
  const char *dots = buffer_ellipsis(buffer);
  size_t left = strlen(dots), size;
  for (; left; dots += size, left -= size) {
    uint32_t c = utf8_decode(dots, left, &size);
    character_ex(font, c, x, y, on_cursor ? face->bg : face->fg, NULL);
    x += character_width(font, c);
    on_cursor = false;
  }
}

size_t find_start_position(Buffer *buffer, Window *win, float *out_start_y) {
  *out_start_y = 0;
  if (!win || win->is_minibuffer)
    return 0;
  Rows rows = rows_of_buffer(buffer, window_text_width(win));
  /* Two rows more leave enough glyphs for clipping at the edge. */
  size_t row = row_at_y(&rows, win->scrolly), first = rows_first(&rows);
  row = row > 2 ? row - 2 : 0;
  if (row < first)
    row = first;
  if (row >= rows_count(&rows))
    row = rows_count(&rows) - 1;
  *out_start_y = row_top(&rows, row);
  size_t start = row_start(&rows, row);
  return start > buffer_begin(buffer) ? start : buffer_begin(buffer);
}

void window_visible_range(Window *win, Buffer *buffer, size_t *start,
                          size_t *end) {
  *start = buffer_begin(buffer);
  *end = buffer_end(buffer);
  Font *mode_line_font = get_face_font(get_face(FACE_DEFAULT));
  if (!mode_line_font || win->is_minibuffer)
    return;
  float height = win->height;
  if (modeline_format_visible(buffer))
    height -= mode_line_font->ascent + mode_line_font->descent;
  Rows rows = rows_of_buffer(buffer, window_text_width(win));
  size_t count = rows_count(&rows);
  size_t first = row_at_y(&rows, win->scrolly);
  if (first >= count)
    first = count - 1;
  *start = row_start(&rows, first);
  size_t limit =
      row_at_y(&rows, fmaxf(win->scrolly + height - 0.02f * rows.height, 0)) +
      1;
  if (limit < count)
    *end = row_start(&rows, limit);
  if (*start < buffer_begin(buffer))
    *start = buffer_begin(buffer);
  if (*end > buffer_end(buffer))
    *end = buffer_end(buffer);
}

static void draw_box_span(float x, float y, float width, float height,
                          Color color, float thickness, bool draw_left,
                          bool draw_right) {
  // Top line
  quad2D((vec2){x, y + height}, (vec2){width, thickness}, color);

  // Bottom line
  quad2D((vec2){x, y - thickness}, (vec2){width, thickness}, color);

  // Left line (conditional)
  if (draw_left) {
    quad2D((vec2){x, y}, (vec2){thickness, height}, color);
  }

  // Right line (conditional)
  if (draw_right) {
    quad2D((vec2){x + width - thickness, y}, (vec2){thickness, height}, color);
  }
}

static void flush_box_span(float box_span_start_x, float box_span_y,
                           float box_span_width, float box_span_height,
                           Color box_span_color, float thickness, bool no_left,
                           bool no_right) {
  draw_box_span(box_span_start_x, box_span_y, box_span_width, box_span_height,
                box_span_color, thickness, !no_left, !no_right);
}

// Helper to draw a background span for multiple characters with same background
static void draw_background_span(float x, float y, float width, float height,
                                 Color bg) {
  quad2D((vec2){x, y}, (vec2){width, height}, bg);
}

static void
draw_background_span_with_face(float x, float y, float width, float height,
                               Color bg, const ObsFaceShaderData *shader_data) {
  quad2D_with_face((vec2){x, y}, (vec2){width, height}, bg, shader_data);
}

static void draw_face_extension(float x, float y, float line_height,
                                float max_x, Face *face, Font *font, Color bg_color, float box_thickness,
                                bool face_has_box) {
  if (!face->extend || color_equals(face->bg, get_face(FACE_DEFAULT)->bg))
    return;

  float extend_width = max_x - x;
  if (extend_width <= 0)
    return;

  // The band behind the text of this line, whatever its tallest font.
  Font *default_font = get_face_font(get_face(FACE_DEFAULT));
  float extend_y = y - line_height + default_font->ascent;
  float extend_height = font->ascent + font->descent;

  // Apply box offset if the face has a box
  if (face_has_box) {
    extend_y -= box_thickness;
    extend_height += (box_thickness * 2);
  }

  draw_background_span(x, extend_y, extend_width, extend_height, bg_color);
}

// Resolve the line geometry in one face-run traversal.  The previous draw
// path walked every property-dense line once for boxes and a second time for
// font height before walking it again to render.  Highly highlighted buffers
// amplified that into a dominant redisplay cost.
typedef struct {
  float max_font_height;
  bool has_box;
} LineRenderMetrics;

typedef struct {
  Buffer *buffer;
  Lisp face_remappings;
  const Visibility *visibility;
} RenderFaceQueryContext;

static int render_plan_face_query(void *context, size_t pos, size_t limit,
                                  size_t *next_change) {
  RenderFaceQueryContext *query = context;
  size_t visible = hidden_end(query->visibility, pos, NULL);
  if (visible > pos) { // Nobody will look at those faces
    *next_change = visible < limit ? visible : limit;
    return FACE_DEFAULT;
  }
  return textprop_get_face_and_next_change_with_remappings(
      query->buffer, pos, limit, next_change, query->face_remappings);
}

static inline int prepared_face_id_and_next_change(Buffer *buffer,
                                                   const RenderPlan *plan,
                                                   size_t pos, size_t limit,
                                                   size_t *next_change,
                                                   size_t *run_hint) {
  const RenderFaceRun *run = render_plan_run_at(plan, pos, run_hint);
  if (run) {
    size_t end = render_plan_run_end(plan, run);
    *next_change = end < limit ? end : limit;
    return run->face_id;
  }
  return get_face_id_and_next_change(buffer, pos, limit, next_change);
}

static LineRenderMetrics
measure_line_render_metrics(Buffer *buffer, const RenderPlan *plan,
                            size_t line_start, size_t line_end,
                            float default_lh, const Visibility *visibility,
                            RenderFontCache *font_cache, size_t *run_hint) {
  TRACE_SCOPE(TRACE_LINE_METRICS);
  LineRenderMetrics metrics = {.max_font_height = default_lh, .has_box = false};
  size_t pos = line_start;
  while (pos < line_end) {
    size_t run_end;
    int fid = prepared_face_id_and_next_change(buffer, plan, pos, line_end,
                                               &run_end, run_hint);
    size_t visible = hidden_end(visibility, pos, NULL);
    if (visible > pos) {
      pos = visible;
      continue;
    }
    if (visibility->used) {
      size_t hidden = next_hidden(visibility, pos, run_end);
      if (hidden < run_end)
        run_end = hidden;
    }
    Face *face = get_face(fid);
    if (face) {
      Font *font = render_font_for_face(font_cache, face);
      if (font) {
        float height = font->ascent + font->descent + (face->box ? 2.0f : 0.0f);
        if (height > metrics.max_font_height)
          metrics.max_font_height = height;
      }
      metrics.has_box |= face->box;
    }
    if (run_end <= pos)
      break;
    pos = run_end;
  }
  return metrics;
}

void draw_buffer(Buffer *buffer, Window *win, float start_x, float start_y) {
  TRACE_SCOPE(TRACE_BUFFER_DRAW);
  treesit_reparse_if_needed(buffer);
  Face *default_face = get_face(FACE_DEFAULT);
  size_t font_slots = face_cache && face_cache->size > 0
                          ? (size_t)face_cache->size
                          : (size_t)FACE_BUILTIN_COUNT;
  Font *frame_fonts[font_slots];
  memset(frame_fonts, 0, sizeof(frame_fonts));
  RenderFontCache font_cache = {
      .scale = buffer_text_scale_amount(buffer),
      .by_face_id = frame_fonts,
      .slots = font_slots,
  };
  Font *default_font =
      default_face ? render_font_for_face(&font_cache, default_face) : NULL;
  if (!default_font)
    return;

  Color base_bg = theme_cache->base_bg;
  float line_height = default_font->ascent + default_font->descent;
  // The modeline remains frame-sized; only the buffer's text geometry is
  // scaled.  Keeping this separate prevents zoomed text from overlapping
  // or pushing the modeline out of alignment.
  Font *modeline_font = get_face_font(default_face);
  float modeline_height = modeline_font
                              ? modeline_font->ascent + modeline_font->descent
                              : selected_frame->line_height;
  float max_x = start_x + window_text_width(win);
  size_t buf_len = buffer_end(buffer);

  TraceScope _cfg_scope = {TRACE_SCONFIG, false};
  if (glemax_trace_enabled)
    _cfg_scope.active = trace_push(TRACE_SCONFIG);

  Lisp truncate_lines_val = buffer_local_value(g_sym.truncate_lines, buffer);
  bool truncate_lines = lisp_is_true(truncate_lines_val);

  Lisp tab_width_val = buffer_local_value(g_sym.tab_width, buffer);
  int tab_width = lisp_to_int(tab_width_val);
  if (tab_width <= 0)
    tab_width = 8;
  Character *space = font_get_character(default_font, ' ');
  float column_width = space ? space->ax : selected_frame->column_width;
  if (column_width <= 0.0f)
    column_width = selected_frame->column_width;
  const TextLayout layout = {.buffer = buffer,
                             .column = column_width,
                             .tab = tab_width * column_width};

  if (_cfg_scope.active)
    trace_scope_exit(&_cfg_scope);

  bool stretch_cursor = g_cd.stretch_cursor;
  bool blink_cursor_mode = g_cd.blink_cursor_mode;
  bool cursor_in_non_selected = g_cd.cursor_in_non_selected;
  bool transient_mark_mode = g_cd.transient_mark_mode;
  bool visible_mark_mode = g_cd.visible_mark_mode;
  bool crystal_point_mode = g_cd.crystal_point_mode;
  size_t blink_cursor_blinks = g_cd.blink_cursor_blinks;
  float blink_cursor_interval = g_cd.blink_cursor_interval;
  float blink_cursor_delay = g_cd.blink_cursor_delay;

  float window_bottom =
      win->y + (win->is_minibuffer || !modeline_format_visible(buffer)
                    ? 0
                    : modeline_height);
  float window_top = win->y + win->height;

  // All editor 2D primitives are emitted into one renderer batch.  Attach
  // this leaf's content viewport to every vertex so glyphs, boxes, fringe
  // bitmaps, cursors, and face shaders cannot bleed into a sibling window
  // or its modeline at a split boundary.
  renderer2D_set_clip_rect(
      // Fringes are rendered by the same 2D batch as text.  The horizontal
      // clip therefore covers the complete window; the text layout itself
      // still reserves the fringe widths, while the vertical edge remains
      // the strict content/modeline boundary.
      win->x, window_bottom, fmaxf(0.0f, win->width),
      fmaxf(0.0f, window_top - window_bottom));

  size_t point = win ? win->point : buffer->pt;
  bool is_selected = win && win->is_selected;
  bool mark_is_set = (buffer->region.mark >= 0);

  bool has_region = false;
  size_t region_start = 0, region_end = 0;
  Face *region_face = get_face(FACE_REGION);
  bool region_extend = region_face && region_face->extend;

  if (mark_is_set && is_selected && transient_mark_mode &&
      buffer->region.active) {
    has_region = true;
    region_start = ((size_t)buffer->region.mark < point)
                       ? (size_t)buffer->region.mark
                       : point;
    region_end = ((size_t)buffer->region.mark < point)
                     ? point
                     : (size_t)buffer->region.mark;
  }

  /* Of a rectangle, whole lines count, and then the columns on each. */
  bool has_rectangle = has_region && buffer->region.rectangle;
  float rectangle_left = 0, rectangle_right = 0;
  if (has_rectangle) {
    size_t mark = (size_t)buffer->region.mark;
    size_t a = buffer_column_of(buffer, point), b = buffer_column_of(buffer, mark);
    rectangle_left = (float)(a < b ? a : b) * column_width;
    rectangle_right = (float)(a < b ? b : a) * column_width;
    while (region_start > 0 &&
           rope_char_at(buffer->rope, region_start - 1) != '\n')
      region_start--;
    while (region_end < buf_len &&
           rope_char_at(buffer->rope, region_end) != '\n')
      region_end++;
    region_end++;
  }

  bool should_draw_filled =
      (is_selected || buffer->cursor.selection_dragging) && selected_frame &&
      selected_frame->focused;
  CursorShape shape = cursor_shape(buffer);
  bool draw_box_cursor = should_draw_filled && shape.kind == CURSOR_BOX;
  static Lisp trailing_symbol;
  Lisp show_trailing = buffer_local_value(
      lisp_cached_symbol(&trailing_symbol, "show-trailing-whitespace"), buffer);
  TrailingWhitespace trailing = {.shown = lisp_is_true(show_trailing)};
  lisp_drop(&show_trailing);

  float scroll_offset_y = 0;
  size_t start_pos = 0;
  if (win && !win->is_minibuffer)
    start_pos = find_start_position(buffer, win, &scroll_offset_y);

  size_t vis_end_limit = buf_len;
  Visibility visibility = visibility_of(buffer);
  if (win) {
    Rows rows = rows_of_buffer(buffer, window_text_width(win));
    float bottom = (win->is_minibuffer ? 0 : win->scrolly) + win->height;
    size_t below = row_at_y(&rows, bottom) + 2;
    if (below < rows_count(&rows))
      vis_end_limit = row_start(&rows, below);
    if (vis_end_limit > buf_len)
      vis_end_limit = buf_len;
  }

  /* The text-property lazy suffix is buffer-specific.  Using current_buffer
   * here corrupted the viewport hint when a non-selected window displayed a
   * different buffer, and also made prepared redisplay impossible to reason
   * about. */
  textprop_set_viewport(buffer, start_pos, vis_end_limit);

  /* Prepare immutable face-run topology once and retain it on the window.
   * Extend the estimated viewport to the end of its last logical line: a
   * single very long wrapped line must not fall off the prepared range. */
  size_t render_plan_end = vis_end_limit;
  if (render_plan_end < buf_len) {
    size_t logical_end = next_line_at_char(buffer, render_plan_end);
    if (logical_end > render_plan_end)
      render_plan_end = logical_end;
    if (render_plan_end > buf_len)
      render_plan_end = buf_len;
  }
  if (render_plan_end < start_pos)
    render_plan_end = start_pos;

  uint64_t property_generation = textprop_generation(buffer);
  if (win) {
    TRACE_SCOPE(TRACE_REDISPLAY_PREP);
    TRACE_SCOPE(TRACE_RENDER_PLAN);
    Lisp face_remappings = textprop_face_remapping_value(buffer);
    RenderFaceQueryContext query_context = {
        .buffer = buffer,
        .face_remappings = face_remappings,
        .visibility = &visibility,
    };
    RenderPlanKey key = {
        .buffer_identity = buffer,
        .edit_serial = buffer->edit_serial,
        .property_generation = property_generation,
        .face_generation = face_render_generation(),
        .face_remapping_identity = face_remappings,
        .text_scale = font_cache.scale,
        .start = start_pos,
        .end = render_plan_end,
    };
    (void)render_plan_prepare(&win->render_plan, &key, render_plan_face_query,
                              &query_context);
  }

  float scroll_offset_x =
      (win && !win->is_minibuffer && truncate_lines) ? win->scrollx : 0;
  float line_start_x = start_x - scroll_offset_x;
  float x = line_start_x;
  float y = start_y + (win && !win->is_minibuffer ? win->scrolly : 0) -
            scroll_offset_y - default_font->descent;

  float box_line_thickness = 1.0f;
  bool current_line_has_box = false;
  bool previous_line_had_wrapped_box = false;
  float current_line_height = line_height;

  size_t current_line_end = visible_next_line(&visibility, start_pos);

  // One pre-scan supplies both baseline geometry and box topology.
  size_t metric_run_cursor = 0;
  LineRenderMetrics line_metrics = measure_line_render_metrics(
      buffer, win ? &win->render_plan : NULL, start_pos, current_line_end,
      line_height, &visibility, &font_cache, &metric_run_cursor);
  float line_max_font_height = line_metrics.max_font_height;

  if (line_metrics.has_box) {
    y -= box_line_thickness;
    current_line_has_box = true;
  }

  float cursor_x = 0, cursor_y = 0, cursor_width = 0, cursor_height = 0;
  bool cursor_found = false;
  Color cursor_color;

  float bg_span_start_x = 0, bg_span_width = 0, bg_span_y = 0,
        bg_span_height = 0;
  Color bg_span_color = {0};
  bool has_bg_span = false;

  float box_span_start_x = 0, box_span_width = 0, box_span_y = 0,
        box_span_height = 0;
  Color box_span_color = {0};
  bool has_box_span = false;
  bool box_span_no_left = false, box_span_no_right = false;
  bool was_in_box = false;

  Face *last_drawn_face = NULL;
  Font *last_drawn_font = NULL;
  Color last_drawn_bg = base_bg;
  bool last_face_had_box = false;

  size_t i = start_pos;
  /* Words are kept together by the breaks that the rows are made from. */
  bool wrap_words = !truncate_lines && !win->is_minibuffer &&
                    buffer->wrap_cache.valid && buffer->wrap_cache.words;
  size_t next_break =
      wrap_words ? wrap_cache_next_break(buffer, start_pos) : SIZE_MAX;
  LineNumbers numbers = line_numbers_begin(win, start_pos);

  size_t face_run_end;
  size_t draw_run_cursor = 0;
  int current_face_id = prepared_face_id_and_next_change(
      buffer, win ? &win->render_plan : NULL, i, buf_len, &face_run_end,
      &draw_run_cursor);
  size_t face_run_start = i;
  double shader_now = getTime();
  if (buffer->shader_insert_event &&
      shader_now - buffer->shader_insert_event->time >
          GLEMAX_FACE_SHADER_EVENT_DURATION)
    buffer_shader_event_clear(&buffer->shader_insert_event);
  if (buffer->shader_delete_event &&
      shader_now - buffer->shader_delete_event->time >
          GLEMAX_FACE_SHADER_EVENT_DURATION)
    buffer_shader_event_clear(&buffer->shader_delete_event);

  /* Face and font are constant for the whole face run, so resolve them once
   * per run rather than per character: get_face_font() otherwise walks the
   * font registry (a strcmp per entry) for every character drawn. */
  Face *face = face_for_id(current_face_id, default_face);
  Font *char_font = render_font_for_face(&font_cache, face);
  if (!char_font)
    char_font = default_font;

  bool has_display_property = false;
  if (win) {
    if (win->display_property_buffer != buffer ||
        win->display_property_generation != property_generation) {
      TRACE_SCOPE(TRACE_DISPLAY_SCAN);
      win->display_property_present =
          char_property_used(buffer, g_sym.display);
      win->display_property_buffer = buffer;
      win->display_property_generation = property_generation;
    }
    has_display_property = win->display_property_present;
  } else {
    has_display_property = char_property_used(buffer, g_sym.display);
  }

  Lisp current_display_prop = has_display_property
                                  ? char_property_at(buffer, i, g_sym.display)
                                  : LISP_NIL;
  size_t display_run_end =
      has_display_property
          ? char_property_next_change(
                  buffer, i, g_sym.display,
                  i < vis_end_limit ? vis_end_limit : buf_len)
          : buf_len;

  size_t look_for_hidden = visibility.used ? i : SIZE_MAX;
  const size_t popup_anchor = popup_anchor_in(win);

  size_t next_run_end =
      face_run_end < display_run_end ? face_run_end : display_run_end;

  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, start_pos);
  uint32_t ch;
  bool deletion_event_drawn = false;
  float deletion_layout_offset = 0.0f;

  {
    TRACE_SCOPE(TRACE_RENDER_GLYPHS);
    while (i < buf_len) {
      if (i >= look_for_hidden) {
        bool dots;
        size_t visible = hidden_end(&visibility, i, &dots);
        if (visible > i) {
          /* With point in there the cursor is where it starts. */
          bool holds_point = point >= i && point < visible;
          float row_shift = (current_line_has_box ? box_line_thickness : 0) +
                            line_max_font_height - line_height;
          float dots_y = y - row_shift + char_font->descent * 2 -
                         default_font->descent;
          bool on_screen =
              y + current_line_height > window_bottom && y < window_top;
          if (holds_point) {
            cursor_x = x;
            cursor_y = dots_y - char_font->descent * 2;
            cursor_width = character_width(char_font, ' ');
            cursor_height = char_font->ascent + char_font->descent;
            cursor_color = get_face(FACE_CURSOR)->bg;
            cursor_found = true;
            if (draw_box_cursor && buffer->cursor.visible && on_screen)
              quad2D((vec2){cursor_x, cursor_y},
                     (vec2){cursor_width, cursor_height}, cursor_color);
          }
          if (dots) {
            if (on_screen)
              draw_ellipsis(buffer, x, dots_y, face, char_font,
                            holds_point && draw_box_cursor &&
                                buffer->cursor.visible);
            x += ellipsis_width(buffer, char_font);
          }
          if (numbers.digits)
            numbers.line += line_index_at_pos(buffer, visible) -
                            line_index_at_pos(buffer, i);
          i = visible;
          rope_iter_destroy(&iter);
          rope_iter_init(&iter, buffer->rope, i);
          if (i >= buf_len)
            break;
        }
        look_for_hidden = next_hidden(&visibility, i,
                                      i < vis_end_limit ? vis_end_limit
                                                        : buf_len);
      }
      if (!rope_iter_next_char(&iter, &ch))
        break;
      if (i == popup_anchor)
        popup_note_anchor(x);

      if (!deletion_event_drawn && buffer->shader_delete_event &&
          i == buffer->shader_delete_event->start) {
        const FaceShaderEditEvent *event = buffer->shader_delete_event;
        float deleted_width = draw_deleted_shader_event(
            buffer, event, default_face, &font_cache, x, y, event->start);
        if (deleted_width > 0.0f && !event->has_newline) {
          double age = getTime() - event->time;
          float progress = (float)(age / GLEMAX_FACE_SHADER_EVENT_DURATION);
          progress = progress < 0.0f ? 0.0f : progress > 1.0f ? 1.0f : progress;
          float eased = progress * progress * (3.0f - 2.0f * progress);
          deletion_layout_offset = deleted_width * (1.0f - eased);
          x += deletion_layout_offset;
        }
        deletion_event_drawn = true;
      }

      if (i >= next_run_end) {
        if (i >= face_run_end) {
          current_face_id = prepared_face_id_and_next_change(
              buffer, win ? &win->render_plan : NULL, i, buf_len, &face_run_end,
              &draw_run_cursor);
          face_run_start = i;
          face = face_for_id(current_face_id, default_face);
          char_font = render_font_for_face(&font_cache, face);
          if (!char_font)
            char_font = default_font;
        }
        if (has_display_property && i >= display_run_end) {
          current_display_prop = char_property_at(buffer, i, g_sym.display);
          display_run_end =
              char_property_next_change(
                  buffer, i, g_sym.display,
                  i < vis_end_limit ? vis_end_limit : buf_len);
        }
        next_run_end =
            face_run_end < display_run_end ? face_run_end : display_run_end;
      }

      float font_height = char_font->ascent + char_font->descent;

      float effective_font_height =
          face->box ? font_height + box_line_thickness * 2 : font_height;
      if (effective_font_height > current_line_height)
        current_line_height = effective_font_height;

      float char_width;
      bool is_control_char =
          (ch < 0x20 && ch != '\t' && ch != '\n') || ch == 0x7f;
      Character *cached_char_info = NULL;

      /* What a `display' string shows here instead of the character. */
      const char *shown = has_display_property &&
                                  lisp_is_string(current_display_prop)
                              ? display_string_at(buffer, i, char_font,
                                                  &char_width)
                              : NULL;
      if (shown) {
      } else if (ch == '\t') {
        char_width = tab_advance(&layout, x - line_start_x);
        if (lisp_is_pair(current_display_prop) &&
            lisp_is_symbol(lisp_car(current_display_prop)) &&
            lisp_is_eq(lisp_car(current_display_prop), g_sym.space)) {
          Lisp plist = lisp_cdr(current_display_prop);
          while (lisp_is_pair(plist) && lisp_is_pair(lisp_cdr(plist))) {
            Lisp key = lisp_car(plist);
            Lisp val = lisp_cadr(plist);
            if (lisp_is_eq(key, g_sym.align_to) && lisp_is_number(val)) {
              float target_x = start_x + (float)lisp_to_double(val);
              char_width = target_x - x;
              if (char_width < 0)
                char_width = 0;
            } else if (lisp_is_eq(key, g_sym.width_kw) && lisp_is_number(val)) {
              char_width = (float)lisp_to_double(val) * column_width;
            }
            plist = lisp_cddr(plist);
          }
        }
      } else if (is_control_char) {
        uint32_t visible = (ch == 0x7f) ? '?' : (ch + 64);
        char_width = character_width(char_font, '^') +
                     character_width(char_font, visible);
      } else {
        cached_char_info = font_get_character(char_font, ch);
        char_width = cached_char_info ? cached_char_info->ax : 0;
      }

      float acw = (ch == '\t' || shown)
                      ? char_width
                      : (cached_char_info ? cached_char_info->ax : char_width);

      bool at_cursor = (i == point);
      bool at_mark = mark_is_set && is_selected && visible_mark_mode &&
                     !transient_mark_mode && i == (size_t)buffer->region.mark &&
                     (size_t)buffer->region.mark != point;
      bool in_region = has_region && i >= region_start && i < region_end;
      if (in_region && has_rectangle && ch != '\n')
        in_region = x - line_start_x >= rectangle_left - 0.5f &&
                    x - line_start_x < rectangle_right - 0.5f;

      if (y < window_bottom - current_line_height)
        break;

      if (numbers.due && y < window_top) {
        float slot = line_max_font_height - line_height;
        line_numbers_draw(&numbers, default_font, start_x,
                          (current_line_has_box ? y - box_line_thickness : y) -
                              slot + default_font->descent);
      }

      // NEWLINE
      if (ch == '\n') {
        if (has_bg_span) {
          draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                               bg_span_height, bg_span_color);
          has_bg_span = false;
        }
        // The renderer clips the actual quad to the content viewport.
        // Keep a line alive while any part of its line slot overlaps the
        // viewport so the final row is allowed to be half visible when a
        // split modeline is dragged through it.
        if (y + current_line_height > window_bottom && y < window_top) {
          if (in_region && region_face && (region_extend || has_rectangle)) {
            /* A rectangle goes on past the end of a short line. */
            float ext_x = has_rectangle
                              ? fmaxf(x, line_start_x + rectangle_left)
                              : x;
            float ext_width =
                (has_rectangle ? line_start_x + rectangle_right : max_x) -
                ext_x;
            if (ext_width > 0)
              draw_background_span(ext_x,
                                   y - current_line_height +
                                       (default_font->descent * 3.4f) - 3.0f,
                                   ext_width, current_line_height,
                                   region_face->bg);
          } else {
            draw_face_extension(x, y, current_line_height, max_x, face, char_font, face->bg,
                                box_line_thickness, face->box);
          }
        }
        if (has_box_span) {
          flush_box_span(box_span_start_x, box_span_y, box_span_width,
                         box_span_height, box_span_color, box_line_thickness,
                         box_span_no_left, false);
          has_box_span = false;
        }

        if (at_cursor) {
          bool wide_nl_cursor = lisp_get_bool("wide-newline-cursor", false);
          float nl_base_y = current_line_has_box ? y - box_line_thickness : y;
          float default_font_height =
              default_font->ascent + default_font->descent;
          float nl_draw_y = nl_base_y -
                            (line_max_font_height - default_font_height) +
                            (char_font->descent * 2 - default_font->descent);
          cursor_x = face->box ? x + box_line_thickness : x;
          cursor_y = nl_draw_y - char_font->descent * 2;

          if (wide_nl_cursor) {
            // find line start by scanning back from i
            size_t line_start = i;
            while (line_start > 0) {
              uint32_t pc = rope_char_at(buffer->rope, line_start - 1);
              if (pc == '\n')
                break;
              line_start--;
            }
            float max_cw = 0;
            rope_iter_t si;
            rope_iter_init(&si, buffer->rope, line_start);
            size_t sp = line_start;
            uint32_t sc;
            while (rope_iter_next_char(&si, &sc) && sc != '\n' && sp < i) {
              size_t run_end;
              int sfid = get_face_id_and_next_change(buffer, sp, i, &run_end);
              Face *sf = get_face(sfid);
              Font *sfn =
                  sf ? render_font_for_face(&font_cache, sf) : default_font;
              if (!sfn)
                sfn = default_font;
              Character *sci = font_get_character(sfn, sc);
              float scw = sci ? sci->ax : 0;
              if (scw > max_cw)
                max_cw = scw;
              sp++;
            }
            rope_iter_destroy(&si);
            Character *spc = font_get_character(char_font, ' ');
            cursor_width =
                max_cw > 0 ? max_cw : (spc ? spc->ax : char_font->ascent);
          } else {
            Character *sp = font_get_character(char_font, ' ');
            cursor_width = sp ? sp->ax : char_font->ascent;
          }

          cursor_height = line_max_font_height;
          cursor_color = get_face(FACE_CURSOR)->bg;
          cursor_found = true;
          if (draw_box_cursor && buffer->cursor.visible &&
              y + current_line_height > window_bottom && y < window_top)
            quad2D((vec2){cursor_x, cursor_y},
                   (vec2){cursor_width, cursor_height}, cursor_color);
        }

        if (at_mark && y + current_line_height > window_bottom &&
            y < window_top) {
          float mx = face->box ? x + box_line_thickness : x;
          float my = y - char_font->descent * 2;
          Character *sp = font_get_character(char_font, ' ');
          float mw = sp ? sp->ax : char_font->ascent;
          quad2D((vec2){mx, my}, (vec2){mw, font_height},
                 get_face(FACE_VISIBLE_MARK)->bg);
        }

        x = line_start_x;
        y -= current_line_height;
        if (previous_line_had_wrapped_box)
          y -= box_line_thickness * 2;
        current_line_height = line_height;
        current_line_has_box = false;
        was_in_box = false;
        box_span_no_left = false;
        box_span_no_right = false;
        previous_line_had_wrapped_box = false;
        last_drawn_face = NULL;
        last_drawn_font = NULL;
        last_drawn_bg = base_bg;
        last_face_had_box = false;

        current_line_end = visible_next_line(&visibility, i + 1);
        // Pre-scan next line once for both font and box geometry.
        line_metrics = measure_line_render_metrics(
            buffer, win ? &win->render_plan : NULL, i + 1, current_line_end,
            line_height, &visibility, &font_cache,
            &metric_run_cursor);
        line_max_font_height = line_metrics.max_font_height;
        if (line_metrics.has_box) {
          y -= box_line_thickness;
          current_line_has_box = true;
        }
        line_numbers_next(&numbers);

        // ══════════════════════════════════════════════════════════════════════
        // NORMAL CHARACTER
        // ══════════════════════════════════════════════════════════════════════
      } else {
        if (truncate_lines) {
          if (x > max_x) {
            if (has_bg_span) {
              draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                                   bg_span_height, bg_span_color);
              has_bg_span = false;
            }
            if (last_drawn_face && y + current_line_height > window_bottom &&
                y < window_top)
              draw_face_extension(x, y, current_line_height, max_x, last_drawn_face, last_drawn_font,
                                  last_drawn_bg, box_line_thickness,
                                  last_face_had_box);
            if (has_box_span) {
              flush_box_span(box_span_start_x, box_span_y, box_span_width,
                             box_span_height, box_span_color,
                             box_line_thickness, box_span_no_left, false);
              has_box_span = false;
            }

            // Draw truncation arrow on the right fringe.
            if (y + current_line_height > window_bottom && y < window_top) {
              FringeIndicatorPair trunc =
                  fringe_resolve_indicator(buffer, FRINGE_IND_TRUNCATION);
              fringe_draw_pair(trunc, false, true, win, y, current_line_height);
            }

            size_t next = visible_next_line(&visibility, i);
            if (next > buf_len || rope_char_at(buffer->rope, next - 1) != '\n')
              break;
            if (numbers.digits)
              numbers.line += line_index_at_pos(buffer, next) -
                              line_index_at_pos(buffer, i) - 1;
            i = next - 1; // The newline
            rope_iter_destroy(&iter);
            rope_iter_init(&iter, buffer->rope, next);
            look_for_hidden = visibility.used ? next : SIZE_MAX;
            {
              x = line_start_x;
              y -= current_line_height;
              if (previous_line_had_wrapped_box)
                y -= box_line_thickness * 2;
              current_line_height = line_height;
              current_line_has_box = false;
              was_in_box = false;
              box_span_no_left = false;
              box_span_no_right = false;
              previous_line_had_wrapped_box = false;
              last_drawn_face = NULL;
              last_drawn_font = NULL;
              last_drawn_bg = base_bg;
              last_face_had_box = false;
              current_line_end = visible_next_line(&visibility, i + 1);
              line_metrics = measure_line_render_metrics(
                  buffer, win ? &win->render_plan : NULL, i + 1,
                  current_line_end, line_height, &visibility,
                  &font_cache, &metric_run_cursor);
              line_max_font_height = line_metrics.max_font_height;
              if (line_metrics.has_box) {
                y -= box_line_thickness;
                current_line_has_box = true;
              }
              line_numbers_next(&numbers);
            }
            i = next;
            continue;
          }
          if (x + char_width < start_x) {
            x += char_width;
            i++;
            continue;
          }
        } else {
          if (wrap_words ? i >= next_break : x + char_width > max_x) {
            if (wrap_words)
              next_break = wrap_cache_next_break(buffer, i);
            bool wcb = face->box;
            if (has_bg_span) {
              draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                                   bg_span_height, bg_span_color);
              has_bg_span = false;
            }
            if (last_drawn_face && y + current_line_height > window_bottom &&
                y < window_top)
              draw_face_extension(x, y, current_line_height, max_x, last_drawn_face, last_drawn_font,
                                  last_drawn_bg, box_line_thickness,
                                  last_face_had_box);
            if (has_box_span) {
              flush_box_span(box_span_start_x, box_span_y, box_span_width,
                             box_span_height, box_span_color,
                             box_line_thickness, box_span_no_left, wcb);
              has_box_span = false;
            }

            // Right-curly goes on the line that just wrapped (current y, right
            // fringe). Left-curly  goes on the new visual line     (y after
            // decrement, left fringe).
            if (!wrap_words && y + current_line_height > window_bottom &&
                y < window_top) {
              FringeIndicatorPair cont =
                  fringe_resolve_indicator(buffer, FRINGE_IND_CONTINUATION);
              fringe_draw_pair(cont, false, true, win, y, current_line_height);
            }
            if (!wrap_words) {
              float next_y = y - current_line_height;
              if (next_y + line_height > window_bottom && next_y < window_top) {
                FringeIndicatorPair cont =
                    fringe_resolve_indicator(buffer, FRINGE_IND_CONTINUATION);
                fringe_draw_pair(cont, true, false, win, next_y, line_height);
              }
            }

            x = start_x;
            y -= current_line_height;
            current_line_height = line_height;
            // Re-scan the remaining portion once for the new visual line.
            line_metrics = measure_line_render_metrics(
                buffer, win ? &win->render_plan : NULL, i, current_line_end,
                line_height, &visibility, &font_cache,
                &metric_run_cursor);
            line_max_font_height = line_metrics.max_font_height;
            if (wcb) {
              previous_line_had_wrapped_box = true;
              current_line_has_box = true;
              y -= 2 * box_line_thickness;
              box_span_no_left = true;
            } else {
              previous_line_had_wrapped_box = false;
              current_line_has_box = false;
              was_in_box = false;
              box_span_no_left = false;
              if (line_metrics.has_box) {
                y -= box_line_thickness;
                current_line_has_box = true;
              }
            }
            box_span_no_right = false;
            if (y < window_bottom - current_line_height)
              break;
          }
        }

        Color char_color = face->fg;
        Color bg_color = face->bg;
        bool needs_bg = !color_equals(bg_color, base_bg);

        if (in_region && region_face) {
          bg_color = region_face->bg;
          char_color = region_face->fg;
          needs_bg = true;
        }

        if ((ch == ' ' || ch == '\t') && !in_region &&
            is_trailing_whitespace(&trailing, buffer, i, point)) {
          bg_color = get_face(face_id_from_name("trailing-whitespace"))->bg;
          needs_bg = true;
        }

        if (at_cursor) {
          Character *sp = font_get_character(char_font, ' ');
          float face_space_width = sp ? sp->ax : char_font->ascent;
          cursor_width = (ch == '\t' && stretch_cursor) ? char_width
                         : stretch_cursor               ? acw
                                                        : face_space_width;
          cursor_height = font_height;
          cursor_color =
              (crystal_point_mode && ch != '\n' && ch != ' ' && ch != '\t')
                  ? (is_control_char ? get_face(FACE_ESCAPE_GLYPH)->fg
                                     : face->fg)
                  : get_face(FACE_CURSOR)->bg;
          cursor_found = true;
          if (draw_box_cursor && buffer->cursor.visible)
            char_color = in_region ? region_face->bg : face->bg;
          needs_bg = !color_equals(bg_color, base_bg);
        } else if (at_mark && !in_region) {
          bg_color = get_face(FACE_VISIBLE_MARK)->bg;
          char_color = base_bg;
          needs_bg = true;
        }

        float draw_x = x;
        // Baseline-align: shift tall fonts down so all glyphs share the same
        // baseline at the bottom of the line slot. line_max_font_height is
        // pre-scanned so this is exact even for the first character on a line.
        float base_y = current_line_has_box ? y - box_line_thickness : y;
        float default_font_height =
            default_font->ascent + default_font->descent;
        float draw_y = base_y - (line_max_font_height - default_font_height) +
                       (char_font->descent * 2 - default_font->descent);

        if (face->box) {
          if (!was_in_box)
            x += box_line_thickness;
          draw_x = x;
        } else if (was_in_box) {
          if (has_box_span) {
            flush_box_span(box_span_start_x, box_span_y, box_span_width,
                           box_span_height, box_span_color, box_line_thickness,
                           box_span_no_left, false);
            has_box_span = false;
          }
          x += box_line_thickness;
          was_in_box = false;
          box_span_no_left = false;
          draw_x = x;
        }

        if (at_cursor) {
          cursor_x = draw_x;
          cursor_y = draw_y - char_font->descent * 2;
          if (draw_box_cursor && buffer->cursor.visible &&
              y + current_line_height > window_bottom && y < window_top)
            quad2D((vec2){cursor_x, cursor_y},
                   (vec2){cursor_width, cursor_height}, cursor_color);
        }

        if (at_mark && !in_region && y + current_line_height > window_bottom &&
            y < window_top) {
          Character *sp = font_get_character(char_font, ' ');
          float mw = sp ? sp->ax : char_font->ascent;
          quad2D((vec2){draw_x, draw_y - char_font->descent * 2},
                 (vec2){mw, font_height}, get_face(FACE_VISIBLE_MARK)->bg);
        }

        const FaceShaderEditEvent *insert_event = buffer->shader_insert_event;
        bool inserted = insert_event && i >= insert_event->start &&
                        i - insert_event->start < insert_event->count;
        bool needs_shader_data =
            face &&
            (face->shader_id != 0 || (inserted && face->shader_on_insert != 0));
        ObsFaceShaderData shader_storage;
        ObsFaceShaderData *shader_data = NULL;
        ObsFaceShaderData background_storage;
        const ObsFaceShaderData *background_shader_data = NULL;
        if (needs_shader_data) {
          redraw_soon(); // Shaders move
          shader_storage = make_live_face_shader_data(
              buffer, face, i, face_run_start, ch, is_control_char ? 1u : 0u);
          shader_data = &shader_storage;
          background_storage = shader_storage;
          background_storage.flags &= ~(OBS_FACE_SHADER_TARGET_FOREGROUND |
                                        OBS_FACE_SHADER_TARGET_BACKGROUND);
          if (face->shader_target & OBS_FACE_SHADER_TARGET_BACKGROUND)
            background_storage.flags |= OBS_FACE_SHADER_TARGET_BACKGROUND;
          background_shader_data = &background_storage;
        }

        if (y + current_line_height > window_bottom && y < window_top) {
          draw_wide_glyph_before(draw_x, draw_y);

          if (needs_bg &&
              (!at_cursor || !draw_box_cursor || !buffer->cursor.visible)) {
            float bg_x = draw_x;
            float bg_y, bg_h, bg_w;
            if (face->box) {
              bg_y = draw_y - char_font->descent * 2 - box_line_thickness;
              bg_h = font_height + box_line_thickness * 2;
              bg_w = acw;
            } else {
              bg_y = draw_y - char_font->descent * 2;
              bg_h = font_height;
              bg_w = char_width;
            }
            if (in_region) {
              bg_y = base_y - line_max_font_height +
                     (default_font->descent * 3.4) - 3.0f;
              bg_h = line_max_font_height;
              bg_w = char_width;
            }
            if (has_bg_span && color_equals(bg_color, bg_span_color) &&
                bg_y == bg_span_y && bg_h == bg_span_height &&
                fabsf(bg_x - (bg_span_start_x + bg_span_width)) < 0.5f) {
              bg_span_width += bg_w;
            } else {
              if (has_bg_span)
                draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                                     bg_span_height, bg_span_color);
              bg_span_start_x = bg_x;
              bg_span_y = bg_y;
              bg_span_width = bg_w;
              bg_span_height = bg_h;
              bg_span_color = bg_color;
              has_bg_span = true;
            }
            // Flush immediately so the background quad is submitted
            // before the glyph draw below — backgrounds must precede text.
            draw_background_span_with_face(
                bg_span_start_x, bg_span_y, bg_span_width, bg_span_height,
                bg_span_color, background_shader_data);
            has_bg_span = false;
          } else if (has_bg_span) {
            draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                                 bg_span_height, bg_span_color);
            has_bg_span = false;
          }

          if (face->box) {
            float box_y = draw_y - char_font->descent * 2 - box_line_thickness;
            float box_h = font_height + box_line_thickness * 2;
            Color cbc = face->box_color;

            if (!was_in_box) {
              if (has_box_span) {
                flush_box_span(box_span_start_x, box_span_y, box_span_width,
                               box_span_height, box_span_color,
                               box_line_thickness, box_span_no_left,
                               box_span_no_right);
                has_box_span = false;
              }
              bool snl = box_span_no_left;
              box_span_start_x = snl ? x : (x - box_line_thickness);
              box_span_y = box_y;
              box_span_height = box_h;
              box_span_color = cbc;
              box_span_width =
                  acw + box_line_thickness + (snl ? 0 : box_line_thickness);
              box_span_no_left = snl;
              box_span_no_right = false;
              has_box_span = true;
            } else {
              if (has_box_span && color_equals(cbc, box_span_color) &&
                  box_y == box_span_y && box_h == box_span_height) {
                box_span_width += acw;
              } else {
                if (has_box_span)
                  flush_box_span(box_span_start_x, box_span_y, box_span_width,
                                 box_span_height, box_span_color,
                                 box_line_thickness, box_span_no_left,
                                 box_span_no_right);
                box_span_start_x = x - box_line_thickness;
                box_span_y = box_y;
                box_span_width = acw + box_line_thickness * 2;
                box_span_height = box_h;
                box_span_color = cbc;
                box_span_no_left = false;
                box_span_no_right = false;
                has_box_span = true;
              }
            }

            if (shown) {
              draw_display_string(shown, draw_x, draw_y, face, char_font,
                                  char_color);
            } else if (ch != '\t') {
              if (is_control_char) {
                Face *ef = get_face(FACE_ESCAPE_GLYPH);
                Color efg = ef ? ef->fg : char_color;
                uint32_t vis = (ch == 0x7f) ? '?' : (ch + 64);
                Color cc =
                    (at_cursor && draw_box_cursor && buffer->cursor.visible)
                        ? face->bg
                        : efg;
                if (shader_data) {
                  shader_data->codepoint = '^';
                  shader_data->flags |= 1u;
                }
                float a1 = draw_character_with_face(
                    '^', draw_x, draw_y, face, char_font, cc, false, char_color,
                    false, char_color, shader_data);
                if (shader_data) {
                  shader_data->codepoint = vis;
                  shader_data->run_offset++;
                }
                draw_character_with_face(
                    vis, draw_x + a1, draw_y, face, char_font, efg,
                    face->underline, face->underline_color,
                    face->strike_through, face->strike_through_color,
                    shader_data);
              } else {
                draw_character_with_face(
                    ch, draw_x, draw_y, face, char_font, char_color,
                    face->underline, face->underline_color,
                    face->strike_through, face->strike_through_color,
                    shader_data);
              }
            } else if (face->underline || face->strike_through) {
              if (face->underline)
                quad2D((vec2){draw_x, draw_y}, (vec2){char_width, 1.f},
                       face->underline_color);
              if (face->strike_through)
                quad2D((vec2){draw_x, draw_y}, (vec2){char_width, 1.f},
                       face->strike_through_color);
            }

            x += acw;
            was_in_box = true;
            last_drawn_face = face;
            last_drawn_font = char_font;
            last_drawn_bg = bg_color;
            last_face_had_box = true;

          } else {
            if (shown) {
              draw_display_string(shown, draw_x, draw_y, face, char_font,
                                  char_color);
              x += char_width;
            } else if (ch != '\t') {
              if (is_control_char) {
                Face *ef = get_face(FACE_ESCAPE_GLYPH);
                Color efg = ef ? ef->fg : char_color;
                uint32_t vis = (ch == 0x7f) ? '?' : (ch + 64);
                Color cc =
                    (at_cursor && draw_box_cursor && buffer->cursor.visible)
                        ? face->bg
                        : efg;
                if (shader_data) {
                  shader_data->codepoint = '^';
                  shader_data->flags |= 1u;
                }
                float a1 = draw_character_with_face(
                    '^', draw_x, draw_y, face, char_font, cc, false, char_color,
                    false, char_color, shader_data);
                if (shader_data) {
                  shader_data->codepoint = vis;
                  shader_data->run_offset++;
                }
                float a2 = draw_character_with_face(
                    vis, draw_x + a1, draw_y, face, char_font, efg,
                    face->underline, face->underline_color,
                    face->strike_through, face->strike_through_color,
                    shader_data);
                x += a1 + a2;
              } else {
                x += draw_character_with_face(
                    ch, draw_x, draw_y, face, char_font, char_color,
                    face->underline, face->underline_color,
                    face->strike_through, face->strike_through_color,
                    shader_data);
              }
            } else {
              if (face->underline) {
                float uly, ult;
                if (g_ul.underline_at_descent_line)
                  uly = draw_y - char_font->descent * 2;
                else if (g_ul.use_underline_pos)
                  uly = draw_y - char_font->descent -
                        char_font->underline_position;
                else
                  uly = draw_y - char_font->descent -
                        g_ul.underline_minimum_offset;
                ult = g_ul.use_underline_pos ? char_font->underline_thickness
                                             : 1.f;
                quad2D((vec2){draw_x, uly}, (vec2){char_width, ult},
                       face->underline_color);
              }
              if (face->strike_through)
                quad2D((vec2){draw_x, draw_y}, (vec2){char_width, 1.f},
                       face->strike_through_color);
              x += char_width;
            }
            last_drawn_face = face;
            last_drawn_font = char_font;
            last_drawn_bg = bg_color;
            last_face_had_box = false;
          }

        } else if (y + current_line_height > window_bottom) {
          if (face->box) {
            if (!was_in_box)
              x += box_line_thickness;
            x += acw;
            was_in_box = true;
          } else {
            if (was_in_box) {
              x += box_line_thickness;
              was_in_box = false;
              box_span_no_left = false;
            }
            x += char_width;
          }
          last_drawn_face = face;
          last_drawn_font = char_font;
          last_drawn_bg = bg_color;
          last_face_had_box = face->box;
        }
      }
      i++;
    }
  }

  if (!deletion_event_drawn && buffer->shader_delete_event &&
      buffer->shader_delete_event->start == i) {
    draw_deleted_shader_event(buffer, buffer->shader_delete_event, default_face,
                              &font_cache, x, y,
                              buffer->shader_delete_event->start);
    deletion_event_drawn = true;
  }

  if (has_bg_span)
    draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                         bg_span_height, bg_span_color);
  if (last_drawn_face && y + current_line_height > window_bottom &&
      y < window_top)
    draw_face_extension(x, y, current_line_height, max_x, last_drawn_face, last_drawn_font,
                        last_drawn_bg, box_line_thickness, last_face_had_box);
  if (has_box_span)
    flush_box_span(box_span_start_x, box_span_y, box_span_width,
                   box_span_height, box_span_color, box_line_thickness,
                   box_span_no_left, false);
  draw_wide_glyph_before(INFINITY, 0);
  rope_iter_destroy(&iter);

  // Emit empty-line fringe indicators for visual lines below the buffer end.
  if (lisp_get_bool("indicate-empty-lines", false)) {
    FringeIndicatorPair empty =
        fringe_resolve_indicator(buffer, FRINGE_IND_EMPTY_LINE);
    if (empty.left || empty.right) {
      float ey = y;
      while (ey >= window_bottom) {
        if (ey <= window_top)
          fringe_draw_pair(empty, true, false, win, ey, line_height);
        ey -= line_height;
      }
    }
  }

  if (point >= buf_len) {
    int fid = get_text_property_face(buffer, point);
    Face *eob_face = get_face(fid);
    Font *cf =
        eob_face ? render_font_for_face(&font_cache, eob_face) : default_font;
    if (!cf)
      cf = default_font;
    float eob_base_y = current_line_has_box ? y - box_line_thickness : y;
    float default_font_height = default_font->ascent + default_font->descent;
    float eob_draw_y = eob_base_y -
                       (line_max_font_height - default_font_height) +
                       (cf->descent * 2 - default_font->descent);
    cursor_x = x;
    cursor_y = eob_draw_y - cf->descent * 2;
    Character *sp = font_get_character(cf, ' ');
    cursor_width = sp ? sp->ax : cf->ascent;
    cursor_height = line_max_font_height;
    cursor_color = get_face(FACE_CURSOR)->bg;
    cursor_found = true;
    if (draw_box_cursor && buffer->cursor.visible &&
        eob_base_y >= window_bottom && eob_base_y <= window_top)
      quad2D((vec2){cursor_x, cursor_y}, (vec2){cursor_width, cursor_height},
             cursor_color);
  }

  buffer->cursor.x = cursor_x;
  buffer->cursor.y = cursor_y;
  if (cursor_found && win == selected_frame->wm.selected)
    popup_note_cursor(cursor_x, cursor_y, cursor_height);

  if (!cursor_found) {
    renderer2D_clear_clip_rect();
    return;
  }
  if (win && win->is_minibuffer && !selected_frame->wm.minibuffer_active) {
    renderer2D_clear_clip_rect();
    return;
  }

  // A split can leave a non-selected window with a point at the same
  // buffer position as its sibling while its scroll is being clamped.  Do
  // not paint that window's cursor merely because a cursor geometry was
  // computed; the cursor must overlap the actual content area.
  bool cursor_in_view =
      cursor_y + cursor_height >= window_bottom && cursor_y <= window_top;
  if (should_draw_filled) {
    if (!buffer->cursor.selection_dragging && blink_cursor_mode &&
        buffer->cursor.blink_count < blink_cursor_blinks) {
      double now = getTime();
      double interval =
          buffer->cursor.visible ? blink_cursor_interval : blink_cursor_delay;
      if (now - buffer->cursor.last_blink >= interval) {
        buffer->cursor.visible = !buffer->cursor.visible;
        buffer->cursor.last_blink = now;
        if (buffer->cursor.visible)
          buffer->cursor.blink_count++;
      }
      if (buffer->cursor.blink_count < blink_cursor_blinks)
        redraw_at(buffer->cursor.last_blink + (buffer->cursor.visible
                                                   ? blink_cursor_interval
                                                   : blink_cursor_delay));
    }
    if (cursor_in_view && buffer->cursor.visible && shape.kind == CURSOR_BAR)
      quad2D((vec2){cursor_x, cursor_y}, (vec2){shape.size, cursor_height},
             cursor_color);
    else if (cursor_in_view && buffer->cursor.visible &&
             shape.kind == CURSOR_HBAR)
      quad2D((vec2){cursor_x, cursor_y}, (vec2){cursor_width, shape.size},
             cursor_color);
  }
  if (shape.kind != CURSOR_NONE &&
      (!should_draw_filled ||
       (shape.kind == CURSOR_HOLLOW && buffer->cursor.visible))) {
    if (is_selected || buffer->cursor.selection_dragging) {
      buffer->cursor.visible = true;
      buffer->cursor.blink_count = 0;
    }
    if (cursor_in_view && (is_selected || cursor_in_non_selected)) {
      float bw = 1.f;
      quad2D((vec2){cursor_x, cursor_y + cursor_height - bw},
             (vec2){cursor_width, bw}, cursor_color);
      quad2D((vec2){cursor_x, cursor_y}, (vec2){cursor_width, bw},
             cursor_color);
      quad2D((vec2){cursor_x, cursor_y}, (vec2){bw, cursor_height},
             cursor_color);
      quad2D((vec2){cursor_x + cursor_width - bw, cursor_y},
             (vec2){bw, cursor_height}, cursor_color);
    }
  }

  renderer2D_clear_clip_rect();
}

#include "buffer.h"
#include "buffer_edit.h"
#include "faces.h"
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
#include "wrap_index.h"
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

bool argument_manually_set = false;

Lisp last_command = NULL;
Lisp last_command_event = NULL;
bool last_command_was_kill = false;

bool is_kill_command(Lisp proc) {
  return lisp_is_proc_named(proc, "kill-word") ||
         lisp_is_proc_named(proc, "backward-kill-word") ||
         lisp_is_proc_named(proc, "kill-line") ||
         lisp_is_proc_named(proc, "kill-sexp") ||
         lisp_is_proc_named(proc, "kill-region") ||
         lisp_is_proc_named(proc, "copy-region-as-kill");
}

bool is_kill_command_name(const char *name) {
  return name &&
         (strcmp(name, "kill-word") == 0 ||
          strcmp(name, "backward-kill-word") == 0 ||
          strcmp(name, "kill-line") == 0 || strcmp(name, "kill-sexp") == 0 ||
          strcmp(name, "kill-region") == 0 ||
          strcmp(name, "copy-region-as-kill") == 0);
}

Buffer *buffer_create(const char *name) {
  Buffer *buffer = (Buffer *)malloc(sizeof(Buffer));
  if (!buffer)
    return NULL;
  buffer->foreign_generation = foreign_lifetime_register(buffer);

  buffer->name = strdup(name);
  buffer->rope = rope_new();
  buffer->pt = 0;
  buffer->cursor.x = 0;
  buffer->cursor.y = 0;
  buffer->cursor.visible = true;
  buffer->cursor.selection_dragging = false;
  buffer->cursor.last_blink = 0.0;
  buffer->cursor.blink_count = 0;
  buffer->region.active = false;
  buffer->region.mark = -1;
  textprop_store_init(&buffer->props);
  buffer->ts_state = NULL;
  buffer->markers = NULL;
  buffer->edit_transaction_depth = 0;
  buffer->edit_transaction_changed = false;

  buffer->newline_cache.newline_positions = NULL;
  buffer->newline_cache.count = 0;
  buffer->newline_cache.capacity = 0;
  buffer->newline_cache.valid = false;
  buffer->newline_cache.last_line = 0;
  buffer->newline_cache.last_pos = 0;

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

  // Set default-directory buffer-local to cwd (with trailing slash)
  char cwd[PATH_MAX];
  char dir[PATH_MAX + 1];
  if (getcwd(cwd, sizeof(cwd)) != NULL) {
    size_t len = strlen(cwd);
    memcpy(dir, cwd, len);
    if (cwd[len - 1] != '/') {
      dir[len] = '/';
      dir[len + 1] = '\0';
    } else {
      dir[len] = '\0';
    }
  } else {
    strcpy(dir, "./");
  }

  Lisp dd_sym = lisp_from_locale_symbol("default-directory");
  Lisp dd_val = lisp_from_locale_string(dir);

  // Ensure the module variable exists so Scheme can resolve it as a bare
  // variable. If init.mon hasn't loaded yet (early buffer creation), we create
  // it ourselves. If it already exists from defvar-local, this just updates it.
  /* Definition consumes its reference; retain our local reference until
   * the buffer-local binding has also borrowed the value. */
  lisp_c_define("default-directory", lisp_own(dd_val));

  // Also set it as a proper buffer-local in this buffer's alist
  buffer_set(dd_sym, dd_val, buffer);
  lisp_drop(&dd_sym);
  lisp_drop(&dd_val);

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
  marker_detach_buffer(buffer);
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

  // Update selected window to point to new buffer
  if (selected_frame->wm.selected) {
    selected_frame->wm.selected->buffer = buf;
    selected_frame->wm.selected->point = buf->pt;
  }
}

Buffer *other_buffer() {
  if (!current_buffer || !current_buffer->next)
    return current_buffer;

  Buffer *buf = current_buffer->next;
  Buffer *minibuf = selected_frame->wm.minibuffer_window->buffer;

  // Skip minibuffer and return to start if needed
  while (buf != current_buffer) {
    if (buf != minibuf) {
      return buf;
    }
    buf = buf->next;
  }

  return current_buffer;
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

void do_kill_buffer(Buffer *buf) {
  if (!buf || buffer_is_minibuffer(buf))
    return;

  // Find a valid replacement shared by every frame that displayed BUF.
  Buffer *replacement = buf->next;
  while (replacement == buf || buffer_is_minibuffer(replacement)) {
    replacement = replacement->next;
    if (replacement == buf) {
      replacement = buffer_create("*scratch*");
      break;
    }
  }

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
          leaves[i]->buffer = replacement;
          leaves[i]->point = replacement->pt;
        }
      }
      f = frame_next(f);
    } while (f && f != head);
  }

  if (buf == current_buffer)
    set_buffer(replacement);

  buffer_destroy(buf);
}

void kill_buffer() { do_kill_buffer(current_buffer); }

void kill_current_buffer() { do_kill_buffer(current_buffer); }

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
  size_t old_pt = current_buffer ? current_buffer->pt : 0;
  Window *window = selected_frame ? selected_frame->wm.selected : NULL;
  current_buffer->pt = new_pt;
  if (window) {
    size_t old_window_pt = window->point;
    window->point = new_pt;
    wm_note_point_change(window, current_buffer, old_window_pt, new_pt);
  }
  (void)old_pt;
}

size_t goto_char(size_t pos) {
  set_point(clip_to_bounds(0, pos, rope_char_length(current_buffer->rope)));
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
  return LISP_UNSPECIFIED;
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
  undo_record_position(target, old_point);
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

static inline void newline_cache_ensure(Buffer *buf) {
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

void wrap_cache_invalidate(Buffer *buf) {
  buf->wrap_cache.valid = false;
  buf->wrap_cache.count = 0;
}

void wrap_cache_ensure(Buffer *buf, float window_width, float max_x) {
  TRACE_SCOPE(TRACE_WRAP_CACHE);
  Face *default_face = get_face(FACE_DEFAULT);
  Font *default_font =
      default_face ? get_buffer_face_font(buf, default_face) : NULL;
  if (!default_font)
    return;

  WrapCache *cache = &buf->wrap_cache;
  if (cache->valid && cache->cached_window_width == window_width &&
      cache->cached_font == default_font)
    return;

  cache->count = 0;

  float x = 0;

  rope_iter_t iter;
  rope_iter_init(&iter, buf->rope, 0);
  uint32_t ch;
  size_t i = 0;

  while (rope_iter_next_char(&iter, &ch)) {
    if (ch == '\n') {
      x = 0;
    } else {
      Character *ci = font_get_character(default_font, ch);
      float char_width = ci ? ci->ax : 0;
      if (x + char_width > max_x) {
        if (cache->count >= cache->capacity) {
          size_t capacity = cache->capacity ? cache->capacity : 1024;
          if (capacity > SIZE_MAX / 2 ||
              capacity * 2 > SIZE_MAX / sizeof(size_t)) {
            rope_iter_destroy(&iter);
            wrap_cache_invalidate(buf);
            return;
          }
          capacity *= 2;
          size_t *positions =
              realloc(cache->wrap_positions, capacity * sizeof(*positions));
          if (!positions) {
            rope_iter_destroy(&iter);
            wrap_cache_invalidate(buf);
            return;
          }
          cache->wrap_positions = positions;
          cache->capacity = capacity;
        }
        cache->wrap_positions[cache->count++] = i;
        x = char_width;
      } else {
        x += char_width;
      }
    }
    i++;
  }
  rope_iter_destroy(&iter);

  cache->valid = true;
  cache->cached_window_width = window_width;
  cache->cached_font = default_font;
}

// Returns the visual line number (0-based) at char_pos,
// counting both logical newlines and visual wraps before it.
size_t wrap_cache_visual_line_at(Buffer *buf, size_t char_pos) {
  WrapCache *cache = &buf->wrap_cache;
  newline_cache_ensure(buf);
  return wrap_index_visual_line_at(buf->newline_cache.newline_positions,
                                   buf->newline_cache.count,
                                   cache->valid ? cache->wrap_positions : NULL,
                                   cache->valid ? cache->count : 0, char_pos);
}

size_t wrap_cache_line_start_at(Buffer *buf, size_t visual_line) {
  WrapCache *cache = &buf->wrap_cache;
  newline_cache_ensure(buf);
  return wrap_index_line_start(buf->newline_cache.newline_positions,
                               buf->newline_cache.count,
                               cache->valid ? cache->wrap_positions : NULL,
                               cache->valid ? cache->count : 0, visual_line);
}

/// ARG

static int cached_prefix_arg = 1;
static bool cached_prefix_arg_set;
static bool cached_raw_prefix_arg;
static uint64_t prefix_arg_fast_read_count;
static LispBindingCache prefix_arg_binding;
static LispBindingCache raw_prefix_arg_binding;

void editor_prefix_arg_cache_update(Lisp symbol, Lisp value) {
  if (!lisp_is_symbol(symbol))
    return;
  const char *name = lisp_symbol_name(symbol);
  if (!name)
    return;
  if (strcmp(name, "raw-prefix-arg") == 0) {
    cached_raw_prefix_arg = lisp_true_p(value);
    return;
  }
  if (strcmp(name, "prefix-arg") != 0)
    return;
  if (lisp_is_integer(value)) {
    cached_prefix_arg = lisp_to_int(value);
    cached_prefix_arg_set = true;
  } else {
    cached_prefix_arg = 1;
    cached_prefix_arg_set = !lisp_nil_p(value);
  }
}

void editor_reset_prefix_arg_profile(void) { prefix_arg_fast_read_count = 0; }

uint64_t editor_prefix_arg_fast_reads(void) {
  return prefix_arg_fast_read_count;
}

// TODO Activate universal-argument-map and bind 0..9 to digit-argument
void universal_argument() {
  int arg = get_prefix_arg();
  arg *= 4;
  set_prefix_arg(arg);
  /* bool raw_prefix_arg = lisp_get_bool("raw-prefix-arg", false); */
  set_raw_prefix_arg(true);
}

void digit_argument() {
  // NOTE This function is called, but the actual digit handling
  // happens in after_keychord_hook by parsing the notation
}

void negative_argument() {
  int arg = get_prefix_arg();
  arg = -arg;
  set_prefix_arg(arg);
  char msg[32];
  snprintf(msg, sizeof(msg), "C-u %d", arg);
  message("%s", msg);
}

int get_prefix_arg() {
  prefix_arg_fast_read_count++;
  return cached_prefix_arg;
}

bool prefix_arg_is_set() { return cached_prefix_arg_set; }

void set_prefix_arg(int value) {
  cached_prefix_arg = value;
  cached_prefix_arg_set = true;
  lisp_c_define_cached(&prefix_arg_binding, "prefix-arg", lisp_from_int(value));
}

void clear_prefix_arg() {
  cached_prefix_arg = 1;
  cached_prefix_arg_set = false;
  lisp_c_define_cached(&prefix_arg_binding, "prefix-arg", LISP_NIL);
}

bool get_raw_prefix_arg() { return cached_raw_prefix_arg; }

void set_raw_prefix_arg(bool value) {
  cached_raw_prefix_arg = value;
  lisp_c_define_cached(&raw_prefix_arg_binding, "raw-prefix-arg",
                       lisp_from_bool(value));
}

/// Buffer local variables

// Global alist for default values of buffer-local variables
static Lisp buffer_local_defaults = NULL;
// Global list of symbols that are automatically buffer-local
static Lisp automatically_buffer_local = NULL;

// TODO Track permanent-local variables
// In Emacs, some buffer-local variables survive kill-all-local-variables
// (used when changing major modes).
/* static Lisp permanent_local_variables = LISP_NIL; */

void init_buffer_locals(void) {
  if (lisp_is_false(buffer_local_defaults)) {
    buffer_local_defaults = LISP_NIL;
    lisp_gc_protect_object(buffer_local_defaults);

    // Initialize the list of automatically buffer-local variables
    automatically_buffer_local = LISP_NIL;
    lisp_gc_protect_object(automatically_buffer_local);
  }
}

bool is_automatically_buffer_local(Lisp symbol) {
  if (lisp_is_false(automatically_buffer_local)) {
    return false;
  }
  return lisp_is_true(lisp_memq(symbol, automatically_buffer_local));
}

void mark_automatically_buffer_local(Lisp symbol) {
  if (!is_automatically_buffer_local(symbol)) {
    lisp_gc_unprotect_object(automatically_buffer_local);
    automatically_buffer_local = lisp_cons(symbol, automatically_buffer_local);
    lisp_gc_protect_object(automatically_buffer_local);
  }
}

// Internal helper: set in alist
static void alist_set(Lisp *alist_ptr, Lisp symbol, Lisp value) {
  /* Monad cons cells are persistent/immutable.  The old Scheme adapter
   * updated an alist pair in place through set-cdr!, which silently did
   * nothing on the live-image object space.  Rebuild the shallow alist and
   * replace the protected root instead. */
  Lisp old = *alist_ptr;
  Lisp rebuilt = lisp_own(LISP_NIL);
  bool replaced = false;
  for (Lisp cursor = lisp_own(old); lisp_is_cons(cursor);) {
    Lisp pair = lisp_car(cursor);
    Lisp next = lisp_cdr(cursor);
    if (lisp_is_cons(pair)) {
      Lisp key = lisp_car(pair);
      Lisp old_value = lisp_cdr(pair);
      Lisp chosen = lisp_eq(symbol, key) ? value : old_value;
      Lisp cell = lisp_acons(key, chosen, rebuilt);
      lisp_drop(&rebuilt);
      rebuilt = cell;
      replaced = replaced || lisp_eq(symbol, key);
      lisp_drop(&key);
      lisp_drop(&old_value);
    }
    lisp_drop(&pair);
    lisp_drop(&cursor);
    cursor = next;
  }
  if (!replaced) {
    Lisp cell = lisp_acons(symbol, value, rebuilt);
    lisp_drop(&rebuilt);
    rebuilt = cell;
  }
  Lisp result = lisp_reverse(rebuilt);
  lisp_drop(&rebuilt);
  lisp_gc_unprotect_object(old);
  *alist_ptr = result;
  lisp_gc_protect_object(result);
}

// Internal helper: get from alist
static Lisp alist_get(Lisp alist, Lisp symbol, Lisp default_val) {
  Lisp entry = lisp_assq(symbol, alist);
  return lisp_is_true(entry) ? lisp_cdr(entry) : default_val;
}

void set_default(Lisp symbol, Lisp value) {
  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (name &&
      glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name)) {
    lisp_hot_scalar_update(name, value);
    lisp_set_value(symbol, lisp_own(value));
    return;
  }
  if (lisp_is_false(buffer_local_defaults)) {
    init_buffer_locals();
  }
  alist_set(&buffer_local_defaults, symbol, value);
}

Lisp default_value(Lisp symbol) {
  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (name && lisp_monad_image()) {
    const void *address = NULL;
    size_t size = 0;
    int kind = 0;
    /* Read the compiler-owned cell itself.  Creating the result value is
     * the reflective buffer-local/default API boundary; the
     * cell and generated scalar calls remain raw and no setq mirror is
     * allocated.  Kinds match the existing native scalar reads in lisp.c. */
    if (glemax_monad_image_binding_scalar(lisp_monad_image(), name, &address,
                                          &size, &kind)) {
      if (kind == 1 && size == sizeof(bool)) {
        bool value;
        memcpy(&value, address, sizeof(value));
        return lisp_from_bool(value);
      }
      if (kind == 2 && size == sizeof(int64_t)) {
        int64_t value;
        memcpy(&value, address, sizeof(value));
        return lisp_int(value);
      }
      if (kind == 3 && size == sizeof(uint64_t)) {
        uint64_t value;
        memcpy(&value, address, sizeof(value));
        return lisp_from_uint64(value);
      }
      if (kind == 4 && size == sizeof(float)) {
        float value;
        memcpy(&value, address, sizeof(value));
        return lisp_float(value);
      }
      if (kind == 5 && size == sizeof(double)) {
        double value;
        memcpy(&value, address, sizeof(value));
        return lisp_float(value);
      }
    }
    Lisp value = NULL;
    if (glemax_monad_image_binding_value(lisp_monad_image(), name, &value))
      return value;
  }
  if (lisp_is_false(buffer_local_defaults)) {
    return LISP_NIL;
  }
  return alist_get(buffer_local_defaults, symbol, LISP_NIL);
}

bool default_variable_p(Lisp symbol) {
  return !lisp_is_false(buffer_local_defaults) &&
         lisp_is_true(lisp_assq(symbol, buffer_local_defaults));
}

Lisp buffer_default_variables(void) {
  if (lisp_is_false(buffer_local_defaults))
    return LISP_NIL;
  Lisp result = LISP_NIL;
  for (Lisp tail = buffer_local_defaults; lisp_is_pair(tail);
       tail = lisp_cdr(tail))
    result = lisp_cons(lisp_caar(tail), result);
  return result;
}

Lisp buffer_local_value(Lisp variable, Buffer *buf) {
  if (!buf)
    return LISP_NIL;

  const char *name =
      lisp_is_symbol(variable) ? lisp_symbol_name(variable) : NULL;
  if (name && strcmp(name, "temporary-goal-column") == 0 &&
      buf->temporary_goal_column_valid)
    return lisp_from_size_t(buf->temporary_goal_column);
  if (name && strcmp(name, "line-move-visual-goal-x") == 0 &&
      buf->line_move_visual_goal_x_host_override)
    return buf->line_move_visual_goal_x_valid
               ? lisp_float(buf->line_move_visual_goal_x)
               : lisp_own(LISP_NIL);

  Lisp entry = lisp_assq(variable, buf->local_var_alist);
  if (lisp_is_true(entry)) {
    return lisp_cdr(entry);
  }

  return default_value(variable);
}

Lisp buffer_set(Lisp symbol, Lisp newval, Buffer *buf) {
  if (!buf)
    return newval;

  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  /* Values produced by a live Monad image belong to that image's object
   * space.  Buffer-local variables are retained in the editor's C-owned
   * alist, whose cons cells require both key and value to share the C
   * space.  Rehome migrated variables before alist_set; without this,
   * ordinary commands such as dired and isearch fail with the rather
   * opaque "same-space value" error. */
  if (name && lisp_monad_image() &&
      glemax_monad_image_binding_is_bound_fast(lisp_monad_image(), name)) {
    /* `symbol` arrives from the live image along with `newval`.  The
     * local-variable alist is rooted by the editor's object space, so
     * both halves of its key/value pair must be copied into that space.
     * Rehoming only the value left a foreign symbol retained by the
     * alist; subsequent local-variable lookups compared against a dead
     * image object and could crash while reading its name. */
    Lisp rehomed = glemax_monad_image_rehome_value(lisp_monad_image(), newval);
    if (rehomed)
      newval = rehomed;
  }
  if (name && strcmp(name, "temporary-goal-column") == 0 &&
      lisp_is_integer(newval)) {
    buf->temporary_goal_column = lisp_to_size_t(newval);
    buf->temporary_goal_column_valid = true;
  } else if (name && strcmp(name, "temporary-goal-column") == 0) {
    buf->temporary_goal_column_valid = false;
  } else if (name && strcmp(name, "line-move-visual-goal-x") == 0) {
    buf->line_move_visual_goal_x_host_override = true;
    if (lisp_is_number(newval)) {
      buf->line_move_visual_goal_x = lisp_to_double(newval);
      buf->line_move_visual_goal_x_valid = true;
    } else if (lisp_nil_p(newval)) {
      buf->line_move_visual_goal_x_valid = false;
    }
  }

  alist_set(&buf->local_var_alist, symbol, newval);
  return newval;
}

bool local_variable_p(Lisp symbol, Buffer *buf) {
  if (!buf)
    return false;

  Lisp entry = lisp_assq(symbol, buf->local_var_alist);
  return lisp_is_true(entry);
}

bool local_variable_if_set_p(Lisp symbol, Buffer *buf) {
  // Check if it's already local OR if it's automatically buffer-local
  return local_variable_p(symbol, buf) || is_automatically_buffer_local(symbol);
}

Lisp kill_local_variable(Lisp symbol, Buffer *buf) {
  if (!buf)
    return symbol;

  const char *name = lisp_is_symbol(symbol) ? lisp_symbol_name(symbol) : NULL;
  if (name && strcmp(name, "temporary-goal-column") == 0) {
    buf->temporary_goal_column = 0;
    buf->temporary_goal_column_valid = false;
  } else if (name && strcmp(name, "line-move-visual-goal-x") == 0) {
    buf->line_move_visual_goal_x_valid = false;
    buf->line_move_visual_goal_x_host_override = false;
  }

  lisp_gc_unprotect_object(buf->local_var_alist);
  buf->local_var_alist = lisp_assq_remove_x(buf->local_var_alist, symbol);
  lisp_gc_protect_object(buf->local_var_alist);

  return symbol;
}

void kill_all_local_variables(Buffer *buf) {
  if (!buf)
    return;

  buf->temporary_goal_column = 0;
  buf->temporary_goal_column_valid = false;
  buf->line_move_visual_goal_x_valid = false;
  buf->line_move_visual_goal_x_host_override = false;

  lisp_gc_unprotect_object(buf->local_var_alist);
  buf->local_var_alist = LISP_NIL;
  lisp_gc_protect_object(buf->local_var_alist);
}

Lisp buffer_local_variables(Buffer *buf) {
  if (!buf)
    return LISP_NIL;

  // Return a copy of the alist
  return lisp_list_copy(buf->local_var_alist);
}

/// Keymap

KeyChordMap *make_sparse_keymap(void) {
  KeyChordMap *map = malloc(sizeof(KeyChordMap));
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

    ghost_x += character_ex(font, cp, ghost_x, y, face->fg, &data);
    total_advance += advance;
  }
  return total_advance;
}

// (no Lisp calls — uses pre-resolved g_ul config)
static float draw_character_with_face(
    uint32_t ch, float x, float y, Face *face, Font *font, Color fg_color,
    bool draw_underline, Color underline_color, bool draw_strike_through,
    Color strike_through_color, const ObsFaceShaderData *shader_data) {
  (void)face;
  float advance = character_ex(font, ch, x, y, fg_color, shader_data);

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

// (no per-char Lisp/face lookups in the wrap walk)
size_t find_start_position(Buffer *buffer, Window *win, float *out_start_y) {
  if (!win || win->is_minibuffer) {
    *out_start_y = 0;
    return 0;
  }

  Face *default_face = get_face(FACE_DEFAULT);
  Font *default_font =
      default_face ? get_buffer_face_font(buffer, default_face) : NULL;
  if (!default_font) {
    *out_start_y = 0;
    return 0;
  }

  float line_height = default_font->ascent + default_font->descent;
  float max_x = win->width - (selected_frame->left_fringe_width +
                              selected_frame->right_fringe_width);

  // Use cached symbol — no allocation.
  Lisp truncate_lines_val = buffer_local_value(g_sym.truncate_lines, buffer);
  bool truncate_lines = lisp_is_true(truncate_lines_val);

  float lines_scrolled = win->scrolly / line_height;
  size_t target_visual_line =
      lines_scrolled > 2.0f ? (size_t)lines_scrolled - 2 : 0;

  size_t total_lines = buffer_line_count(buffer);
  if (truncate_lines) {
    if (target_visual_line >= total_lines)
      target_visual_line = total_lines - 1;
    *out_start_y = target_visual_line * line_height;
    return line_start_for_line(buffer, target_visual_line);
  }

  /* The viewport and cursor geometry both use visual rows.  Select the
   * matching row start from the buffer's newline/wrap indexes instead of
   * treating a visual row number as a logical line number.  The two-row
   * lookbehind leaves enough glyphs for clipping at the viewport edge. */
  wrap_cache_ensure(buffer, max_x, max_x);
  WrapCache *cache = &buffer->wrap_cache;
  size_t visual_line_count = total_lines + (cache->valid ? cache->count : 0);
  if (target_visual_line >= visual_line_count)
    target_visual_line = visual_line_count - 1;

  size_t pos = wrap_cache_line_start_at(buffer, target_visual_line);
  *out_start_y = target_visual_line * line_height;
  return pos;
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

static void draw_face_extension(float x, float y, float max_x, Face *face,
                                Font *font, Color bg_color, float box_thickness,
                                bool face_has_box) {
  if (!face->extend || !face->bg_set)
    return;

  float extend_width = max_x - x;
  if (extend_width <= 0)
    return;

  float extend_y = y - (font->descent * 2);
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
} RenderFaceQueryContext;

static int render_plan_face_query(void *context, size_t pos, size_t limit,
                                  size_t *next_change) {
  RenderFaceQueryContext *query = context;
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
                            float default_lh, bool has_invisible_property,
                            RenderFontCache *font_cache, size_t *run_hint) {
  TRACE_SCOPE(TRACE_LINE_METRICS);
  LineRenderMetrics metrics = {.max_font_height = default_lh, .has_box = false};
  size_t pos = line_start;
  while (pos < line_end) {
    size_t run_end;
    int fid = prepared_face_id_and_next_change(buffer, plan, pos, line_end,
                                               &run_end, run_hint);
    if (has_invisible_property) {
      size_t invisible_end =
          next_single_property_change(buffer, pos, g_sym.invisible);
      if (invisible_end < run_end)
        run_end = invisible_end;
      if (lisp_is_true(get_text_property(buffer, pos, g_sym.invisible))) {
        if (run_end <= pos)
          break;
        pos = run_end;
        continue;
      }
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
  float max_x = start_x + (win->width - (selected_frame->left_fringe_width +
                                         selected_frame->right_fringe_width));
  size_t buf_len = rope_char_length(buffer->rope);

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
  float tab_pixel_width = tab_width * column_width;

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

  bool should_draw_filled =
      (is_selected || buffer->cursor.selection_dragging) && selected_frame &&
      selected_frame->focused;

  float scroll_offset_y = 0;
  size_t start_pos = 0;
  if (win && !win->is_minibuffer)
    start_pos = find_start_position(buffer, win, &scroll_offset_y);

  size_t vis_end_limit = start_pos + (size_t)(win->height / line_height + 2) *
                                         (size_t)(max_x / column_width + 2);
  if (vis_end_limit > buf_len)
    vis_end_limit = buf_len;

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

  size_t current_line_end = next_line_at_char(buffer, start_pos);
  bool has_invisible_property =
      textprop_property_present(buffer, g_sym.invisible);

  // One pre-scan supplies both baseline geometry and box topology.
  size_t metric_run_cursor = 0;
  LineRenderMetrics line_metrics = measure_line_render_metrics(
      buffer, win ? &win->render_plan : NULL, start_pos, current_line_end,
      line_height, has_invisible_property, &font_cache, &metric_run_cursor);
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
          textprop_property_present(buffer, g_sym.display);
      win->display_property_buffer = buffer;
      win->display_property_generation = property_generation;
    }
    has_display_property = win->display_property_present;
  } else {
    has_display_property = textprop_property_present(buffer, g_sym.display);
  }

  Lisp current_display_prop = has_display_property
                                  ? get_text_property(buffer, i, g_sym.display)
                                  : LISP_NIL;
  size_t display_run_end =
      has_display_property
          ? next_single_property_change(buffer, i, g_sym.display)
          : buf_len;

  Lisp current_invisible_prop =
      has_invisible_property ? get_text_property(buffer, i, g_sym.invisible)
                             : LISP_NIL;
  size_t invisible_run_end =
      has_invisible_property
          ? next_single_property_change(buffer, i, g_sym.invisible)
          : buf_len;

  size_t next_run_end =
      face_run_end < display_run_end ? face_run_end : display_run_end;
  if (invisible_run_end < next_run_end)
    next_run_end = invisible_run_end;

  rope_iter_t iter;
  rope_iter_init(&iter, buffer->rope, start_pos);
  uint32_t ch;
  bool deletion_event_drawn = false;
  float deletion_layout_offset = 0.0f;

  {
    TRACE_SCOPE(TRACE_RENDER_GLYPHS);
    while (rope_iter_next_char(&iter, &ch)) {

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
          current_display_prop = get_text_property(buffer, i, g_sym.display);
          display_run_end =
              next_single_property_change(buffer, i, g_sym.display);
        }
        if (has_invisible_property && i >= invisible_run_end) {
          current_invisible_prop =
              get_text_property(buffer, i, g_sym.invisible);
          invisible_run_end =
              next_single_property_change(buffer, i, g_sym.invisible);
        }
        next_run_end =
            face_run_end < display_run_end ? face_run_end : display_run_end;
        if (invisible_run_end < next_run_end)
          next_run_end = invisible_run_end;
      }

      /* Invisible text consumes no horizontal layout or drawing space.
       * Newlines remain structural line breaks; Dired hides only the
       * metadata span preceding each filename. */
      if (lisp_is_true(current_invisible_prop) && ch != '\n') {
        i++;
        continue;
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

      if (ch == '\t') {
        char_width = tab_pixel_width;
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

      float acw = (ch == '\t')
                      ? char_width
                      : (cached_char_info ? cached_char_info->ax : char_width);

      bool at_cursor = (i == point);
      bool at_mark = mark_is_set && is_selected && visible_mark_mode &&
                     !transient_mark_mode && i == (size_t)buffer->region.mark &&
                     (size_t)buffer->region.mark != point;
      bool in_region = has_region && i >= region_start && i < region_end;

      if (y < window_bottom - current_line_height)
        break;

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
          if (in_region && region_extend && region_face) {
            float ext_width = max_x - x;
            if (ext_width > 0)
              draw_background_span(x,
                                   y - current_line_height +
                                       (default_font->descent * 3.4f) - 3.0f,
                                   ext_width, current_line_height,
                                   region_face->bg);
          } else {
            draw_face_extension(x, y, max_x, face, char_font, face->bg,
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
          if (should_draw_filled && buffer->cursor.visible &&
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

        current_line_end = next_line_at_char(buffer, i + 1);
        // Pre-scan next line once for both font and box geometry.
        line_metrics = measure_line_render_metrics(
            buffer, win ? &win->render_plan : NULL, i + 1, current_line_end,
            line_height, has_invisible_property, &font_cache,
            &metric_run_cursor);
        line_max_font_height = line_metrics.max_font_height;
        if (line_metrics.has_box) {
          y -= box_line_thickness;
          current_line_has_box = true;
        }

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
              draw_face_extension(x, y, max_x, last_drawn_face, last_drawn_font,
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

            while (rope_iter_next_char(&iter, &ch) && ch != '\n')
              i++;
            if (ch == '\n') {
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
              current_line_end = next_line_at_char(buffer, i + 1);
              line_metrics = measure_line_render_metrics(
                  buffer, win ? &win->render_plan : NULL, i + 1,
                  current_line_end, line_height, has_invisible_property,
                  &font_cache, &metric_run_cursor);
              line_max_font_height = line_metrics.max_font_height;
              if (line_metrics.has_box) {
                y -= box_line_thickness;
                current_line_has_box = true;
              }
            }
            i += 2;
            continue;
          }
          if (x + char_width < start_x) {
            x += char_width;
            i++;
            continue;
          }
        } else {
          if (x + char_width > max_x) {
            bool wcb = face->box;
            if (has_bg_span) {
              draw_background_span(bg_span_start_x, bg_span_y, bg_span_width,
                                   bg_span_height, bg_span_color);
              has_bg_span = false;
            }
            if (last_drawn_face && y + current_line_height > window_bottom &&
                y < window_top)
              draw_face_extension(x, y, max_x, last_drawn_face, last_drawn_font,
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
            if (y + current_line_height > window_bottom && y < window_top) {
              FringeIndicatorPair cont =
                  fringe_resolve_indicator(buffer, FRINGE_IND_CONTINUATION);
              fringe_draw_pair(cont, false, true, win, y, current_line_height);
            }
            {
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
                line_height, has_invisible_property, &font_cache,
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
          if (should_draw_filled && buffer->cursor.visible)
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
          if (should_draw_filled && buffer->cursor.visible &&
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

          if (needs_bg &&
              (!at_cursor || !should_draw_filled || !buffer->cursor.visible)) {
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

            if (ch != '\t') {
              if (is_control_char) {
                Face *ef = get_face(FACE_ESCAPE_GLYPH);
                Color efg = ef ? ef->fg : char_color;
                uint32_t vis = (ch == 0x7f) ? '?' : (ch + 64);
                Color cc =
                    (at_cursor && should_draw_filled && buffer->cursor.visible)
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
                quad2D((vec2){draw_x, draw_y}, (vec2){tab_pixel_width, 1.f},
                       face->underline_color);
              if (face->strike_through)
                quad2D((vec2){draw_x, draw_y}, (vec2){tab_pixel_width, 1.f},
                       face->strike_through_color);
            }

            x += acw;
            was_in_box = true;
            last_drawn_face = face;
            last_drawn_font = char_font;
            last_drawn_bg = bg_color;
            last_face_had_box = true;

          } else {
            if (ch != '\t') {
              if (is_control_char) {
                Face *ef = get_face(FACE_ESCAPE_GLYPH);
                Color efg = ef ? ef->fg : char_color;
                uint32_t vis = (ch == 0x7f) ? '?' : (ch + 64);
                Color cc =
                    (at_cursor && should_draw_filled && buffer->cursor.visible)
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
    draw_face_extension(x, y, max_x, last_drawn_face, last_drawn_font,
                        last_drawn_bg, box_line_thickness, last_face_had_box);
  if (has_box_span)
    flush_box_span(box_span_start_x, box_span_y, box_span_width,
                   box_span_height, box_span_color, box_line_thickness,
                   box_span_no_left, false);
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
    if (should_draw_filled && buffer->cursor.visible &&
        eob_base_y >= window_bottom && eob_base_y <= window_top)
      quad2D((vec2){cursor_x, cursor_y}, (vec2){cursor_width, cursor_height},
             cursor_color);
  }

  buffer->cursor.x = cursor_x;
  buffer->cursor.y = cursor_y;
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
    }
  } else {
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

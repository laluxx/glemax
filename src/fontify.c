#include "undo.h"
#include "fontify.h"
#include "condition.h"
#include "edit.h"
#include "frame.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "search.h"
#include "wm.h"
#include <stdlib.h>
#include <string.h>

enum { MARGIN = 1500 }; /* Characters around the window, for scrolling */

typedef struct Range {
  size_t start, end;
} Range;

typedef struct Fontified {
  Lisp functions; /* A list; each is called with two positions */
  Range *seen;    /* In order, neither touching nor overlapping */
  size_t count, capacity;
  bool running;
} Fontified;

/// Sets of ranges

static void insert_range(Fontified *f, size_t at, Range range) {
  if (f->count == f->capacity) {
    f->capacity = f->capacity ? f->capacity * 2 : 8;
    f->seen = realloc(f->seen, f->capacity * sizeof(*f->seen));
    if (!f->seen)
      abort();
  }
  memmove(f->seen + at + 1, f->seen + at, (f->count - at) * sizeof(*f->seen));
  f->seen[at] = range;
  f->count++;
}

static void remove_ranges(Fontified *f, size_t at, size_t count) {
  memmove(f->seen + at, f->seen + at + count,
          (f->count - at - count) * sizeof(*f->seen));
  f->count -= count;
}

/* The first range that ends after POSITION, or at it if TOUCHING. */
static size_t range_after(const Fontified *f, size_t position, bool touching) {
  size_t low = 0, high = f->count;
  while (low < high) {
    size_t middle = (low + high) / 2;
    if (f->seen[middle].end > position ||
        (touching && f->seen[middle].end == position))
      high = middle;
    else
      low = middle + 1;
  }
  return low;
}

static void add_seen(Fontified *f, size_t start, size_t end) {
  if (start >= end)
    return;
  size_t at = range_after(f, start, true), last = at;
  while (last < f->count && f->seen[last].start <= end) {
    if (f->seen[last].start < start)
      start = f->seen[last].start;
    if (f->seen[last].end > end)
      end = f->seen[last].end;
    last++;
  }
  remove_ranges(f, at, last - at);
  insert_range(f, at, (Range){start, end});
}

static void remove_seen(Fontified *f, size_t start, size_t end) {
  size_t at = range_after(f, start, false);
  while (at < f->count && f->seen[at].start < end) {
    Range range = f->seen[at];
    remove_ranges(f, at, 1);
    if (range.start < start)
      insert_range(f, at++, (Range){range.start, start});
    if (range.end > end)
      insert_range(f, at++, (Range){end, range.end});
  }
}

/// Fontifying

static size_t line_start(Buffer *buffer, size_t position) {
  return line_start_for_line(buffer, line_index_at_pos(buffer, position));
}
/* The start of the line after the one of POSITION */
static size_t line_after(Buffer *buffer, size_t position) {
  size_t line = line_index_at_pos(buffer, position) + 1;
  return line < buffer_line_count(buffer) ? line_start_for_line(buffer, line)
                                          : rope_char_length(buffer->rope);
}

/* Let the functions see the text of BUFFER from START to END, which are whole
 * lines. */
static void fontify(Buffer *buffer, size_t start, size_t end) {
  Fontified *f = buffer->fontified;
  Buffer *old = current_buffer;
  size_t point = buffer->pt;
  bool modified = buffer->modified, read_only = buffer->read_only;
  uint64_t generation = buffer->foreign_generation;
  f->running = true;
  add_seen(f, start, end); /* Whatever happens, not again and again */
  buffer->read_only = false;
  if (old != buffer)
    set_buffer(buffer);
  Lisp functions = lisp_own(f->functions);
  Lisp arguments[] = {lisp_from_size_t(start), lisp_from_size_t(end)};
  void *match = match_data_save();
  for (Lisp at = functions; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    char *failure = NULL;
    LISP_PROTECT(
        frame,
        {
          Lisp called = lisp_called_function("jit-lock", lisp_car_borrowed(at));
          Lisp value = undo_silently(called, 2, arguments);
          lisp_drop(&value);
          lisp_drop(&called);
        },
        { failure = condition_take_host_error(); });
    if (failure) {
      message("Error during redisplay: %s", failure);
      free(failure);
    }
  }
  match_data_restore(match);
  lisp_drop(&functions);
  lisp_drop(&arguments[0]);
  lisp_drop(&arguments[1]);
  if (foreign_lifetime_is_live(buffer, generation)) {
    buffer->fontified->running = false;
    buffer->read_only = read_only;
    buffer->modified = modified;
    if (current_buffer == buffer)
      set_point(point);
    else
      buffer->pt = point;
  }
  if (current_buffer != old)
    set_buffer(old);
}

static void fontify_range(Buffer *buffer, size_t start, size_t end) {
  Fontified *f = buffer->fontified;
  size_t length = rope_char_length(buffer->rope);
  if (end > length)
    end = length;
  /* Each call can change what has been seen. */
  for (int calls = 0; start < end && calls < 64; calls++) {
    size_t at = range_after(f, start, false);
    if (at < f->count && f->seen[at].start <= start) {
      start = f->seen[at].end;
      continue;
    }
    size_t stop = at < f->count && f->seen[at].start < end ? f->seen[at].start
                                                           : end;
    size_t first = line_start(buffer, start);
    if (stop < length && line_start(buffer, stop) != stop)
      stop = line_after(buffer, stop);
    fontify(buffer, first, stop);
    start = stop;
  }
}

static void fontify_window(Window *window) {
  if (!window)
    return;
  if (!is_leaf_window(window)) {
    fontify_window(window->left);
    fontify_window(window->right);
    return;
  }
  Buffer *buffer = window->buffer;
  if (!buffer || !buffer->fontified || buffer->fontified->running ||
      lisp_nil_p(buffer->fontified->functions) || buffer->unfontified)
    return;
  /* What is found may hide text or make it taller. */
  for (int pass = 0; pass < 3; pass++) {
    size_t start, end;
    uint64_t before = buffer->props.generation;
    window_visible_range(window, buffer, &start, &end);
    fontify_range(buffer, start, end);
    if (buffer->props.generation == before) {
      fontify_range(buffer, start > MARGIN ? start - MARGIN : 0, start);
      fontify_range(buffer, end, end + MARGIN);
      return;
    }
  }
}

void fontify_visible_text(void) {
  if (selected_frame)
    fontify_window(selected_frame->wm.root);
}

void fontify_note_edit(Buffer *buffer, size_t position, size_t deleted,
                       size_t inserted) {
  Fontified *f = buffer->fontified;
  if (!f)
    return;
  if (deleted)
    remove_seen(f, position, position + deleted);
  for (size_t i = range_after(f, position, false); i < f->count; i++) {
    Range *range = &f->seen[i];
    if (range->start < position) { /* The new text splits it */
      Range rest = {position + inserted, range->end - deleted + inserted};
      range->end = position;
      if (rest.end > rest.start)
        insert_range(f, ++i, rest);
    } else {
      range->start = range->start - deleted + inserted;
      range->end = range->end - deleted + inserted;
    }
  }
  remove_seen(f, line_start(buffer, position),
              line_after(buffer, position + inserted));
}

void fontify_forget(Buffer *buffer) {
  if (!buffer->fontified)
    return;
  lisp_drop(&buffer->fontified->functions);
  free(buffer->fontified->seen);
  free(buffer->fontified);
  buffer->fontified = NULL;
}

/// Lisp

static Fontified *fontified_here(void) {
  if (!current_buffer->fontified) {
    current_buffer->fontified = calloc(1, sizeof(Fontified));
    if (!current_buffer->fontified)
      abort();
    current_buffer->fontified->functions = lisp_own(LISP_NIL);
  }
  return current_buffer->fontified;
}

/* (jit-lock-register FUNCTION): FUNCTION is called with the start and end of
 * text that is about to be shown for the first time. */
static Lisp jit_lock_register(Lisp function, Lisp contextual) {
  (void)contextual;
  Fontified *f = fontified_here();
  Lisp known = lisp_memq(function, f->functions);
  if (!lisp_is_cons(known)) {
    Lisp last = lisp_list1(function);
    Lisp both = lisp_list2(f->functions, last);
    Lisp all = lisp_append(both);
    lisp_ref(&f->functions, all);
    lisp_drop(&all);
    lisp_drop(&both);
    lisp_drop(&last);
  }
  lisp_drop(&known);
  f->count = 0;
  return lisp_own(LISP_NIL);
}

static Lisp jit_lock_unregister(Lisp function) {
  Fontified *f = fontified_here();
  Lisp rest = lisp_delq(function, f->functions);
  lisp_ref(&f->functions, rest);
  lisp_drop(&rest);
  return lisp_own(LISP_NIL);
}

static size_t position_or(Lisp value, size_t standard) {
  return value && lisp_is_int(value) && lisp_c_int(value) >= 0
             ? lisp_to_size_t(value)
             : standard;
}

static Lisp jit_lock_refontify(Lisp start, Lisp end) {
  size_t length = rope_char_length(current_buffer->rope);
  if (current_buffer->fontified)
    remove_seen(current_buffer->fontified, position_or(start, 0),
                position_or(end, length) + 1);
  return lisp_own(LISP_NIL);
}

/* (jit-lock-fontify-now &optional START END) */
static Lisp jit_lock_fontify_now(Lisp start, Lisp end) {
  Fontified *f = current_buffer->fontified;
  if (f && !f->running && !lisp_nil_p(f->functions))
    fontify_range(current_buffer, position_or(start, 0),
                  position_or(end, rope_char_length(current_buffer->rope)));
  return lisp_own(LISP_NIL);
}

void init_fontify_bindings(void) {
  lisp_c_define_gsubr("jit-lock-register", 1, 1, 0, jit_lock_register);
  lisp_c_define_gsubr("jit-lock-unregister", 1, 0, 0, jit_lock_unregister);
  lisp_c_define_gsubr("jit-lock-refontify", 0, 2, 0, jit_lock_refontify);
  lisp_c_define_gsubr("jit-lock-fontify-now", 0, 2, 0, jit_lock_fontify_now);
}

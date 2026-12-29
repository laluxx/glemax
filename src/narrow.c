/* Narrowing: restricting a buffer to a portion of its text. */
#include "narrow.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "marker.h"
#include "rope.h"
#include "wm.h"
#include <stdlib.h>

static void bounds_changed(Buffer *buffer) {
  wm_invalidate_scroll();
  if (buffer == current_buffer)
    set_point(buffer->pt); /* Stays inside */
}

void narrow(Buffer *buffer, size_t start, size_t end) {
  size_t length = rope_char_length(buffer->rope);
  end = end < length ? end : length;
  buffer->narrow_start = start < end ? start : end;
  buffer->narrow_tail = length - end;
  bounds_changed(buffer);
}

void widen(Buffer *buffer) {
  if (!buffer_narrowed(buffer))
    return;
  buffer->narrow_start = buffer->narrow_tail = 0;
  bounds_changed(buffer);
}

bool narrowing_hides(const Buffer *buffer, size_t start, size_t end) {
  return start < buffer_begin(buffer) || end > buffer_end(buffer);
}

void narrow_apply_edit(Buffer *buffer, size_t position, size_t deleted,
                       size_t inserted) {
  /* Called before the text changes. */
  size_t start = buffer->narrow_start, end = buffer_end(buffer);
  size_t stop = position + deleted;
  if (position < start) {
    size_t lost = (stop < start ? stop : start) - position;
    buffer->narrow_start = start - lost + (stop < start ? inserted : 0);
  }
  if (stop > end) {
    size_t lost = stop - (position > end ? position : end);
    buffer->narrow_tail += (position > end ? inserted : 0);
    buffer->narrow_tail -= lost;
  }
}

/// Saving

struct SavedRestriction {
  Marker *start, *end; /* NULL if the whole buffer was accessible */
  Marker *place;       /* Knows whether the buffer is still there */
};

static Marker *mark_at(Buffer *buffer, size_t position, bool insertion_type) {
  Marker *marker = marker_create();
  marker_set(marker, buffer, position);
  marker->insertion_type = insertion_type;
  return marker;
}

SavedRestriction *restriction_save(Buffer *buffer) {
  SavedRestriction *saved = calloc(1, sizeof(*saved));
  if (!saved)
    abort();
  saved->place = mark_at(buffer, 0, false);
  if (buffer_narrowed(buffer)) {
    saved->start = mark_at(buffer, buffer_begin(buffer), false);
    saved->end = mark_at(buffer, buffer_end(buffer), true);
  }
  return saved;
}

void restriction_restore(SavedRestriction *saved) {
  Buffer *buffer = saved->place->buffer;
  if (buffer && saved->start)
    narrow(buffer, saved->start->position, saved->end->position);
  else if (buffer)
    widen(buffer);
  marker_destroy(saved->place);
  if (saved->start) {
    marker_destroy(saved->start);
    marker_destroy(saved->end);
  }
  free(saved);
}

/// Lisp

static size_t position(int argument, Lisp value) {
  int64_t at;
  if (lisp_is_marker(value))
    at = (int64_t)lisp_to_marker_checked(value)->position;
  else if (lisp_is_int(value))
    at = lisp_c_int(value);
  else
    lisp_wrong_type_arg("narrow-to-region", argument, value);
  if (at < 0 || (size_t)at > rope_char_length(current_buffer->rope))
    lisp_throw("args-out-of-range", lisp_list_1(value));
  return (size_t)at;
}

static Lisp lisp_narrow_to_region(Lisp start, Lisp end) {
  size_t from = position(1, start), to = position(2, end);
  if (from <= to)
    narrow(current_buffer, from, to);
  else
    narrow(current_buffer, to, from);
  return LISP_NIL;
}

static Lisp lisp_widen(void) {
  widen(current_buffer);
  return LISP_NIL;
}

static Lisp lisp_buffer_narrowed_p(void) {
  return lisp_from_bool(buffer_narrowed(current_buffer));
}

void init_narrow_bindings(void) {
  lisp_c_define_gsubr("narrow-to-region", 2, 0, 0, lisp_narrow_to_region);
  lisp_c_define_gsubr("widen", 0, 0, 0, lisp_widen);
  finish_command("narrow-to-region", "r",
                 "Restrict editing in this buffer to the current region.\nThe "
                 "rest of the text becomes temporarily invisible and "
                 "untouchable but is not deleted; if you save the buffer in a "
                 "file, the invisible text is included in the file.  "
                 "\\[widen] makes all visible again.");
  finish_command("widen", "",
                 "Remove restrictions (narrowing) from current buffer.\nThis "
                 "allows the buffer's full text to be seen and edited.");
  lisp_c_define_gsubr("buffer-narrowed-p", 0, 0, 0, lisp_buffer_narrowed_p);
}

/* The mark, the mark ring of each buffer, and the global one, as in Emacs's
 * simple.el. */
#include "kmacro.h"
#include "marks.h"
#include "edit.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "frame.h"
#include "marker.h"
#include "minibuf.h"
#include "narrow.h"
#include "prefix_arg.h"
#include <string.h>

static Marker *global_ring[MARK_RING_MAX]; /* Newest first */
static int global_count;

static Marker *marker_at(Buffer *buffer, size_t position) {
  Marker *marker = marker_create();
  marker_set(marker, buffer, position);
  return marker;
}

static void ring_push(Marker **ring, int *count, Marker *marker) {
  if (*count == MARK_RING_MAX)
    marker_destroy(ring[--*count]);
  memmove(ring + 1, ring, (size_t)*count * sizeof(*ring));
  ring[0] = marker;
  ++*count;
}

static Marker *ring_take(Marker **ring, int *count) {
  Marker *first = ring[0];
  memmove(ring, ring + 1, (size_t)--*count * sizeof(*ring));
  return first;
}

void push_mark(size_t position, bool quiet, bool activate) {
  Buffer *buffer = current_buffer;
  if (buffer->region.mark >= 0)
    ring_push(buffer->mark_ring, &buffer->mark_count,
              marker_at(buffer, (size_t)buffer->region.mark));
  buffer->region.mark = (ssize_t)position;
  if (!global_count || global_ring[0]->buffer != buffer)
    ring_push(global_ring, &global_count, marker_at(buffer, position));
  if (!quiet && !selected_frame->wm.minibuffer_active && !kmacro_executing())
    message("Mark set");
  if (activate || !lisp_get_bool("transient-mark-mode", false))
    buffer->region.active = true;
}

void push_mark_if_inactive(void) {
  if (!current_buffer->region.active)
    push_mark(current_buffer->pt, false, false);
}

void pop_mark(void) {
  Buffer *buffer = current_buffer;
  if (buffer->mark_count) {
    /* The mark goes to the old end of the ring. */
    if (buffer->mark_count < MARK_RING_MAX)
      buffer->mark_ring[buffer->mark_count++] =
          marker_at(buffer, (size_t)buffer->region.mark);
    Marker *marker = ring_take(buffer->mark_ring, &buffer->mark_count);
    buffer->region.mark = (ssize_t)marker->position;
    marker_destroy(marker);
  }
  deactivate_mark();
}

void marks_forget(Buffer *buffer) {
  while (buffer->mark_count)
    marker_destroy(buffer->mark_ring[--buffer->mark_count]);
}

static void go(size_t position) {
  if (buffer_narrowed(current_buffer) &&
      (position < buffer_begin(current_buffer) ||
       position > buffer_end(current_buffer)))
    widen(current_buffer);
  set_point(position);
}

static Lisp pop_to_mark_command(void) {
  if (current_buffer->region.mark < 0)
    lisp_throw("user-error",
               lisp_list_1(lisp_string("No mark set in this buffer")));
  if ((size_t)current_buffer->region.mark == current_buffer->pt)
    message("Mark popped");
  go((size_t)current_buffer->region.mark);
  pop_mark();
  return LISP_NIL;
}

void set_mark_command(bool popping) {
  bool again = lisp_is_proc_named(last_command, "set-mark-command");
  if (popping) {
    pop_to_mark_command();
  } else if (again && current_buffer->region.mark >= 0 &&
             (size_t)current_buffer->region.mark == current_buffer->pt &&
             current_buffer->region.active) {
    deactivate_mark();
    message("Mark deactivated");
  } else if (again && current_buffer->region.mark >= 0) {
    activate_mark();
    message("Mark activated");
  } else
    push_mark(current_buffer->pt, false, true);
}

static Lisp lisp_set_mark_command(Lisp argument) {
  PrefixArg prefix = prefix_arg();
  if (argument && !LISP_UNBOUND_P(argument))
    prefix_arg_from_lisp(argument, &prefix);
  if (prefix.kind == PREFIX_REPEAT && prefix.value > 4)
    push_mark(current_buffer->pt, false, false);
  else
    set_mark_command(prefix.kind != PREFIX_NONE);
  return LISP_NIL;
}

static Lisp lisp_push_mark(Lisp location, Lisp quiet, Lisp activate) {
  size_t at = current_buffer->pt;
  if (lisp_is_marker(location))
    at = lisp_to_marker_checked(location)->position;
  else if (location && lisp_is_int(location))
    at = (size_t)lisp_c_int(location);
#define TRUTH(value)                                                           \
  ((value) && !LISP_UNBOUND_P(value) && !lisp_nil_p(value) &&                  \
   !lisp_is_false(value))
  push_mark(at, TRUTH(quiet), TRUTH(activate));
#undef TRUTH
  return LISP_NIL;
}

static Lisp lisp_pop_mark(void) {
  pop_mark();
  return LISP_NIL;
}

/* Jump to the newest place in the global ring that is still there. */
static Lisp pop_global_mark(void) {
  while (global_count && !global_ring[0]->buffer)
    marker_destroy(ring_take(global_ring, &global_count));
  if (!global_count)
    lisp_throw("error", lisp_list_1(lisp_string("No global mark set")));
  Marker *marker = ring_take(global_ring, &global_count);
  global_ring[global_count++] = marker;
  size_t position = marker->position;
  if (marker->buffer != current_buffer)
    switch_to_buffer(marker->buffer);
  go(position);
  return LISP_NIL;
}

static Lisp lisp_mark_ring(void) {
  Lisp ring = LISP_NIL;
  for (int i = current_buffer->mark_count; i--;)
    ring = lisp_cons(lisp_from_size_t(current_buffer->mark_ring[i]->position),
                     ring);
  return ring;
}

void init_marks_bindings(void) {
  lisp_c_define_gsubr("push-mark", 0, 3, 0, lisp_push_mark);
  lisp_c_define_gsubr("pop-mark", 0, 0, 0, lisp_pop_mark);
  lisp_c_define_gsubr("mark-ring-positions", 0, 0, 0, lisp_mark_ring);
  lisp_c_define_gsubr("set-mark-command", 0, 1, 0, lisp_set_mark_command);
  finish_command("set-mark-command", "P",
                 "Set the mark where point is, and activate it; or jump to the "
                 "mark.\nSetting the mark also alters the region, which is the "
                 "text between point and mark; this is the closest equivalent "
                 "in Emacs to what some editors call the \"selection\".\n\n"
                 "With no prefix argument, set the mark at point, and push the "
                 "old mark position on local mark ring.  Also push the new "
                 "mark on global mark ring, if the previous mark was set in "
                 "another buffer.  When repeated, toggle whether the region is "
                 "active.\n\nWith prefix argument (e.g., "
                 "\\[universal-argument] \\[set-mark-command]), jump to the "
                 "mark, and set the mark from position popped off the local "
                 "mark ring.  With two of them, set the mark without "
                 "activating it.");
  lisp_c_define_gsubr("pop-to-mark-command", 0, 0, 0, pop_to_mark_command);
  finish_command("pop-to-mark-command", "",
                 "Jump to mark, and pop a new position for mark off the ring.");
  lisp_c_define_gsubr("pop-global-mark", 0, 0, 0, pop_global_mark);
  finish_command("pop-global-mark", "",
                 "Pop off global mark ring and jump to the top location.");
}

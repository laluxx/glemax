#include "marker.h"
#include "buffer.h"
#include "lisp.h"
#include "rope.h"
#include <pthread.h>
#include <stdlib.h>

static Marker *all_markers = NULL;
static Marker *pending_finalizers = NULL;
static pthread_mutex_t pending_finalizers_mutex = PTHREAD_MUTEX_INITIALIZER;
static atomic_bool marker_reap_requested = false;

static void marker_unlink(Marker *marker) {
  if (!marker || !marker->buffer)
    return;
  Buffer *buffer = marker->buffer;
  if (marker->prev)
    marker->prev->next = marker->next;
  else
    buffer->markers = marker->next;
  if (marker->next)
    marker->next->prev = marker->prev;
  marker->prev = marker->next = NULL;
  marker->buffer = NULL;
}

static Lisp marker_type;

/* Markers are Scheme-owned objects, unlike buffers/windows/frames which are
 * editor-owned and therefore use a strong identity cache.  Caching markers
 * strongly would keep every wrapper alive forever and prevent its finalizer
 * from unlinking/freeing the Marker. */
static Marker *lisp_to_marker(Lisp obj) {
  lisp_assert_foreign_object_type(marker_type, obj);
  Marker *marker = lisp_foreign_object_ref(obj, 0);
  uint64_t generation = (uint64_t)(uintptr_t)lisp_foreign_object_ref(obj, 1);
  if (!foreign_lifetime_is_live(marker, generation))
    lisp_misc_error("marker", "Attempt to use deleted marker object: ~S",
                    lisp_list_1(obj));
  return marker;
}

static bool marker_live_object_p(Lisp obj) {
  if (!LISP_IS_A_P(obj, marker_type))
    return false;
  void *marker = lisp_foreign_object_ref(obj, 0);
  uint64_t generation = (uint64_t)(uintptr_t)lisp_foreign_object_ref(obj, 1);
  return foreign_lifetime_is_live(marker, generation);
}

Marker *marker_of(Lisp object) {
  return marker_live_object_p(object) ? lisp_foreign_object_ref(object, 0)
                                      : NULL;
}

int64_t integer_or_marker(const char *who, int argument, Lisp value) {
  if (lisp_is_int(value))
    return lisp_c_int(value);
  Marker *marker = marker_of(value);
  if (!marker)
    lisp_wrong_type_arg(who, argument, value);
  return (int64_t)marker->position;
}

static Lisp marker_p(Lisp obj) {
  return lisp_from_bool(LISP_IS_A_P(obj, marker_type));
}

Lisp get_or_make_marker_object(Marker *marker) {
  if (!marker)
    return LISP_NIL;
  return lisp_make_foreign_object_2(
      marker_type, marker, (void *)(uintptr_t)marker->foreign_generation);
}

static void forget_marker_object(Marker *marker) {
  if (!marker)
    return;
  foreign_lifetime_unregister(marker, marker->foreign_generation);
}

static void finalize_marker(Lisp obj);

static void init_marker_type(const char *lisp_name) {
  Lisp name = lisp_from_utf8_symbol(lisp_name);
  Lisp slots = lisp_list_2(lisp_from_utf8_symbol("data"),
                           lisp_from_utf8_symbol("generation"));
  marker_type = lisp_make_foreign_object_type(name, slots, finalize_marker);
}

Marker *marker_create(void) {
  marker_reap_finalized();
  Marker *marker = calloc(1, sizeof *marker);
  if (!marker)
    return NULL;
  marker->foreign_generation = foreign_lifetime_register(marker);
  atomic_init(&marker->finalizer_pending, false);
  marker->all_next = all_markers;
  if (all_markers)
    all_markers->all_prev = marker;
  all_markers = marker;
  return marker;
}

void marker_detach(Marker *marker) {
  marker_unlink(marker);
  if (marker)
    marker->position = 0;
}

void marker_destroy(Marker *marker) {
  if (!marker)
    return;
  marker_unlink(marker);
  if (marker->all_prev)
    marker->all_prev->all_next = marker->all_next;
  else
    all_markers = marker->all_next;
  if (marker->all_next)
    marker->all_next->all_prev = marker->all_prev;
  marker->all_prev = marker->all_next = NULL;
  forget_marker_object(marker);
  free(marker);
}

/* Monad may invoke foreign finalizers from a helper thread.  Queue finalized
 * markers under a mutex; only editor-thread safe points mutate the marker and
 * lifetime-registry lists. */
static void finalize_marker(Lisp obj) {
  Marker *marker = lisp_foreign_object_ref(obj, 0);
  if (marker && !atomic_exchange_explicit(&marker->finalizer_pending, true,
                                          memory_order_acq_rel)) {
    pthread_mutex_lock(&pending_finalizers_mutex);
    marker->finalizer_next = pending_finalizers;
    pending_finalizers = marker;
    pthread_mutex_unlock(&pending_finalizers_mutex);
    atomic_store_explicit(&marker_reap_requested, true, memory_order_release);
  }
}

void marker_reap_finalized(void) {
  if (!atomic_exchange_explicit(&marker_reap_requested, false,
                                memory_order_acq_rel))
    return;

  pthread_mutex_lock(&pending_finalizers_mutex);
  Marker *marker = pending_finalizers;
  pending_finalizers = NULL;
  pthread_mutex_unlock(&pending_finalizers_mutex);

  while (marker) {
    Marker *next = marker->finalizer_next;
    marker->finalizer_next = NULL;
    marker_destroy(marker);
    marker = next;
  }
}

void marker_set(Marker *marker, Buffer *buffer, size_t position) {
  if (!marker)
    return;
  marker_unlink(marker);
  if (!buffer) {
    marker->position = 0;
    return;
  }
  size_t limit = rope_char_length(buffer->rope);
  if (position > limit)
    position = limit;
  marker->buffer = buffer;
  marker->position = position;
  marker->prev = NULL;
  marker->next = buffer->markers;
  if (buffer->markers)
    buffer->markers->prev = marker;
  buffer->markers = marker;
}

void marker_detach_buffer(Buffer *buffer) {
  if (!buffer)
    return;
  Marker *marker = buffer->markers;
  buffer->markers = NULL;
  while (marker) {
    Marker *next = marker->next;
    marker->buffer = NULL;
    marker->position = 0;
    marker->prev = marker->next = NULL;
    marker = next;
  }
}

void marker_adjust_insert(Buffer *buffer, size_t pos, size_t count) {
  if (!buffer || !count)
    return;
  for (Marker *m = buffer->markers; m; m = m->next) {
    if (m->position > pos || (m->position == pos && m->insertion_type))
      m->position += count;
  }
}

void marker_adjust_replace(Buffer *buffer, size_t start, size_t end,
                           size_t count) {
  for (Marker *m = buffer->markers; m; m = m->next) {
    if (m->position >= end)
      m->position = m->position - (end - start) + count;
    else if (m->position > start)
      m->position = start;
  }
}

void marker_adjust_delete(Buffer *buffer, size_t start, size_t end) {
  if (!buffer || start >= end)
    return;
  size_t count = end - start;
  for (Marker *m = buffer->markers; m; m = m->next) {
    if (m->position >= end)
      m->position -= count;
    else if (m->position > start)
      m->position = start;
  }
}

bool lisp_is_marker(Lisp obj) { return LISP_IS_A_P(obj, marker_type); }

Marker *lisp_to_marker_checked(Lisp obj) { return lisp_to_marker(obj); }

static Lisp lisp_make_marker(void) {
  marker_reap_finalized();
  Marker *marker = marker_create();
  if (!marker)
    lisp_misc_error("make-marker", "out of memory", LISP_NIL);
  return get_or_make_marker_object(marker);
}

static Lisp lisp_marker_position(Lisp obj) {
  marker_reap_finalized();
  Marker *marker = lisp_to_marker(obj);
  if (!marker->buffer)
    return LISP_NIL;
  return lisp_from_size_t(marker->position);
}

static Lisp lisp_marker_buffer(Lisp obj) {
  marker_reap_finalized();
  Marker *marker = lisp_to_marker(obj);
  return marker->buffer ? get_or_make_buffer_object(marker->buffer) : LISP_NIL;
}

static Lisp lisp_set_marker(Lisp obj, Lisp position, Lisp buffer_obj) {
  marker_reap_finalized();
  Marker *marker = lisp_to_marker(obj);
  if (lisp_is_false(position)) {
    marker_detach(marker);
    return lisp_own(obj);
  }
  if (lisp_is_marker(position)) {
    Marker *source = lisp_to_marker(position);
    if (!source->buffer) {
      marker_detach(marker);
      return lisp_own(obj);
    }
    marker_set(marker, source->buffer, source->position);
    return lisp_own(obj);
  }
  if (!lisp_is_integer(position))
    lisp_wrong_type_arg("set-marker", 2, position);
  Buffer *buffer = LISP_UNBOUND_P(buffer_obj) ? current_buffer : NULL;
  if (!LISP_UNBOUND_P(buffer_obj)) {
    if (lisp_is_false(buffer_obj)) {
      marker_detach(marker);
      return lisp_own(obj);
    }
    buffer = buffer_from_lisp_checked(buffer_obj);
  }
  size_t pos = lisp_to_size_t(position);
  size_t limit = buffer ? rope_char_length(buffer->rope) : 0;
  if (pos > limit)
    lisp_throw("args-out-of-range",
               lisp_list_2(position, lisp_from_size_t(limit)));
  marker_set(marker, buffer, pos);
  return lisp_own(obj);
}

static Lisp lisp_marker_insertion_type(Lisp obj) {
  marker_reap_finalized();
  return lisp_from_bool(lisp_to_marker(obj)->insertion_type);
}

static Lisp lisp_set_marker_insertion_type(Lisp obj, Lisp type) {
  marker_reap_finalized();
  lisp_to_marker(obj)->insertion_type = lisp_is_true(type);
  return lisp_own(type);
}

static Lisp lisp_copy_marker(Lisp source, Lisp insertion_type) {
  marker_reap_finalized();
  Marker *copy = marker_create();
  if (!copy)
    lisp_misc_error("copy-marker", "out of memory", LISP_NIL);
  copy->insertion_type =
      !LISP_UNBOUND_P(insertion_type) && lisp_is_true(insertion_type);

  if (lisp_is_marker(source)) {
    Marker *src = lisp_to_marker(source);
    if (src->buffer)
      marker_set(copy, src->buffer, src->position);
  } else if (lisp_is_integer(source)) {
    size_t pos = lisp_to_size_t(source);
    size_t limit = rope_char_length(current_buffer->rope);
    if (pos > limit)
      lisp_throw("args-out-of-range",
                 lisp_list_2(source, lisp_from_size_t(limit)));
    marker_set(copy, current_buffer, pos);
  } else {
    marker_destroy(copy);
    lisp_wrong_type_arg("copy-marker", 1, source);
  }
  return get_or_make_marker_object(copy);
}

void init_marker_bindings(void) {
  init_marker_type("marker");
  lisp_c_define_gsubr("marker?", 1, 0, 0, marker_p);
  lisp_c_define_gsubr("markerp", 1, 0, 0, marker_p);
  lisp_c_define_gsubr("make-marker", 0, 0, 0, lisp_make_marker);
  lisp_c_define_gsubr("copy-marker", 1, 1, 0, lisp_copy_marker);
  lisp_c_define_gsubr("marker-position", 1, 0, 0, lisp_marker_position);
  lisp_c_define_gsubr("marker-buffer", 1, 0, 0, lisp_marker_buffer);
  lisp_c_define_gsubr("set-marker", 2, 1, 0, lisp_set_marker);
  lisp_c_define_gsubr("marker-insertion-type", 1, 0, 0,
                      lisp_marker_insertion_type);
  lisp_c_define_gsubr("set-marker-insertion-type", 2, 0, 0,
                      lisp_set_marker_insertion_type);
}
